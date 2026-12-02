{*
 *  URUWorks Tero Subtitler
 *
 *  The contents of this file are used with permission, subject to
 *  the Mozilla Public License Version 2.0 (the "License"); you may
 *  not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *  http://www.mozilla.org/MPL/2.0.html
 *
 *  Software distributed under the License is distributed on an
 *  "AS IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 *  implied. See the License for the specific language governing
 *  rights and limitations under the License.
 *
 *  Copyright (C) 2023-2026 URUWorks, uruworks@gmail.com.
 *}

unit procThumbnails;

// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}
 
interface
 
uses
  Forms, Classes, Graphics, SysUtils, Types, Process;

type

  { TGenerateThumbnails }

  // Sender: the thread, so the results of a thread already replaced are ignored
  TThumbnailReadyEvent = procedure (Sender: TObject; const ATimeMS: Integer; const AFileName: String) of object;

  TGenerateThumbnails = class(TThread)
  private
    FFileName  : String;
    FTimes     : TIntegerDynArray; // snapshot of the scene changes (main thread)
    FOffsetMS  : Integer;
    FVideoOffset : Integer; // the times are entry times: video time + this
    FTempDir   : String;
    FCrop      : String;  // ffmpeg crop filter (Auto-crop), empty = none
    FOnReady   : TThumbnailReadyEvent;
    FCurTime   : Integer;
    FCurFile   : String;
    FYTDLP     : String;       // media from an url: yt-dlp gives the stream
    FYTDLPArgs : TStringArray; // to ffmpeg (read in the main thread)
    procedure SetCrop(const ARect: TRect);
    procedure DoReadySync;
    procedure RunAndWait(const AProcess: TProcess);
    function GetInput: String;
  protected
    procedure Execute; override;
  public
    constructor Create(const AVideoFile: String; const ATimes: TIntegerDynArray; const AFPS: Single; AOnReady: TThumbnailReadyEvent; AOnTerminate: TNotifyEvent = NIL; const AVideoOffset: Integer = 0);
    property TempDir: String read FTempDir write FTempDir;
    // the black bars cropped in the player (Auto-crop, pixels of the decoded
    // video), set before Start: the thumbnails are made with the same crop
    property Crop: TRect write SetCrop;
  end;

// the folder of the thumbnails of a video (also a cache between sessions)
function GetThumbnailsCacheDir(const AVideoFile: String): String;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procConfig, Math, crc, LazFileUtils, DateUtils;

// -----------------------------------------------------------------------------

function IsOnlineMedia(const AFileName: String): Boolean;
begin
  Result := AFileName.ToLower.StartsWith('http://') or AFileName.ToLower.StartsWith('https://');
end;

// -----------------------------------------------------------------------------

// The url of the video stream of the last online media, given by yt-dlp. It's
// kept for the next threads (one for each change of the scene changes), and
// renewed after a while because the stream urls of youtube & co expire
var
  StreamLock : TRTLCriticalSection;
  StreamPage : String = '';
  StreamURL  : String = '';
  StreamTime : TDateTime = 0;

const
  StreamMaxAgeMin = 60;

// -----------------------------------------------------------------------------

function GetThumbnailsCacheDir(const AVideoFile: String): String;
var
  s: String;
begin
  // the full name, extension included (video.mp4 and video.mkv used to share
  // the folder, mixing their thumbnails), plus the date and size of the file,
  // so a replaced video doesn't reuse the old ones
  // An url has no date nor size, and its name ("watch?v=...") is not valid
  // for a folder in Windows: the folder of an url is named by its crc only
  if IsOnlineMedia(AVideoFile) then
  begin
    s := AVideoFile;
    Result := ConcatPaths([GetTempDir, 'url_' + IntToHex(crc32(0, PByte(PChar(s)), Length(s)), 8)]);
    Exit;
  end;
  s := AVideoFile + '|' + IntToStr(FileAgeUTF8(AVideoFile)) + '|' + IntToStr(FileSizeUtf8(AVideoFile));
  Result := ConcatPaths([GetTempDir, ExtractFileName(AVideoFile) + '_' +
    IntToHex(crc32(0, PByte(PChar(s)), Length(s)), 8)]);
end;

// -----------------------------------------------------------------------------

{ TGenerateThumbnails }

// -----------------------------------------------------------------------------

constructor TGenerateThumbnails.Create(const AVideoFile: String; const ATimes: TIntegerDynArray; const AFPS: Single; AOnReady: TThumbnailReadyEvent; AOnTerminate: TNotifyEvent = NIL; const AVideoOffset: Integer = 0);
var
  i: Integer;
begin
  inherited Create(True);

  FFileName       := AVideoFile;
  FOnReady        := AOnReady;
  OnTerminate     := AOnTerminate;
  FTempDir        := GetThumbnailsCacheDir(FFileName);
  FreeOnTerminate := True;

  if IsOnlineMedia(FFileName) then
  begin
    FYTDLP := YTDLPFileName;
    if not FileExists(FYTDLP) then FYTDLP := '';
    FYTDLPArgs := YTDLPExtraArgs;
  end
  else
    FYTDLP := '';

  // half a frame, so ffmpeg doesn't give the last frame of the previous shot
  if AFPS > 0 then
    FOffsetMS := Round(500 / AFPS)
  else
    FOffsetMS := 0;

  FVideoOffset := AVideoOffset;

  // the thread must not read the scene change list while the user edits it,
  // so copy the times it needs now, from the main thread
  SetLength(FTimes, Length(ATimes));
  for i := 0 to High(ATimes) do
    FTimes[i] := ATimes[i];
end;

// -----------------------------------------------------------------------------

procedure TGenerateThumbnails.SetCrop(const ARect: TRect);
begin
  if ARect.IsEmpty then
    FCrop := ''
  else
    FCrop := Format('crop=%d:%d:%d:%d', [ARect.Width, ARect.Height, ARect.Left, ARect.Top]);
end;

// -----------------------------------------------------------------------------

procedure TGenerateThumbnails.DoReadySync;
begin
  // TBitmap is not thread safe: it's loaded in the main thread
  if Assigned(FOnReady) then
    FOnReady(Self, FCurTime, FCurFile);
end;

// -----------------------------------------------------------------------------

procedure TGenerateThumbnails.RunAndWait(const AProcess: TProcess);
begin
  // wait without spinning a core at 100%
  AProcess.Execute;
  while AProcess.Running and not Terminated do
    Sleep(10);
  if AProcess.Running then
    AProcess.Terminate(0);
end;

// -----------------------------------------------------------------------------

// What ffmpeg opens: the file, or for media from an url the video stream that
// yt-dlp gives (ffmpeg can't open the page of youtube & co). A direct link to a
// media file is used as is if yt-dlp is not there or fails
function TGenerateThumbnails.GetInput: String;
var
  AProcess : TProcess;
  Output   : TStringList;
  i, n     : Integer;
  s, Buf   : String;
begin
  Result := FFileName;
  if FYTDLP.IsEmpty then Exit;

  EnterCriticalSection(StreamLock);
  try
    if (StreamPage = FFileName) and not StreamURL.IsEmpty and
      (MinutesBetween(Now, StreamTime) < StreamMaxAgeMin) then
    begin
      Result := StreamURL;
      Exit;
    end;
  finally
    LeaveCriticalSection(StreamLock);
  end;

  Output   := TStringList.Create;
  AProcess := TProcess.Create(NIL);
  try
    AProcess.ShowWindow := swoHide;
    AProcess.Options    := [poUsePipes, poStderrToOutPut, poNoConsole];
    AProcess.Executable := FYTDLP;
    for i := 0 to High(FYTDLPArgs) do
      AProcess.Parameters.Add(FYTDLPArgs[i]);
    // a small video stream is enough for 120 px high thumbnails; h264 first,
    // every ffmpeg build decodes it
    AProcess.Parameters.AddStrings(['-g', '-f',
      'bv*[height<=480][vcodec^=avc1]/bv*[height<=480]/bv*/b',
      '--no-playlist', '--no-warnings', FFileName]);
    try
      AProcess.Execute;
      // read while it runs, a full pipe would block it
      s := '';
      while (AProcess.Running or (AProcess.Output.NumBytesAvailable > 0)) do
      begin
        if Terminated then
        begin
          AProcess.Terminate(0);
          Exit;
        end;
        n := AProcess.Output.NumBytesAvailable;
        if n > 0 then
        begin
          SetLength(Buf, n);
          n := AProcess.Output.Read(Buf[1], n);
          s := s + Copy(Buf, 1, n);
        end
        else
          Sleep(20);
      end;
      Output.Text := s;
    except
      Exit;
    end;

    for i := 0 to Output.Count-1 do
      if IsOnlineMedia(Trim(Output[i])) then
      begin
        Result := Trim(Output[i]);
        EnterCriticalSection(StreamLock);
        try
          StreamPage := FFileName;
          StreamURL  := Result;
          StreamTime := Now;
        finally
          LeaveCriticalSection(StreamLock);
        end;
        Break;
      end;
  finally
    AProcess.Free;
    Output.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TGenerateThumbnails.Execute;
var
  AProcess : TProcess;
  AParamArray : TStringArray;
  i, x : Integer;
  s, tmp, n, AInput : String;
begin
  if Length(FTimes) = 0 then Exit;
  AInput := ''; // the input of ffmpeg, only looked for if a thumbnail is missing

  AProcess := TProcess.Create(NIL);
  try
    AProcess.ShowWindow := swoHide;
    AProcess.Executable := Tools.FFmpeg;
    AParamArray := FFMPEG_Thumbnail.Split(' ');

    if not DirectoryExists(FTempDir) then
      CreateDir(FTempDir);

    try
      for i := 0 to High(FTimes) do
      begin
        if Terminated then Exit;

        // the files are named by time, so they are also a cache ("d" = 24-bit
        // with the display aspect ratio, anamorphic videos looked distorted).
        // With the Auto-crop of the player they are cropped too, and a cropped
        // one is another file (the crop is in its name): the full frame ones
        // stay as they are. Both go to the project (.tero1)
        n := (FTimes[i] - FVideoOffset).ToString + 'd';
        if not FCrop.IsEmpty then
          n := n + '_' + FCrop.Replace('crop=', '').Replace(':', '_');
        s := ConcatPaths([FTempDir, n + '.bmp']);
        // ffmpeg writes to a temporary name that is renamed when it ends well:
        // a ffmpeg killed when the thread is cancelled (another video, the
        // scene changes edited, Auto-crop...) used to leave a cut .bmp in the
        // cache, loaded as a valid thumbnail afterwards
        // The name is of this thread: a cancelled thread can still have its
        // ffmpeg writing the same thumbnail and in Windows the file is locked,
        // so the new one failed and the thumbnail didn't appear (#506)
        tmp := ConcatPaths([FTempDir, n + '_part' +
          IntToHex(PtrUInt(Self), SizeOf(Pointer)*2) + '.bmp']);

        if not FileExists(s) then
        begin
          if AInput.IsEmpty then
          begin
            AInput := GetInput;
            if Terminated then Exit;
          end;
          AProcess.Parameters.Clear;
          for x := 0 to High(AParamArray) do
          begin
            if AParamArray[x] = '%timestr' then
              AProcess.Parameters.Add(Max(FTimes[i] - FVideoOffset + FOffsetMS, 0).ToString + 'ms')
            else if AParamArray[x].Contains('%input') then
              AProcess.Parameters.Add(AInput)
            else if AParamArray[x].Contains('%output') then
              AProcess.Parameters.Add(tmp)
            else if not FCrop.IsEmpty and AParamArray[x].StartsWith('scale=') then
              AProcess.Parameters.Add(FCrop + ',' + AParamArray[x]) // crop before scale
            else
              AProcess.Parameters.Add(AParamArray[x]);
          end;

          RunAndWait(AProcess);
          if Terminated or (AProcess.ExitStatus <> 0) then
          begin
            if FileExists(tmp) then DeleteFile(tmp);
            if Terminated then Exit;
          end
          else if FileExists(tmp) then
          begin
            if FileExists(s) then DeleteFile(s);
            if not RenameFile(tmp, s) then DeleteFile(tmp);
          end;
        end;

        if FileExists(s) then
        begin
          FCurTime := FTimes[i];
          FCurFile := s;
          Synchronize(@DoReadySync);
        end;
      end;
    except
    end;
  finally
    AProcess.Free;
  end;
end;

// -----------------------------------------------------------------------------

initialization
  InitCriticalSection(StreamLock);

finalization
  DoneCriticalSection(StreamLock);

// -----------------------------------------------------------------------------

end.
