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
    FYTDLP     : String;       // media from an url: yt-dlp downloads a copy
    FYTDLPArgs : TStringArray; // for ffmpeg (read in the main thread)
    procedure SetCrop(const ARect: TRect);
    procedure DoReadySync;
    procedure DoCancelledTerminate(Sender: TObject);
    function GetInput: String;
  protected
    procedure Execute; override;
  public
    constructor Create(const AVideoFile: String; const ATimes: TIntegerDynArray; const AFPS: Single; AOnReady: TThumbnailReadyEvent; AOnTerminate: TNotifyEvent = NIL; const AVideoOffset: Integer = 0);
    // cancels the thread (in the main thread): it doesn't call its events
    // anymore. Use it instead of OnTerminate := NIL, see Cancel
    procedure Cancel;
    property TempDir: String read FTempDir write FTempDir;
    // the black bars cropped in the player (Auto-crop, pixels of the decoded
    // video), set before Start: the thumbnails are made with the same crop
    property Crop: TRect write SetCrop;
  end;

// the folder of the thumbnails of a video (also a cache between sessions)
function GetThumbnailsCacheDir(const AVideoFile: String): String;
// the file of the thumbnail of a shot change (entry time) in that folder, as
// TGenerateThumbnails names it
function GetThumbnailCacheFile(const AVideoFile: String; const ATimeMS, AVideoOffset: Integer; const ACrop: TRect): String;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procConfig, Math, crc, LazFileUtils;

// -----------------------------------------------------------------------------

function IsOnlineMedia(const AFileName: String): Boolean;
begin
  Result := AFileName.ToLower.StartsWith('http://') or AFileName.ToLower.StartsWith('https://');
end;

// -----------------------------------------------------------------------------

// Media from an url: yt-dlp downloads a small copy of the video to the folder
// of its thumbnails, and ffmpeg reads it (#13). ffmpeg reading the url of the
// stream failed: YouTube refuses (403) a stream asked without the requests and
// headers of yt-dlp, the same reason of the waveform (#527).
// One download at a time for an url: a thread cancelled (the scene changes
// changed) lets its download end, killing yt-dlp could leave its child process
// writing the file (Windows), and the next thread waits for it
var
  DownloadLock : TRTLCriticalSection;
  DownloadBusy : String = ''; // the url being downloaded

const
  DownloadName = 'source.video';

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

function CropToFilter(const ARect: TRect): String;
begin
  if ARect.IsEmpty then
    Result := ''
  else
    Result := Format('crop=%d:%d:%d:%d', [ARect.Width, ARect.Height, ARect.Left, ARect.Top]);
end;

// -----------------------------------------------------------------------------

// the files are named by time, so they are also a cache ("d" = 24-bit with the
// display aspect ratio, anamorphic videos looked distorted). With the Auto-crop
// of the player they are cropped too, and a cropped one is another file (the
// crop is in its name): the full frame ones stay as they are. Both go to the
// project (.tero1)
function ThumbnailBaseName(const ATimeMS, AVideoOffset: Integer; const ACropFilter: String): String;
begin
  Result := (ATimeMS - AVideoOffset).ToString + 'd';
  if not ACropFilter.IsEmpty then
    Result := Result + '_' + ACropFilter.Replace('crop=', '').Replace(':', '_');
end;

// -----------------------------------------------------------------------------

function GetThumbnailCacheFile(const AVideoFile: String; const ATimeMS, AVideoOffset: Integer; const ACrop: TRect): String;
begin
  Result := ConcatPaths([GetThumbnailsCacheDir(AVideoFile),
    ThumbnailBaseName(ATimeMS, AVideoOffset, CropToFilter(ACrop)) + '.bmp']);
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
  FCrop := CropToFilter(ARect);
end;

// -----------------------------------------------------------------------------

procedure TGenerateThumbnails.DoReadySync;
begin
  // TBitmap is not thread safe: it's loaded in the main thread
  if Assigned(FOnReady) then
    FOnReady(Self, FCurTime, FCurFile);
end;

// -----------------------------------------------------------------------------

procedure TGenerateThumbnails.DoCancelledTerminate(Sender: TObject);
begin
  // nothing: the thread was cancelled, its owner doesn't wait for it anymore
end;

// -----------------------------------------------------------------------------

// OnTerminate must never be set to NIL while the thread is running: when the
// thread ends, TThread.DoTerminate (in the thread) checks
// Assigned(OnTerminate) and then waits in Synchronize for the main thread to
// run CallOnTerminate, which calls FOnTerminate(Self) without checking it
// again. If the main thread set OnTerminate := NIL in between (a shot change
// added/removed, another video, Auto-crop... while the thread was ending),
// CallOnTerminate called a NIL method: an access violation, re-raised in the
// thread by Synchronize (TThread.Synchronize / AfterConstruction in the crash
// log, with the focus in the timeline). Instead, the event is replaced by an
// empty method of the thread itself, alive until after DoTerminate.
// Main thread only (DoReadySync and CallOnTerminate run in it too)
procedure TGenerateThumbnails.Cancel;
begin
  FOnReady    := NIL;
  OnTerminate := @DoCancelledTerminate;
  Terminate;
end;

// -----------------------------------------------------------------------------

// What ffmpeg opens: the file, or for media from an url the copy that yt-dlp
// downloads (see DownloadLock). A direct link to a video file is read as is,
// and so is any url if yt-dlp is not there or the download fails
function TGenerateThumbnails.GetInput: String;
var
  AProcess : TProcess;
  i        : Integer;
  AFile    : String;
  Mine     : Boolean;
begin
  Result := FFileName;
  if FYTDLP.IsEmpty then Exit;

  // a link to a video file (.mp4, .mkv...): ffmpeg reads it
  AFile := LowerCase(ExtractFileExt(Copy(FFileName, 1, Pos('?', FFileName + '?')-1)));
  for i := 0 to High(TVideoExts) do
    if AFile = TVideoExts[i] then Exit;

  AFile := ConcatPaths([FTempDir, DownloadName]);
  Mine  := False;
  repeat
    EnterCriticalSection(DownloadLock);
    try
      if FileExists(AFile) then
      begin
        Result := AFile;
        Exit;
      end;
      if DownloadBusy <> FFileName then
      begin
        DownloadBusy := FFileName;
        Mine := True;
      end;
    finally
      LeaveCriticalSection(DownloadLock);
    end;
    if not Mine then
    begin
      // another thread is downloading it
      if Terminated then Exit;
      Sleep(200);
    end;
  until Mine;

  AProcess := TProcess.Create(NIL);
  try
    AProcess.ShowWindow := swoHide;
    AProcess.Options    := [poNoConsole];
    AProcess.Executable := FYTDLP;
    for i := 0 to High(FYTDLPArgs) do
      AProcess.Parameters.Add(FYTDLPArgs[i]);
    // a small video, without audio, is enough for 120 px high thumbnails;
    // h264 first, every ffmpeg build decodes it. A download cut before (Tero
    // closed) goes on from its .part
    AProcess.Parameters.AddStrings(['-f',
      'bv*[height<=360][vcodec^=avc1]/bv*[height<=360]/wv*/b',
      '--no-playlist', '--no-warnings', '-o',
      StringReplace(AFile, '%', '%%', [rfReplaceAll]), FFileName]);
    try
      AProcess.Execute;
      // not cancelled with the thread (see DownloadLock), only when Tero closes
      while AProcess.Running do
      begin
        if Application.Terminated then
        begin
          AProcess.Terminate(0);
          Break;
        end;
        Sleep(100);
      end;
    except
    end;
  finally
    AProcess.Free;
    EnterCriticalSection(DownloadLock);
    try
      DownloadBusy := '';
    finally
      LeaveCriticalSection(DownloadLock);
    end;
  end;

  if FileExists(AFile) then
    Result := AFile;
end;

// -----------------------------------------------------------------------------

procedure TGenerateThumbnails.Execute;
type
  TSlot = record
    Proc  : TProcess;
    Index : Integer; // of FTimes, -1 = free
    Tmp   : String;
    Final : String;
  end;
var
  AParamArray : TStringArray;
  Slots : array of TSlot;
  i, Next, Busy : Integer;
  s, n, AInput : String;

  procedure Deliver(const AIndex: Integer; const AFile: String);
  begin
    if FileExists(AFile) then
    begin
      FCurTime := FTimes[AIndex];
      FCurFile := AFile;
      Synchronize(@DoReadySync);
    end;
  end;

  procedure KillAll;
  var
    k: Integer;
  begin
    for k := 0 to High(Slots) do
      if Slots[k].Index >= 0 then
      begin
        try
          if Slots[k].Proc.Running then Slots[k].Proc.Terminate(0);
        except
        end;
        if FileExists(Slots[k].Tmp) then DeleteFile(Slots[k].Tmp);
        Slots[k].Index := -1;
      end;
  end;

  // the slot's ffmpeg ended: keep its thumbnail (renamed from the temporary
  // name) and give it to the main thread
  procedure Finish(var ASlot: TSlot);
  var
    AIndex: Integer;
  begin
    AIndex := ASlot.Index;
    ASlot.Index := -1;
    Dec(Busy);
    if ASlot.Proc.ExitStatus <> 0 then
    begin
      if FileExists(ASlot.Tmp) then DeleteFile(ASlot.Tmp);
    end
    else if FileExists(ASlot.Tmp) then
    begin
      if FileExists(ASlot.Final) then DeleteFile(ASlot.Final);
      if not RenameFile(ASlot.Tmp, ASlot.Final) then DeleteFile(ASlot.Tmp);
    end;
    Deliver(AIndex, ASlot.Final);
  end;

  procedure Launch(var ASlot: TSlot; const AIndex: Integer; const AFinal: String; const ABase: String);
  var
    k: Integer;
  begin
    // ffmpeg writes to a temporary name that is renamed when it ends well:
    // a ffmpeg killed when the thread is cancelled (another video, the scene
    // changes edited, Auto-crop...) used to leave a cut .bmp in the cache,
    // loaded as a valid thumbnail afterwards. The name is of this thread and
    // slot: a cancelled thread can still have its ffmpeg writing the same
    // thumbnail and in Windows the file is locked (#506)
    ASlot.Final := AFinal;
    ASlot.Tmp   := ConcatPaths([FTempDir, ABase + '_part' +
      IntToHex(PtrUInt(Self), SizeOf(Pointer)*2) + '_' + IntToStr(AIndex mod 100) + '.bmp']);
    ASlot.Proc.Parameters.Clear;
    for k := 0 to High(AParamArray) do
    begin
      if AParamArray[k] = '%timestr' then
        ASlot.Proc.Parameters.Add(Max(FTimes[AIndex] - FVideoOffset + FOffsetMS, 0).ToString + 'ms')
      else if AParamArray[k].Contains('%input') then
        ASlot.Proc.Parameters.Add(AInput)
      else if AParamArray[k].Contains('%output') then
        ASlot.Proc.Parameters.Add(ASlot.Tmp)
      else if not FCrop.IsEmpty and AParamArray[k].StartsWith('scale=') then
        ASlot.Proc.Parameters.Add(FCrop + ',' + AParamArray[k]) // crop before scale
      else
        ASlot.Proc.Parameters.Add(AParamArray[k]);
    end;
    try
      ASlot.Proc.Execute;
      ASlot.Index := AIndex;
      Inc(Busy);
    except
      // ffmpeg could not be started: nothing to wait for
      ASlot.Index := -1;
    end;
  end;

begin
  if Length(FTimes) = 0 then Exit;
  AInput := ''; // the input of ffmpeg, only looked for if a thumbnail is missing
  AParamArray := FFMPEG_Thumbnail.Split(' ');

  // several ffmpeg at a time: each one only seeks and decodes one frame, so
  // most of its time is opening the file and seeking, not using the cpu.
  // Half the cores, 2 to 4 (the player keeps playing meanwhile)
  SetLength(Slots, EnsureRange(TThread.ProcessorCount div 2, 2, 4));
  for i := 0 to High(Slots) do
  begin
    Slots[i].Proc := TProcess.Create(NIL);
    Slots[i].Proc.ShowWindow := swoHide;
    Slots[i].Proc.Executable := Tools.FFmpeg;
    Slots[i].Index := -1;
  end;
  Busy := 0;

  try
    if not DirectoryExists(FTempDir) then
      CreateDir(FTempDir);

    try
      Next := 0;
      while (Next <= High(FTimes)) or (Busy > 0) do
      begin
        if Terminated then Exit;

        // collect the ended ones
        for i := 0 to High(Slots) do
          if (Slots[i].Index >= 0) and not Slots[i].Proc.Running then
            Finish(Slots[i]);

        // fill the free slots, in order of time. The cached ones are given
        // right away
        for i := 0 to High(Slots) do
        begin
          while (Slots[i].Index < 0) and (Next <= High(FTimes)) do
          begin
            if Terminated then Exit;
            // named by time, a cache (see ThumbnailBaseName)
            n := ThumbnailBaseName(FTimes[Next], FVideoOffset, FCrop);
            s := ConcatPaths([FTempDir, n + '.bmp']);
            if FileExists(s) then
              Deliver(Next, s)
            else
            begin
              if AInput.IsEmpty then
              begin
                AInput := GetInput;
                if Terminated then Exit;
              end;
              Launch(Slots[i], Next, s, n);
            end;
            Inc(Next);
          end;
        end;

        // wait without spinning a core at 100%
        if Busy > 0 then Sleep(10);
      end;
    except
    end;
  finally
    KillAll;
    for i := 0 to High(Slots) do
      Slots[i].Proc.Free;
  end;
end;

// -----------------------------------------------------------------------------

initialization
  InitCriticalSection(DownloadLock);

finalization
  DoneCriticalSection(DownloadLock);

// -----------------------------------------------------------------------------

end.
