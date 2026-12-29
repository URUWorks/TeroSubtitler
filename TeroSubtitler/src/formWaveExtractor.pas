{*
 *  URUWorks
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

unit formWaveExtractor;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Dialogs, StdCtrls, ComCtrls, LCLTranslator, procLocalize;

type

  { TfrmWaveExtractor }

  TfrmWaveExtractor = class(TForm)
    btnExtract: TButton;
    btnClose: TButton;
    cboTrack: TComboBox;
    cboChannel: TComboBox;
    chkVoiceFilter: TCheckBox;
    lblStatus: TLabel;
    lblTimeElapsed: TLabel;
    lblTrack: TLabel;
    lblWait: TLabel;
    prbProgress: TProgressBar;
    procedure btnCloseClick(Sender: TObject);
    procedure btnExtractClick(Sender: TObject);
    procedure cboTrackChange(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    procedure DoAutoStart(Data: PtrInt);
  public
    AutoStart: Boolean; // start the extraction when shown (auto extract option)

  end;

var
  frmWaveExtractor: TfrmWaveExtractor;
  CancelExtraction: Boolean;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procConfig, procDialogs, UWSystem.Process,
  UWSystem.TimeUtils, StrUtils, formMain, MPVPlayer, MPVPlayer.Core, procFiles,
  procAudioExtract, Math;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmWaveExtractor }

// -----------------------------------------------------------------------------

procedure TfrmWaveExtractor.FormCreate(Sender: TObject);
begin
  FillComboWithAudioStreams(cboTrack);
  FillComboWithChannelChoices(cboChannel, Tools.AudioChannel);
  chkVoiceFilter.Checked := Tools.WaveformVoiceFilter;
  cboTrackChange(NIL);
  btnExtract.Enabled := (cboTrack.Items.Count > 0);
  CancelExtraction := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmWaveExtractor.cboTrackChange(Sender: TObject);
begin
  // a mono track has one channel only
  cboChannel.Enabled := (cboTrack.Items.Count > 0) and
    (AudioTrackLayout(cboTrack.ItemIndex) <> 'mono');
end;

// -----------------------------------------------------------------------------

procedure TfrmWaveExtractor.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  // the auto start queued in FormShow must not run on a freed form
  Application.RemoveAsyncCalls(Self);
  CloseAction := caFree;
  frmWaveExtractor := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmWaveExtractor.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
  if AutoStart and btnExtract.Enabled then
    Application.QueueAsyncCall(@DoAutoStart, 0); // once the window is shown
end;

// -----------------------------------------------------------------------------

procedure TfrmWaveExtractor.DoAutoStart(Data: PtrInt);
begin
  if btnExtract.Enabled then
    btnExtractClick(NIL);
end;

// -----------------------------------------------------------------------------

procedure TfrmWaveExtractor.btnCloseClick(Sender: TObject);
begin
  if cboTrack.Enabled then
    Close
  else
    CancelExtraction := True;
end;

// -----------------------------------------------------------------------------

procedure ProcessCB(const TimeElapsed: Double; var Cancel: Boolean);
begin
  frmWaveExtractor.lblTimeElapsed.Caption := Format(lngElapsedTime, [TimeToString(Trunc(TimeElapsed)*1000, 'mm:ss')]);
  Cancel := CancelExtraction;
end;

// -----------------------------------------------------------------------------

function IsOnlineMedia(const AFileName: String): Boolean;
begin
  Result := AFileName.ToLower.StartsWith('http://') or AFileName.ToLower.StartsWith('https://');
end;

// -----------------------------------------------------------------------------

function ResolveOnlineAudio(const AURL: String): String;
var
  Output: TStringList;
  Args: TStringArray;
  i: Integer;
begin
  // youtube & co: the direct url of the audio stream, given by yt-dlp (the
  // same tool mpv uses to play it). A direct link to a media file is used as is.
  Result := '';
  if (YTDLPFileName = '') or not FileExists(YTDLPFileName) then Exit;

  Output := NIL;
  try
    Args := Concat(YTDLPExtraArgs, ['-g', '-f', 'bestaudio/best', '--no-playlist', '--no-warnings', AURL]);
    if ExecuteAppLoop(YTDLPFileName, Args, Output) then
      for i := 0 to Output.Count-1 do
        if IsOnlineMedia(Trim(Output[i])) then
        begin
          Result := Trim(Output[i]);
          Break;
        end;
  finally
    Output.Free;
  end;
end;

// -----------------------------------------------------------------------------

// the audio of online media downloaded by yt-dlp to AFileName (the time and
// Cancel of the window work while it downloads). The file, or '' if it failed
function DownloadOnlineAudio(const AURL, AFileName: String): String;
var
  Args: TStringArray;
begin
  Result := '';
  if (YTDLPFileName = '') or not FileExists(YTDLPFileName) then Exit;
  if FileExists(AFileName) then DeleteFile(AFileName);

  frmWaveExtractor.lblStatus.Caption := lngDownloadingAudio;
  Application.ProcessMessages;
  // '%' starts a field of the yt-dlp output template
  Args := Concat(YTDLPExtraArgs, ['-f', 'bestaudio/best', '--no-playlist',
    '--no-warnings', '--no-part', '--force-overwrites', '-o',
    StringReplace(AFileName, '%', '%%', [rfReplaceAll]), AURL]);
  ExecuteApp(YTDLPFileName, Args, True, True, @ProcessCB);

  if CancelExtraction then
  begin
    if FileExists(AFileName) then DeleteFile(AFileName);
  end
  else if FileExists(AFileName) then
    Result := AFileName;
end;

// -----------------------------------------------------------------------------

procedure TfrmWaveExtractor.btnExtractClick(Sender: TObject);
var
  s, AInput: String;
  p: Boolean;
  ATrack: Integer;
  AParamArray: TStringArray;
  Downloaded: String;
begin
  Downloaded := '';
  if not FileExists(GetExtractAppFile) then
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]))
  else if (Tools.FFmpeg_ParamsForAudioExtract <> '') then
  begin
    CancelExtraction       := False;
    btnExtract.Enabled     := False;
    btnClose.Caption       := lngbtnCancel;
    cboTrack.Enabled       := False;
    cboChannel.Enabled     := False;
    chkVoiceFilter.Enabled := False;
    lblWait.Visible        := True;
    lblStatus.Visible      := True;
    lblTimeElapsed.Visible := True;
    lblStatus.Caption      := lngExtracting;

    Application.ProcessMessages;
    try
      if not DirectoryExists(WaveformsFolder) then
      begin
        if not ForceDirectories(WaveformsFolder) then
        begin
          ShowErrorMessageDialog(lngWriteDenieded);
          Exit;
        end;
      end;

      AInput := frmMain.MPV.Core.FileName;
      ATrack := cboTrack.ItemIndex;
      p := frmMain.MPV.Core.IsPlaying;
      if p then frmMain.MPV.Core.Pause;

      Downloaded := '';
      if IsOnlineMedia(AInput) then
      begin
        s := WaveformsFolder + OnlineMediaFileName(AInput, '.wav');
        // online media: yt-dlp downloads the audio and ffmpeg reads the file
        // (#527). ffmpeg reading the url of the stream failed with some
        // videos: YouTube refuses (403) a whole stream asked in one request,
        // yt-dlp asks it in parts and with the headers it needs
        Downloaded := DownloadOnlineAudio(AInput, WaveformsFolder + OnlineMediaFileName(AInput, '.audio'));
        if CancelExtraction then
        begin
          if p then frmMain.MPV.Core.Resume;
          Exit;
        end;
        if Downloaded <> '' then
        begin
          AInput := Downloaded;
          ATrack := 0; // only the audio stream
        end
        else
        begin
          // without yt-dlp or if it failed, as before: the url of the stream
          AInput := ResolveOnlineAudio(frmMain.MPV.Core.FileName);
          if AInput <> '' then
            ATrack := 0
          else
            AInput := frmMain.MPV.Core.FileName;
        end;
        lblStatus.Caption := lngExtracting;
      end
      else
        s := WaveformsFolder + ChangeFileExt(ExtractFileName(AInput), '.wav');

      // the channel and the voice filter, kept for the next time (also for
      // the auto extraction and for Audio to text)
      Tools.AudioChannel        := cboChannel.ItemIndex;
      Tools.WaveformVoiceFilter := chkVoiceFilter.Checked;
      AParamArray := AudioExtractParams(Tools.FFmpeg_ParamsForAudioExtract, AInput, s, ATrack,
        AudioExtractFilter(TAudioChannel(Max(cboChannel.ItemIndex, 0)), AudioTrackLayout(cboTrack.ItemIndex), chkVoiceFilter.Checked));

      ExecuteApp(GetExtractAppFile, AParamArray, True, True, @ProcessCB);

      // cancelled: ffmpeg leaves a half-written wav (the size of the data
      // still -1 in its header). Loading it left the timeline with length 0
      // but "peak data loaded", so "Click here to use the timeline" didn't
      // respond anymore
      if (Downloaded <> '') and FileExists(Downloaded) then DeleteFile(Downloaded);

      if CancelExtraction then
      begin
        if FileExists(s) then DeleteFile(s);
        if FileExists(ChangeFileExt(s, '.peak')) then DeleteFile(ChangeFileExt(s, '.peak'));
        if FileExists(ChangeFileExt(s, '.spectrogram')) then DeleteFile(ChangeFileExt(s, '.spectrogram'));
      end
      else if FileExists(s) and frmMain.WAVE.LoadWaveFromFile(s) then
      begin
        if not frmMain.actTimeline.Checked then frmMain.actTimeline.Execute;
        EnableActionsByTag([TAG_ACTION_AUDIO], True);
        // the shot changes of the video (its cache, e.g. the ones of a
        // project), as when the waveform is loaded from a file: without
        // them the timeline had no shot changes nor thumbnails until the
        // video was opened again (tester list of 17/12)
        if FileExists(frmMain.MPV.Core.FileName) and (frmMain.WAVE.GetSceneChangeCount = 0) then
          LoadShotChangesFileName(frmMain.MPV.Core.FileName);

        DeleteFile(s);
      end;

      if p then frmMain.MPV.Core.Resume;
    finally
      lblWait.Visible        := False;
      lblStatus.Visible      := False;
      lblTimeElapsed.Visible := False;
      btnExtract.Enabled     := True;
      btnClose.Caption       := lngbtnClose;
      cboTrack.Enabled       := True;
      chkVoiceFilter.Enabled := True;
      cboTrackChange(NIL);
      Close;
    end;
  end
end;

// -----------------------------------------------------------------------------

end.

