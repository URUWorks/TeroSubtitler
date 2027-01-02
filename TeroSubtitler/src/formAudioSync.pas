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
 *  Copyright (C) 2023-2027 URUWorks, uruworks@gmail.com.
 *}

unit formAudioSync;

// Sync with audio: the offset (and the change of frame rate) of all the
// entries that makes them match the voice of the media, without transcribing
// it (procAudioSync)

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Dialogs, StdCtrls, ComCtrls, Spin,
  LCLTranslator, procLocalize, procAudioSync;

type

  { TfrmAudioSync }

  TfrmAudioSync = class(TForm)
    btnAnalyze: TButton;
    btnApply: TButton;
    btnClose: TButton;
    cboTrack: TComboBox;
    cboChannel: TComboBox;
    chkVoiceFilter: TCheckBox;
    chkFPS: TCheckBox;
    lblInfo: TLabel;
    lblTrack: TLabel;
    lblMaxOffset: TLabel;
    lblSeconds: TLabel;
    lblStatus: TLabel;
    lblResult: TLabel;
    lblTimeElapsed: TLabel;
    prbProgress: TProgressBar;
    spnMaxOffset: TSpinEdit;
    procedure btnAnalyzeClick(Sender: TObject);
    procedure btnApplyClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure cboTrackChange(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FBusy   : Boolean;
    FResult : TAudioSyncResult;
    procedure SetBusy(const ABusy: Boolean);
    procedure ShowResult;
  public

  end;

var
  frmAudioSync: TfrmAudioSync;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procConfig, procDialogs, procColorTheme,
  procAudioExtract, procVST, procSubtitle, formMain, UWSystem.Process,
  UWSystem.TimeUtils, UWSubtitleAPI, Math;

{$R *.lfm}

var
  CancelSync: Boolean;
  SyncResult: TAudioSyncResult; // for ApplySync (VSTDoLoop)

// -----------------------------------------------------------------------------

procedure ProcessCB(const TimeElapsed: Double; var Cancel: Boolean);
begin
  frmAudioSync.lblTimeElapsed.Caption := Format(lngElapsedTime, [TimeToString(Trunc(TimeElapsed)*1000, 'mm:ss')]);
  Cancel := CancelSync;
end;

// -----------------------------------------------------------------------------

procedure SyncCB(const APercent: Integer; var ACancel: Boolean);
begin
  frmAudioSync.prbProgress.Position := APercent;
  Application.ProcessMessages;
  ACancel := CancelSync;
end;

// -----------------------------------------------------------------------------

procedure ApplySync(const Item: PUWSubtitleItem; const Index: Integer);
var
  it, ft: Integer;
begin
  // the sync is in times of the media, the entries have the video offset
  it := AudioSyncTime(Item^.InitialTime - Workspace.VideoOffset, SyncResult) + Workspace.VideoOffset;
  ft := AudioSyncTime(Item^.FinalTime - Workspace.VideoOffset, SyncResult) + Workspace.VideoOffset;
  // nothing before the start of the media
  it := Max(0, it);
  ft := Max(it, ft);
  SetSubtitleTimes(Index, it, ft, False, False);
end;

// -----------------------------------------------------------------------------

{ TfrmAudioSync }

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.FormCreate(Sender: TObject);
begin
  FillComboWithAudioStreams(cboTrack);
  FillComboWithChannelChoices(cboChannel, Tools.AudioChannel);
  cboTrackChange(NIL);
  btnAnalyze.Enabled := (cboTrack.Items.Count > 0);
  btnApply.Enabled   := False;
  lblResult.Caption  := '';
  lblStatus.Caption  := '';
  lblTimeElapsed.Caption := '';
  FBusy      := False;
  CancelSync := False;
  FResult    := Default(TAudioSyncResult);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // while working, closing cancels first
  if FBusy then
  begin
    CancelSync := True;
    CanClose := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  CloseAction  := caFree;
  frmAudioSync := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.cboTrackChange(Sender: TObject);
begin
  // a mono track has one channel only
  cboChannel.Enabled := not FBusy and (cboTrack.Items.Count > 0) and
    (AudioTrackLayout(cboTrack.ItemIndex) <> 'mono');
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.btnCloseClick(Sender: TObject);
begin
  if FBusy then
    CancelSync := True
  else
    Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.SetBusy(const ABusy: Boolean);
begin
  FBusy := ABusy;
  btnAnalyze.Enabled     := not ABusy and (cboTrack.Items.Count > 0);
  btnApply.Enabled       := not ABusy and FResult.Found and
    ((FResult.OffsetMs <> 0) or (FResult.Ratio <> 1));
  cboTrack.Enabled       := not ABusy;
  chkVoiceFilter.Enabled := not ABusy;
  chkFPS.Enabled         := not ABusy;
  spnMaxOffset.Enabled   := not ABusy;
  cboTrackChange(NIL);
  prbProgress.Visible    := ABusy;
  lblTimeElapsed.Visible := ABusy;
  if ABusy then
    btnClose.Caption := lngbtnCancel
  else
  begin
    btnClose.Caption  := lngbtnClose;
    lblStatus.Caption := '';
  end;
  // the main window can't be used meanwhile (closing the media...)
  SetMainMenuBusy(ABusy);
end;

// -----------------------------------------------------------------------------

function FPSToStr(const AFPS: Double): String;
begin
  Result := FormatFloat('0.###', AFPS);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.ShowResult;
var
  s, c: String;
begin
  if not FResult.Found then
  begin
    lblResult.Caption := lngAudioSyncNoVoice;
    Exit;
  end;

  if (FResult.OffsetMs = 0) and (FResult.Ratio = 1) then
    s := lngAudioSyncInSync + LineEnding
  else
    s := '';

  s := s + Format(lngAudioSyncOffset, [FormatFloat('+0.000;-0.000;0.000', FResult.OffsetMs / 1000)]) + LineEnding;

  if FResult.Ratio = 1 then
    s := s + lngAudioSyncSameSpeed
  else
    s := s + Format(lngAudioSyncSpeed, [FPSToStr(FResult.FromFPS), FPSToStr(FResult.ToFPS)]);
  s := s + LineEnding;

  case AudioSyncConfidenceLevel(FResult) of
    2: c := lngAudioSyncHigh;
    1: c := lngAudioSyncMedium;
  else
    c := lngAudioSyncLow;
  end;
  s := s + Format(lngAudioSyncConfidence, [c, Round(FResult.Agreement * 100)]);

  if AudioSyncConfidenceLevel(FResult) = 0 then
    s := s + LineEnding + LineEnding + lngAudioSyncLowWarning;

  lblResult.Caption := s;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.btnAnalyzeClick(Sender: TObject);
var
  wav: String;
  params: TStringArray;
  speech: TSpeechArray;
  intervals: TAudioSyncIntervals;
  i, n: Integer;
  wasPlaying: Boolean;
begin
  if frmMain.MPV.Core.FileName.StartsWith('http') then
  begin
    ShowErrorMessageDialog(lngFeatureNotAvailableFromURL);
    Exit;
  end;
  if not FileExists(GetExtractAppFile) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  // the entries, in times of the media
  SetLength(intervals, Subtitles.Count);
  n := 0;
  for i := 0 to Subtitles.Count-1 do
    if Subtitles[i].FinalTime > Subtitles[i].InitialTime then
    begin
      intervals[n].InitialTime := Subtitles[i].InitialTime - Workspace.VideoOffset;
      intervals[n].FinalTime   := Subtitles[i].FinalTime - Workspace.VideoOffset;
      Inc(n);
    end;
  SetLength(intervals, n);
  if n = 0 then
  begin
    ShowErrorMessageDialog(lngAudioSyncNoEntries);
    Exit;
  end;

  FResult := Default(TAudioSyncResult);
  lblResult.Caption := '';
  CancelSync := False;
  SetBusy(True);

  wasPlaying := frmMain.MPV.Core.IsPlaying;
  if wasPlaying then frmMain.MPV.Core.Pause;

  wav := ChangeFileExt(GetTempFileName, '.wav');
  try
    // the audio as for whisper: 16 kHz mono, the channel of the dialogue
    lblStatus.Caption := lngExtracting;
    prbProgress.Style := pbstMarquee;
    Application.ProcessMessages;
    Tools.AudioChannel := cboChannel.ItemIndex;
    params := AudioExtractParams(WHISPER_ffParams, frmMain.MPV.Core.FileName, wav,
      cboTrack.ItemIndex, AudioExtractFilter(TAudioChannel(Max(cboChannel.ItemIndex, 0)),
      AudioTrackLayout(cboTrack.ItemIndex), chkVoiceFilter.Checked));
    ExecuteApp(GetExtractAppFile, params, True, True, @ProcessCB);
    if CancelSync then Exit;
    if not FileExists(wav) then
    begin
      ShowErrorMessageDialog(lngAudioSyncFailed);
      Exit;
    end;

    // the voice
    lblStatus.Caption := lngAudioSyncDetectingVoice;
    prbProgress.Style := pbstNormal;
    prbProgress.Position := 0;
    Application.ProcessMessages;
    if not DetectSpeechFromWave(wav, speech, @SyncCB) then
    begin
      if not CancelSync then ShowErrorMessageDialog(lngAudioSyncFailed);
      Exit;
    end;

    // the entries against the voice
    lblStatus.Caption := lngAudioSyncMatching;
    prbProgress.Position := 0;
    Application.ProcessMessages;
    FResult := FindAudioSync(speech, intervals, spnMaxOffset.Value * 1000, chkFPS.Checked, @SyncCB);
    if CancelSync then
    begin
      FResult := Default(TAudioSyncResult);
      Exit;
    end;
    ShowResult;
  finally
    if FileExists(wav) then DeleteFile(wav);
    SetBusy(False);
    if wasPlaying then frmMain.MPV.Core.Resume;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioSync.btnApplyClick(Sender: TObject);
begin
  if not FResult.Found then Exit;
  SyncResult := FResult;
  VSTDoLoop(frmMain.VST, @ApplySync, dlAll, True, True);
  Close;
end;

// -----------------------------------------------------------------------------

end.
