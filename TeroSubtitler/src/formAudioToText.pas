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

unit formAudioToText;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  ExtCtrls,
  UWRadioButton, UWCheckBox, LCLIntf, LCLTranslator, Spin, procLocalize,
  procTextSync;

type

  { TfrmAudioToText }

  TfrmAudioToText = class(TForm)
    btnGenerate: TButton;
    btnClose: TButton;
    btnModel: TButton;
    btnEngine: TButton;
    cboLanguage: TComboBox;
    cboEngine: TComboBox;
    cboTrack: TComboBox;
    cboChannel: TComboBox;
    cboModel: TComboBox;
    cboModel1: TComboBox;
    lblLanguage: TLabel;
    lblEngine: TLabel;
    lblStatus: TLabel;
    lblTimeElapsed: TLabel;
    lblTrack: TLabel;
    lblModel: TLabel;
    lblModel1: TLabel;
    lblWait: TLabel;
    prbProgress: TProgressBar;
    rbnAddSubtitlesWhileTranscribing: TUWRadioButton;
    rbnLoadSubtitlesAfterTranscript: TUWRadioButton;
    chkTranslate: TUWCheckBox;
    chkMultilingual: TUWCheckBox;
    spnMaxLineLength: TSpinEdit;
    spnMaxLineCount: TSpinEdit;
    chkMaxLineLength: TUWCheckBox;
    pnlTextMode: TPanel;
    rbnNewEntries: TUWRadioButton;
    rbnSyncText: TUWRadioButton;
    rbnSmartSegment: TUWRadioButton;
    chkMaxLineCount: TUWCheckBox;
    chkSounds: TUWCheckBox;
    chkDemucs: TUWCheckBox;
    chkSpeakers: TUWCheckBox;
    spnSpeakers: TSpinEdit;
    procedure btnCloseClick(Sender: TObject);
    procedure btnEngineClick(Sender: TObject);
    procedure btnGenerateClick(Sender: TObject);
    procedure btnModelClick(Sender: TObject);
    procedure cboEngineSelect(Sender: TObject);
    procedure cboTrackChange(Sender: TObject);
    procedure chkDemucsChange(Sender: TObject);
    procedure cboLanguageSelect(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure rbnAddSubtitlesWhileTranscribingChange(Sender: TObject);
    procedure rbnSyncTextChange(Sender: TObject);
  private
    FKeepSounds: Boolean;
    FMultilingual: Boolean;
    FSpeakers: Boolean;
    FUseMaxLineLength: Boolean;
    function SeparateVoice(const AWave: String): Boolean;
    procedure RefreshModelsList;
    procedure SetControlsEnabled(const AValue: Boolean);
    procedure OpenFolderClick(Sender: TObject);
    procedure CheckEngineOptions;
    function SyncTexts(const AFileName, AFallbackFile: String): Boolean;
    function LoadWords(const AFileName, AFallbackFile: String; out AWords: TSyncWords): Boolean;
    function UseWhisperDTW: Boolean;
    procedure GetWordsFiles(const AWaveFile, ASrtFile: String; out AWordsFile, AFallbackFile: String);
    function SmartSegment(const AWordsFile, AFallbackFile, ASrtFile, ALanguage: String): Boolean;
    function GetCleanOptions: TSegmentOptions;
    procedure CleanTranscriptionFile(const ASrtFile: String; const AJoinFragments: Boolean);
    procedure CleanTranscribedEntries(const AFrom: Integer);
    procedure ApplySpeakers(const ASpeakers: TSpeakerTimes);
    procedure EditCustomEngine;
    procedure TranscribeWithCustomEngine(const AWave: String; const AIsPlaying: Boolean);
  private
    FGenerateCaption: String; // the one of the form (translated): new entries
  public

  end;

var
  frmAudioToText: TfrmAudioToText;
  CancelProcess: Boolean;

// -----------------------------------------------------------------------------

implementation

uses
  procWorkspace, procConfig, procDialogs, procTypes, UWSystem.TimeUtils,
  procAudioExtract, Math, FileUtil,
  formMain, UWSystem.Process, procFiles, procForms, StrUtils,
  procSubtitle, procVST, UWSubtitleAPI.Formats, UWSystem.SysUtils,
  UWSystem.ThreadProcess, UWSubtitleAPI, UWSubtitleAPI.Tags,
  procUndo;

type

  TCultureInfo = record
    CultureName : AnsiString;
    DisplayName : String;
  end;

const

  MaxCultureItems = 101;
  CultureInfo: array[0..MaxCultureItems-1] of TCultureInfo =
  (
    (CultureName: 'auto'; DisplayName: 'Detect'),
    (CultureName: 'en'; DisplayName: 'English'),
    (CultureName: 'zh'; DisplayName: 'Chinese'),
    (CultureName: 'de'; DisplayName: 'German'),
    (CultureName: 'es'; DisplayName: 'Spanish'),
    (CultureName: 'ru'; DisplayName: 'Russian'),
    (CultureName: 'ko'; DisplayName: 'Korean'),
    (CultureName: 'fr'; DisplayName: 'French'),
    (CultureName: 'ja'; DisplayName: 'Japanese'),
    (CultureName: 'pt'; DisplayName: 'Portuguese'),
    (CultureName: 'tr'; DisplayName: 'Turkish'),
    (CultureName: 'pl'; DisplayName: 'Polish'),
    (CultureName: 'ca'; DisplayName: 'Catalan'),
    (CultureName: 'nl'; DisplayName: 'Dutch'),
    (CultureName: 'ar'; DisplayName: 'Arabic'),
    (CultureName: 'sv'; DisplayName: 'Swedish'),
    (CultureName: 'it'; DisplayName: 'Italian'),
    (CultureName: 'id'; DisplayName: 'Indonesian'),
    (CultureName: 'hi'; DisplayName: 'Hindi'),
    (CultureName: 'fi'; DisplayName: 'Finnish'),
    (CultureName: 'vi'; DisplayName: 'Vietnamese'),
    (CultureName: 'he'; DisplayName: 'Hebrew'),
    (CultureName: 'uk'; DisplayName: 'Ukrainian'),
    (CultureName: 'el'; DisplayName: 'Greek'),
    (CultureName: 'ms'; DisplayName: 'Malay'),
    (CultureName: 'cs'; DisplayName: 'Czech'),
    (CultureName: 'ro'; DisplayName: 'Romanian'),
    (CultureName: 'da'; DisplayName: 'Danish'),
    (CultureName: 'hu'; DisplayName: 'Hungarian'),
    (CultureName: 'ta'; DisplayName: 'Tamil'),
    (CultureName: 'no'; DisplayName: 'Norwegian'),
    (CultureName: 'th'; DisplayName: 'Thai'),
    (CultureName: 'ur'; DisplayName: 'Urdu'),
    (CultureName: 'hr'; DisplayName: 'Croatian'),
    (CultureName: 'bg'; DisplayName: 'Bulgarian'),
    (CultureName: 'lt'; DisplayName: 'Lithuanian'),
    (CultureName: 'la'; DisplayName: 'Latin'),
    (CultureName: 'mi'; DisplayName: 'Maori'),
    (CultureName: 'ml'; DisplayName: 'Malayalam'),
    (CultureName: 'cy'; DisplayName: 'Welsh'),
    (CultureName: 'sk'; DisplayName: 'Slovak'),
    (CultureName: 'te'; DisplayName: 'Telugu'),
    (CultureName: 'fa'; DisplayName: 'Persian'),
    (CultureName: 'lv'; DisplayName: 'Latvian'),
    (CultureName: 'bn'; DisplayName: 'Bengali'),
    (CultureName: 'sr'; DisplayName: 'Serbian'),
    (CultureName: 'az'; DisplayName: 'Azerbaijani'),
    (CultureName: 'sl'; DisplayName: 'Slovenian'),
    (CultureName: 'kn'; DisplayName: 'Kannada'),
    (CultureName: 'et'; DisplayName: 'Estonian'),
    (CultureName: 'mk'; DisplayName: 'Macedonian'),
    (CultureName: 'br'; DisplayName: 'Breton'),
    (CultureName: 'eu'; DisplayName: 'Basque'),
    (CultureName: 'is'; DisplayName: 'Icelandic'),
    (CultureName: 'hy'; DisplayName: 'Armenian'),
    (CultureName: 'ne'; DisplayName: 'Nepali'),
    (CultureName: 'mn'; DisplayName: 'Mongolian'),
    (CultureName: 'bs'; DisplayName: 'Bosnian'),
    (CultureName: 'kk'; DisplayName: 'Kazakh'),
    (CultureName: 'sq'; DisplayName: 'Albanian'),
    (CultureName: 'sw'; DisplayName: 'Swahili'),
    (CultureName: 'gl'; DisplayName: 'Galician'),
    (CultureName: 'mr'; DisplayName: 'Marathi'),
    (CultureName: 'pa'; DisplayName: 'Punjabi'),
    (CultureName: 'si'; DisplayName: 'Sinhala'),
    (CultureName: 'km'; DisplayName: 'Khmer'),
    (CultureName: 'sn'; DisplayName: 'Shona'),
    (CultureName: 'yo'; DisplayName: 'Yoruba'),
    (CultureName: 'so'; DisplayName: 'Somali'),
    (CultureName: 'af'; DisplayName: 'Afrikaans'),
    (CultureName: 'oc'; DisplayName: 'Occitan'),
    (CultureName: 'ka'; DisplayName: 'Georgian'),
    (CultureName: 'be'; DisplayName: 'Belarusian'),
    (CultureName: 'tg'; DisplayName: 'Tajik'),
    (CultureName: 'sd'; DisplayName: 'Sindhi'),
    (CultureName: 'gu'; DisplayName: 'Gujarati'),
    (CultureName: 'am'; DisplayName: 'Amharic'),
    (CultureName: 'yi'; DisplayName: 'Yiddish'),
    (CultureName: 'lo'; DisplayName: 'Lao'),
    (CultureName: 'uz'; DisplayName: 'Uzbek'),
    (CultureName: 'fo'; DisplayName: 'Faroese'),
    (CultureName: 'ht'; DisplayName: 'Haitian creole'),
    (CultureName: 'ps'; DisplayName: 'Pashto'),
    (CultureName: 'tk'; DisplayName: 'Turkmen'),
    (CultureName: 'nn'; DisplayName: 'Nynorsk'),
    (CultureName: 'mt'; DisplayName: 'Maltese'),
    (CultureName: 'sa'; DisplayName: 'Sanskrit'),
    (CultureName: 'lb'; DisplayName: 'Luxembourgish'),
    (CultureName: 'my'; DisplayName: 'Myanmar'),
    (CultureName: 'bo'; DisplayName: 'Tibetan'),
    (CultureName: 'tl'; DisplayName: 'Tagalog'),
    (CultureName: 'mg'; DisplayName: 'Malagasy'),
    (CultureName: 'as'; DisplayName: 'Assamese'),
    (CultureName: 'tt'; DisplayName: 'Tatar'),
    (CultureName: 'haw'; DisplayName: 'Hawaiian'),
    (CultureName: 'ln'; DisplayName: 'Lingala'),
    (CultureName: 'ha'; DisplayName: 'Hausa'),
    (CultureName: 'ba'; DisplayName: 'Bashkir'),
    (CultureName: 'jw'; DisplayName: 'Javanese'),
    (CultureName: 'su'; DisplayName: 'Sundanese'),
    (CultureName: 'yue'; DisplayName: 'Cantonese')
  );

{$R *.lfm}

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

procedure FillComboWithWhisperLanguages(const Combo: TCombobox; const Index: Integer = 0);
var
  i: Integer;
begin
  with Combo do
  begin
    Items.BeginUpdate;
    Clear;
    for i := 0 to Length(CultureInfo)-1 do
      Items.Add(CultureInfo[i].DisplayName);
    ItemIndex := Index;
    Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

{ TfrmAudioToText }

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.FormCreate(Sender: TObject);
begin
  FGenerateCaption := btnGenerate.Caption;
  FillComboWithWhisperEngines(cboEngine, Integer(Tools.WhisperEngine));
  FillComboWithWhisperLanguages(cboLanguage, 0);
  FillComboWithAudioStreams(cboTrack);
  FillComboWithChannelChoices(cboChannel, Tools.AudioChannel);
  cboTrackChange(NIL);
  // only checked when demucs is there (see chkDemucsChange)
  chkDemucs.Checked := Tools.DemucsVoice and (FindDemucs <> '');
  chkDemucs.OnChange := @chkDemucsChange;
  cboLanguage.Items[0] := lngDetect;
  btnGenerate.Enabled := (cboTrack.Items.Count > 0);
  CancelProcess := False;
  spnMaxLineLength.Value := AppOptions.Conventions.CPL;
  spnMaxLineCount.Value := AppOptions.Conventions.MaxLines;
  // keep the texts of the entries, only their times from the audio
  rbnSyncText.Enabled := Subtitles.Count > 0;
  cboEngineSelect(NIL);

  {$IFNDEF WINDOWS}
  PrepareCustomControls(Self);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.cboTrackChange(Sender: TObject);
begin
  // a mono track has one channel only
  cboChannel.Enabled := (cboTrack.Items.Count > 0) and
    (AudioTrackLayout(cboTrack.ItemIndex) <> 'mono');
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.chkDemucsChange(Sender: TObject);
begin
  if chkDemucs.Checked and (FindDemucs = '') then
  begin
    chkDemucs.Checked := False;
    ShowErrorMessageDialog(lngDemucsNotFound);
  end;
  Tools.DemucsVoice := chkDemucs.Checked;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  frmAudioToText := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
  // The color theme paints every TPanel with the "Window" color (and a raised
  // bevel in light mode); this one is only a container for the radio buttons,
  // so it must look like the form background
  pnlTextMode.Color      := Color;
  pnlTextMode.BevelOuter := bvNone;
  pnlTextMode.BevelColor := Color;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.btnCloseClick(Sender: TObject);
begin
  if (cboTrack.Items.Count = 0) or btnGenerate.Enabled then
    Close
  else
    CancelProcess := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.btnEngineClick(Sender: TObject);
begin
  // Additional engine params
  with Tools do
    if WhisperEngine = TWhisperEngine.CustomEngine then
      EditCustomEngine
    else if WhisperEngine = TWhisperEngine.WhisperCPP then
      WhisperCPP_Additional := InputDialog('Whisper.CPP', lngAdditionalParams, WhisperCPP_Additional)
    else
      FasterWhisper_Additional := InputDialog('Faster-Whisper', lngAdditionalParams, FasterWhisper_Additional);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.btnModelClick(Sender: TObject);
begin
  // model download
  ShowAudioToTextModels;
  RefreshModelsList;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.cboEngineSelect(Sender: TObject);
begin
  Tools.WhisperEngine := TWhisperEngine(cboEngine.ItemIndex);
  RefreshModelsList;
  CheckEngineOptions;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.cboLanguageSelect(Sender: TObject);
begin
  CheckEngineOptions;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.rbnAddSubtitlesWhileTranscribingChange(Sender: TObject
  );
begin
  CheckEngineOptions;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.rbnSyncTextChange(Sender: TObject);
begin
  // only one of them (radio buttons): new entries, synchronize or segment
  if rbnSyncText.Checked or rbnSmartSegment.Checked then
    rbnLoadSubtitlesAfterTranscript.Checked := True;

  CheckEngineOptions;
end;

// -----------------------------------------------------------------------------

procedure ProcessCB(const TimeElapsed: Double; var Cancel: Boolean);
begin
  frmAudioToText.lblTimeElapsed.Caption := Format(lngElapsedTime, [TimeToString(Trunc(TimeElapsed)*1000, 'mm:ss')]);
  Cancel := CancelProcess;
end;

// -----------------------------------------------------------------------------

// Demucs separates the voice of the track (the channel chosen) and AWave, the
// audio for whisper, is replaced by it. False if it failed or was cancelled:
// AWave stays the whole audio
function TfrmAudioToText.SeparateVoice(const AWave: String): Boolean;
var
  ADir, AInput, AVocals, ADemucs, AFilter, ALayout: String;
  AParamArray: TStringArray;
begin
  Result := False;
  ADemucs := FindDemucs;
  if ADemucs = '' then Exit;

  ADir := ChangeFileExt(AWave, '') + '_demucs';
  AInput := ConcatPaths([ADir, 'audio.wav']);
  AVocals := DemucsVocalsFile(ADir);
  if not ForceDirectories(ADir) then Exit;
  try
    lblStatus.Caption := lngSeparatingVoice;
    Application.ProcessMessages;

    // the track again, at the quality demucs was trained with
    ALayout := AudioTrackLayout(cboTrack.ItemIndex);
    AFilter := AudioExtractFilter(TAudioChannel(Max(cboChannel.ItemIndex, 0)), ALayout, False);
    AParamArray := AudioExtractParams(DEMUCS_ffParams, frmMain.MPV.Core.FileName, AInput, cboTrack.ItemIndex, AFilter);
    if AFilter.IsEmpty then
      AParamArray := Concat(['-ac', '2'], AParamArray); // a 5.1 to stereo
    if not ExecuteApp(GetExtractAppFile, AParamArray, True, True, @ProcessCB) or
      CancelProcess or not FileExists(AInput) then Exit;

    if not ExecuteApp(ADemucs, DemucsParams(AInput, ADir), True, True, @ProcessCB) or
      CancelProcess or not FileExists(AVocals) then Exit;

    // the voice, as whisper wants it
    AParamArray := AudioExtractParams(DEMUCS_VoiceToWhisper, AVocals, AWave + '.voice.wav', 0, '');
    if not ExecuteApp(GetExtractAppFile, AParamArray, True, True, @ProcessCB) or
      CancelProcess or not FileExists(AWave + '.voice.wav') then Exit;

    DeleteFile(AWave);
    Result := RenameFile(AWave + '.voice.wav', AWave);
  finally
    if FileExists(AWave + '.voice.wav') then DeleteFile(AWave + '.voice.wav');
    DeleteDirectory(ADir, False);
    lblStatus.Caption := lngExtracting;
  end;
end;

// -----------------------------------------------------------------------------

// "[00:01.000 --> 00:03.500] text" (faster-whisper, mm:ss.zzz until one
// hour, then hh:mm:ss.zzz) or "[00:00:01.000 --> 00:00:03.500]   text"
// (whisper.cpp)
function ParseWhisperLine(const ALine: String; out AInitialTime, AFinalTime: Integer; out AText: String): Boolean;

  function ToMs(const ATime: String): Integer;
  begin
    // without hours if there is only one ':'
    Result := StringToTime(ATime, ATime.CountChar(':') < 2);
  end;

var
  p1, p2, p3: Integer;
begin
  Result := False;
  p1 := Pos('[', ALine);
  p2 := Pos('-->', ALine);
  p3 := PosEx(']', ALine, p2+3);
  if (p1 = 0) or (p2 <= p1) or (p3 = 0) then Exit;

  AInitialTime := ToMs(Trim(Copy(ALine, p1+1, p2-p1-1)));
  AFinalTime   := ToMs(Trim(Copy(ALine, p2+3, p3-p2-3)));
  AText        := Trim(Copy(ALine, p3+1, Length(ALine)));
  Result       := True;
end;

// -----------------------------------------------------------------------------

procedure ThreadProcessCB(Output: String; var ATerminate: Boolean);
var
  sl : TStringList;
  i, it, ft : Integer;
  s : String;
begin
  ATerminate := CancelProcess;
  if Output.IsEmpty then Exit;
  //Sleep(100);
  //WriteLn(Output);
  //Application.ProcessMessages;
  // process output received
  sl := TStringList.Create;
  try
    sl.Text := Output;

    for i := 0 to sl.Count-1 do
    begin
      if Tools.WhisperEngine = WhisperCPP then
      begin
        // Subtitle info
        if ParseWhisperLine(sl[i], it, ft, Output) then
          VSTSelectNode(frmMain.VST, InsertSubtitle(frmMain.VST.RootNodeCount+1, it, ft, Output, '', False, True), True, True);
        // Progress
        if Pos('progress =', sl[i]) > 0 then
        begin
          it := sl[i].LastIndexOf(' ');
          ft := sl[i].Length-it;
          s  := Copy(sl[i], it+1, ft-1).Trim;
          frmAudioToText.prbProgress.Position   := s.ToInteger;
          frmAudioToText.lblTimeElapsed.Caption := s + '%';
        end;
      end
      else
      begin
        // Subtitle info (after one hour the times have hours, before only
        // the lines with '-->' at 12 were read, so it stopped at 59:59)
        if ParseWhisperLine(sl[i], it, ft, Output) then
          VSTSelectNode(frmMain.VST, InsertSubtitle(frmMain.VST.RootNodeCount+1, it, ft, Output, '', False, True), True, True);
      end;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

// the custom engine: its output is kept (the end of it) to show it if it
// fails, and it's cancelled with the button
var
  CustomEngineOutput: String = '';

procedure CustomEngineCB(Output: String; var ATerminate: Boolean);
begin
  ATerminate := CancelProcess;
  if Output.IsEmpty then Exit;
  CustomEngineOutput := CustomEngineOutput + Output;
  if Length(CustomEngineOutput) > 4000 then
    CustomEngineOutput := Copy(CustomEngineOutput, Length(CustomEngineOutput)-2999, 3000);
end;

// -----------------------------------------------------------------------------

procedure ThreadProcessCBTime(const ATime: Double);
begin
  if Tools.WhisperEngine <> WhisperCPP then
    frmAudioToText.lblTimeElapsed.Caption := Format(lngElapsedTime, [TimeToString(Trunc(ATime)*1000, 'mm:ss')]);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.btnGenerateClick(Sender: TObject);
const
  pyEnvironment = 'PYTHONUTF8=1;PYTHONIOENCODING=utf-8;PYTHONLEGACYWINDOWSSTDIO=utf-8';

var
  s, ss, cn, model, modelpath, srtfile: String;
  i: Integer;
  AParamArray: TStringArray;
  AEnvironment: TStringArray;
  isPlaying: Boolean;
  TimerSub: Boolean;
  FirstNew: Integer;
  R: TUWThreadProcessResult;
  wfile, wfallback: String;
  jsonfile: String;
  Speakers: TSpeakerTimes;
begin
  if frmMain.MPV.Core.FileName.StartsWith('http') then
    ShowErrorMessageDialog(lngFeatureNotAvailableFromURL)
  else if not FileExists(GetExtractAppFile) then
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]))
  else if (Tools.WhisperEngine = TWhisperEngine.CustomEngine) and (Trim(Tools.CustomEngine) = '') then
    // the custom engine without its command yet
    EditCustomEngine
  else if not FileExists(GetAudioToTextAppFile) then
    ShowErrorMessageDialog(Format(lngExtractAppError, [ExtractFileName(GetAudioToTextAppFile(True))]))
  else if (cboModel.Items.Count = 0) and (Tools.WhisperEngine <> TWhisperEngine.CustomEngine) then
    btnModel.SetFocus
  else if (Tools.FFmpeg_ParamsForAudioExtract <> '') and ((Tools.WhisperEngine = TWhisperEngine.CustomEngine) or
    (((Tools.WhisperCPP_Params <> '') or (Tools.FasterWhisper_Params <> '')) and (cboModel.ItemIndex >= 0))) then
  begin
    CancelProcess     := False;
    lblStatus.Caption := lngExtracting;
    // read before the controls are disabled (the cleanup is at the end)
    FKeepSounds       := chkSounds.Checked and chkSounds.Enabled;
    FMultilingual     := chkMultilingual.Checked and chkMultilingual.Enabled;
    FUseMaxLineLength := chkMaxLineLength.Checked and chkMaxLineLength.Enabled;
    FSpeakers         := chkSpeakers.Checked and chkSpeakers.Enabled;
    SetLength(Speakers, 0);
    SetControlsEnabled(False);
    // the main window can't be used meanwhile: closing the media, opening
    // another subtitle... while transcribing
    SetMainMenuBusy(True);

    TimerSub := frmMain.TimerPlayback.Enabled;
    frmMain.TimerPlayback.Enabled := False;

    isPlaying := frmMain.MPV.Core.IsPlaying;
    if isPlaying then
      frmMain.MPV.Core.Pause;

    Application.ProcessMessages;
    try
      SetLength(AEnvironment, 0);

      // extract wave file, ffmpeg -i input.mp3 -ar 16000 -ac 1 -c:a pcm_s16le output.wav
      s := ChangeFileExt(GetTempFileName, '.wav');
      // only the channel of the dialogue (#408), e.g. the center one of a 5.1:
      // whisper hears less music and effects. Kept for the next time
      Tools.AudioChannel := cboChannel.ItemIndex;
      AParamArray := AudioExtractParams(WHISPER_ffParams, frmMain.MPV.Core.FileName, s, cboTrack.ItemIndex,
        AudioExtractFilter(TAudioChannel(Max(cboChannel.ItemIndex, 0)), AudioTrackLayout(cboTrack.ItemIndex), False));

      if ExecuteApp(GetExtractAppFile, AParamArray, True, True, @ProcessCB) then
      begin
        SetLength(AParamArray, 0);

        // the voice alone, without the music and the effects (Demucs). If it
        // fails, the whole audio as before
        if chkDemucs.Checked and not CancelProcess and FileExists(s) then
          if not SeparateVoice(s) and not CancelProcess then
            ShowErrorMessageDialog(lngDemucsFailed);

        // cancelled while extracting the audio: the wave is cut, it was
        // transcribed anyway (and cancelled at once, with an error)
        if CancelProcess then
        begin
          DeleteFile(s);
          if isPlaying then frmMain.MPV.Core.Resume;
          Exit;
        end;

        if FileExists(s) then // wave extracted
        begin
          // the custom engine (#476): its command writes the srt, nothing else
          // of whisper is used (the finally restores the window)
          if Tools.WhisperEngine = TWhisperEngine.CustomEngine then
          begin
            TranscribeWithCustomEngine(s, isPlaying);
            Exit;
          end;

          // do transcribe, main -m models/ggml-base.en.bin -l en -osrt -of outputfile.srt -f samples/jfk.wav
          ss := GetAudioToTextParams;
          cn := CultureInfo[cboLanguage.ItemIndex].CultureName;

          if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
          begin
            if rbnSyncText.Checked or rbnSmartSegment.Checked then
            begin
              // one word per segment, with its times
              ss.Insert(ss.IndexOf(' -osrt'), ' -ml 1 -sow');
              // whisper-cli (1.8+): full json with the dtw time of each token,
              // more precise; dtw doesn't work with flash attention (-nfa)
              if UseWhisperDTW then
                ss.Insert(ss.IndexOf(' -osrt'), ' -ojf -dtw ' + WhisperDTWPreset(cboModel.Text) + ' -nfa');
              if rbnSmartSegment.Checked and chkTranslate.Checked then
                ss.Insert(ss.IndexOf(' -osrt'), ' -tr');
            end
            else
            begin
              if rbnAddSubtitlesWhileTranscribing.Checked then
                ss.Insert(ss.IndexOf(' -osrt'), ' -pp');

              if chkTranslate.Checked then
                ss.Insert(ss.IndexOf(' -osrt'), ' -tr');

              if chkMaxLineLength.Checked then
                ss.Insert(ss.IndexOf(' -osrt'), ' -ml ' + IntToStr(spnMaxLineLength.Value));
            end;

            // without the previous text as context: whisper can get stuck
            // repeating it (mostly with silence or music at the end)
            if (Pos('-mc ', Tools.WhisperCPP_Additional + ' ') = 0) and
              (Pos('--max-context', Tools.WhisperCPP_Additional) = 0) then
              ss.Insert(ss.IndexOf(' -osrt'), ' -mc 0');

            // the sounds ([Music]...): whisper.cpp writes them unless -sns
            // (--suppress-nst) is given, the cleanup keeps or removes them

            if not Tools.WhisperCPP_Additional.IsEmpty then
              ss := ss + ' ' + Tools.WhisperCPP_Additional;

            model := ConcatPaths([WhisperModelsFolder, cboModel.Text+'.bin']);
            modelpath := '';
          end
          else
          begin
            if cboLanguage.ItemIndex <> 0 then
              ss := ss + ' --language %lang';

            if rbnSyncText.Checked or rbnSmartSegment.Checked then
              // words with their times
              ss := StringReplace(ss, '--output_format srt', '--output_format json', []) + ' --word_timestamps True';

            if chkTranslate.Checked and not rbnSyncText.Checked then
              ss := ss + ' --task translate';

            // audio with several languages: the language is detected again in
            // each 30 s window instead of once at the start (#447)
            if FMultilingual and (Pos('multilingual', Tools.FasterWhisper_Additional) = 0) then
              ss := ss + ' --multilingual True';

            if not rbnSyncText.Checked and not rbnSmartSegment.Checked and (chkMaxLineLength.Checked or chkMaxLineCount.Checked) then
            begin
              ss := ss + ' --sentence';

              if chkMaxLineLength.Checked then
                ss := ss + ' --max_line_width ' + IntToStr(spnMaxLineLength.Value);

              if chkMaxLineCount.Checked then
                ss := ss + ' --max_line_count ' + IntToStr(spnMaxLineCount.Value);
            end;

            // the same for faster-whisper, see above
            if Pos('condition_on_previous_text', Tools.FasterWhisper_Additional) = 0 then
              ss := ss + ' --condition_on_previous_text False';

            // the sounds ([Music]...): faster-whisper suppresses them by
            // default (suppress_tokens -1), an empty list allows them
            if FKeepSounds and (Pos('suppress_tokens', Tools.FasterWhisper_Additional) = 0) then
              ss := ss + ' --suppress_tokens=';

            // who speaks in each entry (UW_FasterWhisper 1.2 --diarize): in the json, the srt
            // without labels (the speaker goes to the Actor of each entry)
            if FSpeakers and (Pos('diarize', Tools.FasterWhisper_Additional) = 0) then
            begin
              ss := ss + ' --diarize True --speaker_format=';
              if spnSpeakers.Value > 0 then
                ss := ss + ' --num_speakers ' + IntToStr(spnSpeakers.Value);
              // srt and json (the words modes write the json already)
              ss := StringReplace(ss, '--output_format srt', '--output_format all', []);
            end;

            if not Tools.FasterWhisper_Additional.IsEmpty then
              ss := ss + ' ' + Tools.FasterWhisper_Additional;

            model := cboModel.Text;
            modelpath := ExcludeTrailingPathDelimiter(WhisperModelsFolder);

            AEnvironment := pyEnvironment.Split(';');
          end;

          AParamArray := ss.Split(' ');

          if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
          begin
            ss := ConcatPaths([WhisperTranscriptionsFolder, ChangeFileExt(ExtractFileName(frmMain.MPV.Core.FileName), '_' + cn)]);
            srtfile := ss + '.srt';
          end
          else
          begin
            ss := ExcludeTrailingPathDelimiter(WhisperTranscriptionsFolder);
            srtfile := ConcatPaths([WhisperTranscriptionsFolder, ChangeFileExt(ExtractFileName(frmMain.MPV.Core.FileName), '_' + cn)]) + '.srt';
          end;

          lblStatus.Caption := lngTranscribing;
          Application.ProcessMessages;

          for i := 0 to High(AParamArray) do
            AParamArray[i] := StringsReplace(AParamArray[i], ['%input', '%output', '%model', '%binpath', '%lang'], [s, ss, model, modelpath, cn], []);

          if rbnAddSubtitlesWhileTranscribing.Checked and not rbnSyncText.Checked and not rbnSmartSegment.Checked then //and rbnAddSubtitlesWhileTranscribing.Enabled then
          begin
            FirstNew := Subtitles.Count;
            //if ExecuteAppEx(GetAudioToTextAppFile, AParamArray, AEnvironment, @ThreadProcessCB) then
            R := ExecuteThreadProcessEx(GetAudioToTextAppFile, AParamArray, AEnvironment, @ThreadProcessCB, @ThreadProcessCBTime);
            // it failed if it couldn't be run, or ended with an error without
            // transcribing anything (before, that looked like a silent success)
            if R.Started and (R.Cancelled or (R.ExitCode = 0) or (Subtitles.Count > FirstNew)) then
            begin
              // delete wave file
              DeleteFile(s);

              // the entries added while transcribing, without the repetitions
              CleanTranscribedEntries(FirstNew);

              with frmMain, AppOptions do
              begin
                i := cboInputFPS.Items.IndexOf( SingleToStr( MPV.Core.GetVideoFPS, FormatSettings) );
                if i >= 0 then
                begin
                  cboFPS.ItemIndex      := i;
                  cboInputFPS.ItemIndex := i;
                end;

                DoAutoCheckErrors;
                if (VST.RootNodeCount > 0) and not VST.Enabled then
                begin
                  EnableWorkArea;
                  EnableActionsByTag([TAG_ACTION_VIDEO], True);
                  if WAVE.IsTimeLineEnabled then
                    EnableActionsByTag([TAG_ACTION_AUDIO], True);
                end;
                TimerPlayback.Enabled := TimerSub;
                if isPlaying then MPV.Core.Resume;
              end;
            end
            else
            begin
              DeleteFile(s);
              frmMain.TimerPlayback.Enabled := TimerSub;
              if isPlaying then frmMain.MPV.Core.Resume;
              // the app that failed is the transcription one, not ffmpeg
              ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(GetAudioToTextAppFile)]));
            end;
          end
          else
          begin
            if ExecuteApp(GetAudioToTextAppFile, AParamArray, True, True, @ProcessCB) then
            begin
              // delete wave file
              DeleteFile(s);

              // cancelled: the files of the engine are missing or cut, it's
              // not an error (Smart segmentation and Sync said "Error
              // executing" when cancelled). Nothing is loaded
              if CancelProcess then
              begin
                if isPlaying then frmMain.MPV.Core.Resume;
                Exit;
              end;

              // the speakers, before the json is deleted (the words modes)
              if FSpeakers then
              begin
                jsonfile := ConcatPaths([WhisperTranscriptionsFolder, ChangeFileExt(ExtractFileName(s), '.json')]);
                LoadSpeakersFromJSON(jsonfile, Speakers);
                // the other files of "--output_format all"
                if not rbnSmartSegment.Checked then
                begin
                  DeleteFile(jsonfile);
                  DeleteFile(ChangeFileExt(jsonfile, '.txt'));
                  DeleteFile(ChangeFileExt(jsonfile, '.vtt'));
                  DeleteFile(ChangeFileExt(jsonfile, '.tsv'));
                end;
              end;

              if rbnSyncText.Checked then
              begin
                GetWordsFiles(s, srtfile, wfile, wfallback);
                prbProgress.Position := 100;
                // no file at all: the engine failed (model, parameters...),
                // it's not that there were no words
                if not FileExists(wfile) and ((wfallback = '') or not FileExists(wfallback)) then
                  ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(GetAudioToTextAppFile)]))
                else if SyncTexts(wfile, wfallback) then
                begin
                  DeleteFile(wfile);
                  if wfallback <> '' then DeleteFile(wfallback);
                end;
                // without words the files are kept, to see what the engine wrote
                if isPlaying then frmMain.MPV.Core.Resume;
                Exit;
              end;

              if rbnSmartSegment.Checked then
              begin
                // words (whisper.cpp json/srt or faster-whisper json) -> our subtitles
                GetWordsFiles(s, srtfile, wfile, wfallback);
                if not FileExists(wfile) and ((wfallback = '') or not FileExists(wfallback)) then
                begin
                  ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(GetAudioToTextAppFile)]));
                  Exit;
                end;
                if not SmartSegment(wfile, wfallback, srtfile, cn) then
                begin
                  ShowErrorMessageDialog(lngTextSyncNoWords + LineEnding + LineEnding + wfile);
                  Exit;
                end;
                if wfile <> srtfile then DeleteFile(wfile);
              end
              else if Tools.WhisperEngine <> TWhisperEngine.WhisperCPP then
              begin
                s := ConcatPaths([WhisperTranscriptionsFolder, ChangeFileExt(ExtractFileName(s), '.srt')]);
                if FileExists(srtfile) then DeleteFile(srtfile);
                RenameFile(s, srtfile);
              end;

              if FileExists(srtfile) then
              begin
                prbProgress.Position := 100;
                CleanTranscriptionFile(srtfile, not rbnSmartSegment.Checked);
                ShowMessageDialog(lngFileSavedSuccessfully, '', lngOpenContainingFolder, @OpenFolderClick);
                LoadSubtitle(srtfile, sfSubRip, NIL, -1, True);
                ApplySpeakers(Speakers);
              end;
            end
            else
              ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(Tools.WhisperCPP)]));
          end;
        end;
      end
      else
        ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(Tools.FFmpeg)]));
    finally
      // it was disabled while transcribing, without it the timeline and the
      // entries don't follow the playback anymore (only the "add while
      // transcribing" mode restored it)
      frmMain.TimerPlayback.Enabled := TimerSub;
      SetLength(AParamArray, 0);
      SetLength(AEnvironment, 0);
      SetMainMenuBusy(False);
      SetControlsEnabled(True);
      Close;
    end;
  end
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.RefreshModelsList;
begin
  if Tools.WhisperEngine = TWhisperEngine.CustomEngine then
    cboModel.Clear // the command has its own model
  else if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
    FillComboWithModels(cboModel)
  else
    FillComboWithFasterModels(cboModel);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.SetControlsEnabled(const AValue: Boolean);
begin
  prbProgress.Position   := 0;
  lblTimeElapsed.Caption := '';

  btnGenerate.Enabled    := AValue;
  lblWait.Visible        := not AValue;
  lblStatus.Visible      := not AValue;
  lblTimeElapsed.Visible := not AValue;

  btnEngine.Enabled   := AValue;
  btnModel.Enabled    := AValue;
  cboTrack.Enabled    := AValue;
  chkDemucs.Enabled   := AValue;
  if AValue then
    cboTrackChange(NIL)
  else
    cboChannel.Enabled := False;
  cboEngine.Enabled   := AValue;
  cboLanguage.Enabled := AValue;
  cboModel.Enabled    := AValue;

  chkTranslate.Enabled := AValue;
  rbnSyncText.Enabled  := AValue and (Subtitles.Count > 0);
  rbnSmartSegment.Enabled := AValue;
  rbnNewEntries.Enabled   := AValue;

  rbnAddSubtitlesWhileTranscribing.Enabled := AValue;
  rbnLoadSubtitlesAfterTranscript.Enabled  := AValue;

  if rbnAddSubtitlesWhileTranscribing.Checked and (cboEngine.ItemIndex = 0) then
    prbProgress.Visible := not AValue;

  if AValue then
  begin
    btnClose.Caption := lngbtnClose;
    btnClose.Tag := 0;
    CheckEngineOptions;
  end
  else
  begin
    btnClose.Caption := lngbtnCancel;
    btnClose.Tag := 1;
    chkMaxLineLength.Enabled := False;
    spnMaxLineLength.Enabled := False;
    chkMaxLineCount.Enabled  := False;
    spnMaxLineCount.Enabled  := False;
    chkSounds.Enabled        := False;
    chkMultilingual.Enabled  := False;
    chkSpeakers.Enabled      := False;
    spnSpeakers.Enabled      := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.OpenFolderClick(Sender: TObject);
begin
  OpenDocument(WhisperTranscriptionsFolder);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.CheckEngineOptions;
begin
  // synchronizing: the segmentation and texts are the ones of the entries
  rbnAddSubtitlesWhileTranscribing.Enabled := not rbnSyncText.Checked and not rbnSmartSegment.Checked;
  chkTranslate.Enabled := not rbnSyncText.Checked;
  // the sounds are entries of their own, there are no entries to make when
  // synchronizing and the smart segmentation uses only the words
  chkSounds.Enabled := not rbnSyncText.Checked and not rbnSmartSegment.Checked;
  // only faster-whisper detects the language of each part, and only when
  // the language is not given
  chkMultilingual.Enabled := (Tools.WhisperEngine <> WhisperCPP) and (cboLanguage.ItemIndex = 0);
  // the speakers: only faster-whisper (UW_FasterWhisper --diarize), when
  // the entries are made at the end (the lines read while transcribing
  // don't have them) and not when only the timings are synchronized
  chkSpeakers.Enabled := (Tools.WhisperEngine <> WhisperCPP) and not rbnSyncText.Checked and
    (rbnLoadSubtitlesAfterTranscript.Checked or rbnSmartSegment.Checked);
  spnSpeakers.Enabled := chkSpeakers.Enabled;
  // Generate makes new entries, Process works on the current ones (tester
  // list of 21/12)
  if FGenerateCaption <> '' then
    if rbnSyncText.Checked or rbnSmartSegment.Checked then
      btnGenerate.Caption := lngatProcess
    else
      btnGenerate.Caption := FGenerateCaption;
  if rbnSyncText.Checked or rbnSmartSegment.Checked then
  begin
    chkMaxLineLength.Enabled := False;
    spnMaxLineLength.Enabled := False;
    chkMaxLineCount.Enabled  := False;
    spnMaxLineCount.Enabled  := False;
  end
  else if Tools.WhisperEngine = WhisperCPP then
  begin
    chkMaxLineLength.Enabled := True;
    spnMaxLineLength.Enabled := True;
    chkMaxLineCount.Enabled  := False;
    spnMaxLineCount.Enabled  := False;
  end
  else
  begin
    chkMaxLineLength.Enabled := rbnLoadSubtitlesAfterTranscript.Checked;
    spnMaxLineLength.Enabled := chkMaxLineLength.Enabled;
    chkMaxLineCount.Enabled  := chkMaxLineLength.Enabled;
    spnMaxLineCount.Enabled  := chkMaxLineLength.Enabled;
  end;

  // the custom engine (#476) only gives the srt it writes: no words with their
  // times (sync, smart segmentation), no entries while transcribing and none
  // of the options of whisper. Changing the option calls this again
  if Tools.WhisperEngine = TWhisperEngine.CustomEngine then
  begin
    if rbnSyncText.Checked or rbnSmartSegment.Checked then
      rbnNewEntries.Checked := True;
    if rbnAddSubtitlesWhileTranscribing.Checked then
      rbnLoadSubtitlesAfterTranscript.Checked := True;
    rbnSyncText.Enabled      := False;
    rbnSmartSegment.Enabled  := False;
    rbnAddSubtitlesWhileTranscribing.Enabled := False;
    chkTranslate.Enabled     := False;
    chkMultilingual.Enabled  := False;
    chkSpeakers.Enabled      := False;
    spnSpeakers.Enabled      := False;
    chkMaxLineLength.Enabled := False;
    spnMaxLineLength.Enabled := False;
    chkMaxLineCount.Enabled  := False;
    spnMaxLineCount.Enabled  := False;
    cboModel.Enabled         := False;
    btnModel.Enabled         := False;
  end
  else if btnGenerate.Enabled then // not while transcribing
  begin
    rbnSyncText.Enabled     := Subtitles.Count > 0;
    rbnSmartSegment.Enabled := True;
    cboModel.Enabled        := True;
    btnModel.Enabled        := True;
  end;
end;

// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------

function TfrmAudioToText.SyncTexts(const AFileName, AFallbackFile: String): Boolean;
var
  TextWords, RecWords: TSyncWords;
  Times: TSyncTimes;
  Chars: array of Integer;
  i, Matched: Integer;
  t: String;
begin
  Result := LoadWords(AFileName, AFallbackFile, RecWords);

  if not Result then
  begin
    // the file, to see what the engine wrote (it's not deleted)
    if FileExists(AFileName) or (AFallbackFile = '') then
      ShowErrorMessageDialog(lngTextSyncNoWords + LineEnding + LineEnding + AFileName)
    else
      ShowErrorMessageDialog(lngTextSyncNoWords + LineEnding + LineEnding + AFallbackFile);
    Exit;
  end;

  SetLength(TextWords, 0);
  SetLength(Chars, Subtitles.Count);
  for i := 0 to Subtitles.Count-1 do
  begin
    t := RemoveTSTags(Subtitles[i].Text);
    AddTextWords(TextWords, t, i);
    Chars[i] := Length(t);
  end;

  AlignSyncWords(TextWords, RecWords);
  with AppOptions.Conventions do
    Times := BuildSyncTimes(TextWords, RecWords, Subtitles.Count, Chars,
      MinDuration, GetCorrectTime(MinPause, PauseInFrames), Matched);

  for i := 0 to High(Times) do
    SetSubtitleTimes(i, Times[i].InitialTime, Times[i].FinalTime, False, False);

  UndoInstance.IncrementUndoGroup;
  SubtitleChanged(True, False);
  DoAutoCheckErrors;
  UpdateValues(True);

  ShowMessageDialog(Format(lngTextSyncResult, [Subtitles.Count, Matched, Length(TextWords)]));
end;

// -----------------------------------------------------------------------------

function TfrmAudioToText.UseWhisperDTW: Boolean;
begin
  // only whisper-cli knows -ojf/-dtw/-nfa (the old main exits with them), and
  // the model must have a dtw preset
  Result := (Tools.WhisperEngine = TWhisperEngine.WhisperCPP) and
    LowerCase(ExtractFileName(Tools.WhisperCPP)).StartsWith('whisper-cli') and
    (WhisperDTWPreset(cboModel.Text) <> '');
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.GetWordsFiles(const AWaveFile, ASrtFile: String; out AWordsFile, AFallbackFile: String);
begin
  // the file with the words of each engine and, with whisper.cpp + dtw, the
  // srt (-ml 1 -sow) written with the json, used if the json can't be read
  AFallbackFile := '';
  if Tools.WhisperEngine <> TWhisperEngine.WhisperCPP then
    AWordsFile := ConcatPaths([WhisperTranscriptionsFolder, ChangeFileExt(ExtractFileName(AWaveFile), '.json')])
  else if UseWhisperDTW then
  begin
    AWordsFile    := ChangeFileExt(ASrtFile, '.json');
    AFallbackFile := ASrtFile;
  end
  else
    AWordsFile := ASrtFile;
end;

// -----------------------------------------------------------------------------

function TfrmAudioToText.LoadWords(const AFileName, AFallbackFile: String; out AWords: TSyncWords): Boolean;

  procedure LoadFile(const AFile: String);
  var
    Subs: TUWSubtitles;
    FPSInfo: TFPSInfo;
    i: Integer;
  begin
    if (AFile = '') or not FileExists(AFile) then Exit;
    if LowerCase(ExtractFileExt(AFile)) = '.json' then
      LoadRecognizedWordsFromJSON(AFile, AWords)
    else
    begin
      // whisper.cpp srt, one word per entry (-ml 1 -sow)
      Subs := TUWSubtitles.Create;
      try
        FPSInfo.FPS  := 25;
        FPSInfo.Mode := tcNDF;
        if Subs.LoadFromFile(AFile, NIL, FPSInfo, sfSubRip) then
          for i := 0 to Subs.Count-1 do
            AddRecognizedWords(AWords, Subs[i].Text, Subs[i].InitialTime, Subs[i].FinalTime);
      finally
        Subs.Free;
      end;
    end;
  end;

begin
  SetLength(AWords, 0);
  LoadFile(AFileName);
  if Length(AWords) = 0 then
  begin
    SetLength(AWords, 0);
    LoadFile(AFallbackFile);
  end;
  Result := Length(AWords) > 0;
end;

// -----------------------------------------------------------------------------

function TfrmAudioToText.SmartSegment(const AWordsFile, AFallbackFile, ASrtFile, ALanguage: String): Boolean;
var
  Words: TSyncWords;
  Segments: TSegments;
  Options: TSegmentOptions;
  Subs: TUWSubtitles;
  FPSInfo: TFPSInfo;
  i: Integer;
begin
  // subtitles made by us from the words, following the conventions (whisper
  // segments can be very long, e.g. ~20 s after a silence)
  Result := LoadWords(AWordsFile, AFallbackFile, Words);
  if not Result then Exit;

  with AppOptions.Conventions do
  begin
    Options.CPL         := CPL;
    Options.MaxLines    := MaxLines;
    Options.MaxDuration := MaxDuration;
    Options.MinDuration := MinDuration;
    Options.MinPause    := GetCorrectTime(MinPause, PauseInFrames);
    Options.PauseSplit  := 500;
    Options.MaxCPS      := MaxCPS;
    if chkTranslate.Checked then
      Options.Language := 'en'
    else
      Options.Language := ALanguage;
  end;

  Segments := SegmentWords(Words, Options);

  Subs := TUWSubtitles.Create;
  try
    for i := 0 to High(Segments) do
      Subs.Add(Segments[i].InitialTime, Segments[i].FinalTime, Segments[i].Text, '');

    FPSInfo.FPS  := 25;
    FPSInfo.Mode := tcNDF;
    Result := Subs.SaveToFile(ASrtFile, FPSInfo, TEncoding.UTF8, sfSubRip, smText);
  finally
    Subs.Free;
  end;
end;

// -----------------------------------------------------------------------------

function TfrmAudioToText.GetCleanOptions: TSegmentOptions;
begin
  with AppOptions.Conventions do
  begin
    Result.CPL         := CPL;
    Result.MaxLines    := MaxLines;
    Result.MaxDuration := MaxDuration;
    Result.MinDuration := MinDuration;
    Result.MinPause    := GetCorrectTime(MinPause, PauseInFrames);
    Result.PauseSplit  := 0;
    Result.MaxCPS      := MaxCPS;
    Result.Language    := '';
  end;
  // the line length chosen here, when it's checked
  // (FUseMaxLineLength: the controls are disabled while transcribing)
  if FUseMaxLineLength then
    Result.CPL := spnMaxLineLength.Value;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.CleanTranscriptionFile(const ASrtFile: String; const AJoinFragments: Boolean);
var
  Subs: TUWSubtitles;
  Segments: TSegments;
  FPSInfo: TFPSInfo;
  i: Integer;
begin
  // the repetitions of whisper, the hallucinations of the silences and
  // (AJoinFragments) the fragments of one or two words
  FPSInfo.FPS  := 25;
  FPSInfo.Mode := tcNDF;
  Subs := TUWSubtitles.Create;
  try
    if not Subs.LoadFromFile(ASrtFile, TEncoding.UTF8, FPSInfo, sfSubRip) or (Subs.Count = 0) then Exit;

    SetLength(Segments, Subs.Count);
    for i := 0 to Subs.Count-1 do
    begin
      Segments[i].InitialTime := Subs[i].InitialTime;
      Segments[i].FinalTime   := Subs[i].FinalTime;
      Segments[i].Text        := Subs[i].Text;
    end;

    if CleanTranscription(Segments, GetCleanOptions, AJoinFragments, FKeepSounds) = 0 then Exit;

    Subs.Clear;
    for i := 0 to High(Segments) do
      Subs.Add(Segments[i].InitialTime, Segments[i].FinalTime, Segments[i].Text, '');

    Subs.SaveToFile(ASrtFile, FPSInfo, TEncoding.UTF8, sfSubRip, smText);
  finally
    Subs.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.ApplySpeakers(const ASpeakers: TSpeakerTimes);
var
  i, n: Integer;
begin
  // the speaker of each entry (by its time, the cleanup and the smart
  // segmentation make other entries) -> Actor
  if Length(ASpeakers) = 0 then Exit;
  for i := 0 to Subtitles.Count-1 do
  begin
    n := SpeakerAt(ASpeakers, Subtitles[i].InitialTime, Subtitles[i].FinalTime);
    if n > 0 then
    begin
      Subtitles.ItemPointer[i]^.Actor := Format(lngSpeakerN, [n]);
      // in the list of actors, to choose them or rename them
      if frmMain.cboActor.Items.IndexOf(Subtitles[i].Actor) < 0 then
        frmMain.cboActor.Items.Add(Subtitles[i].Actor);
    end;
  end;
  UpdateValues(True);
end;

// -----------------------------------------------------------------------------

procedure TfrmAudioToText.CleanTranscribedEntries(const AFrom: Integer);
var
  Segments: TSegments;
  i: Integer;
begin
  // the same for the entries added while transcribing (from AFrom)
  if (AFrom < 0) or (AFrom >= Subtitles.Count) then Exit;

  SetLength(Segments, Subtitles.Count - AFrom);
  for i := AFrom to Subtitles.Count-1 do
  begin
    Segments[i-AFrom].InitialTime := Subtitles[i].InitialTime;
    Segments[i-AFrom].FinalTime   := Subtitles[i].FinalTime;
    Segments[i-AFrom].Text        := Subtitles[i].Text;
  end;

  if CleanTranscription(Segments, GetCleanOptions, True, FKeepSounds) = 0 then Exit;

  frmMain.VST.BeginUpdate;
  try
    for i := Subtitles.Count-1 downto AFrom do
      DeleteSubtitle(i, False, False);
    for i := 0 to High(Segments) do
      InsertSubtitle(Subtitles.Count, Segments[i].InitialTime, Segments[i].FinalTime, Segments[i].Text, '', False, False);
  finally
    frmMain.VST.EndUpdate;
  end;
  UndoInstance.IncrementUndoGroup;
  UpdateValues(True);
end;

// -----------------------------------------------------------------------------

// the command line of the custom engine (#476), e.g.
// "C:\FunASR\python.exe" "C:\FunASR\generate_subtitle.py" %input -o %output
procedure TfrmAudioToText.EditCustomEngine;
begin
  Tools.CustomEngine := Trim(StringsReplace(InputDialog(lngCustomEngine,
    Format(lngCustomEngineCommand, ['%input', '%output', '%lang']), Tools.CustomEngine),
    [#13#10, #10, #13], [' ', ' ', ' '], [rfReplaceAll]));
end;

// -----------------------------------------------------------------------------

// The custom engine (#476): any command that reads the wave (%input) and
// writes an srt (%output), such as a FunASR or SenseVoice script. The srt is
// cleaned and loaded as the one of the other engines. AWave is deleted
procedure TfrmAudioToText.TranscribeWithCustomEngine(const AWave: String; const AIsPlaying: Boolean);
const
  pyEnvironment = 'PYTHONUTF8=1;PYTHONIOENCODING=utf-8;PYTHONLEGACYWINDOWSSTDIO=utf-8';

var
  AParts, AParams: TStringArray;
  AApp, AOutput, ASrtFile, ALang, s: String;
  R: TUWThreadProcessResult;
  i: Integer;
  sl: TStringList;
begin
  ALang := CultureInfo[Max(cboLanguage.ItemIndex, 0)].CultureName; // 'auto' to detect
  // a new file for each job, next to the wave (a temporary name): an srt of
  // before is never loaded as if it were the result
  AOutput := ChangeFileExt(AWave, '.srt');
  if FileExists(AOutput) then DeleteFile(AOutput);
  ASrtFile := ConcatPaths([WhisperTranscriptionsFolder, ChangeFileExt(ExtractFileName(frmMain.MPV.Core.FileName), '_' + ALang)]) + '.srt';

  AApp   := GetAudioToTextAppFile;
  AParts := SplitCommandLine(Tools.CustomEngine);
  AParams := NIL;
  SetLength(AParams, Max(Length(AParts)-1, 0));
  for i := 1 to High(AParts) do
    AParams[i-1] := StringsReplace(AParts[i], ['%input', '%output', '%lang'], [AWave, AOutput, ALang], [rfReplaceAll]);

  lblStatus.Caption := lngTranscribing;
  Application.ProcessMessages;

  CustomEngineOutput := '';
  R := ExecuteThreadProcessEx(AApp, AParams, pyEnvironment.Split(';'), @CustomEngineCB, @ThreadProcessCBTime);
  DeleteFile(AWave);

  if R.Cancelled or CancelProcess then
  begin
    if FileExists(AOutput) then DeleteFile(AOutput);
    if AIsPlaying then frmMain.MPV.Core.Resume;
    Exit;
  end;

  if not R.Started or (R.ExitCode <> 0) then
  begin
    if FileExists(AOutput) then DeleteFile(AOutput);
    if AIsPlaying then frmMain.MPV.Core.Resume;
    // what the command said, to see why it failed (its last lines)
    sl := TStringList.Create;
    try
      sl.Text := Trim(CustomEngineOutput);
      while sl.Count > 10 do sl.Delete(0);
      s := Trim(sl.Text);
    finally
      sl.Free;
    end;
    if s = '' then s := R.Error;
    if s <> '' then s := LineEnding + LineEnding + s;
    ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(AApp)]) + s, '', True, False);
    Exit;
  end;

  // it ended well without an srt (or an empty one): a clip without speech
  if not FileExists(AOutput) or (FileSize(AOutput) = 0) then
  begin
    if FileExists(AOutput) then DeleteFile(AOutput);
    if AIsPlaying then frmMain.MPV.Core.Resume;
    ShowMessageDialog(lngCustomEngineNoOutput);
    Exit;
  end;

  // in the folder of the transcriptions, as the other engines (the wave is
  // in the temporary folder, maybe in another disk: copied, not renamed)
  ForceDirectories(WhisperTranscriptionsFolder);
  if FileExists(ASrtFile) then DeleteFile(ASrtFile);
  if not RenameFile(AOutput, ASrtFile) then
  begin
    if CopyFile(AOutput, ASrtFile) then
      DeleteFile(AOutput)
    else
      ASrtFile := AOutput; // loaded from there
  end;

  prbProgress.Position := 100;
  // the entries as the command made them (FunASR gives whole sentences): only
  // cleaned, not joined
  CleanTranscriptionFile(ASrtFile, False);
  ShowMessageDialog(lngFileSavedSuccessfully, '', lngOpenContainingFolder, @OpenFolderClick);
  LoadSubtitle(ASrtFile, sfSubRip, NIL, -1, True);
end;

// -----------------------------------------------------------------------------

end.
