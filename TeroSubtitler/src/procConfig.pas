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
 *  Copyright (C) 2023-2027 URUWorks, uruworks@gmail.com.
 *}

unit procConfig;

{$mode ObjFPC}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}

interface

uses
  Classes, Controls, SysUtils, Menus, Forms, procTypes, UWSubtitleAPI,
  UWHotKey, formCustomQuestionDlg, procLocalize, XMLConf
  {$IFNDEF WINDOWS}, UWCheckBox, UWRadioButton{$ENDIF}
  {$IFDEF DARWIN}, CocoaAll, CocoaUtils{$ENDIF};

{ Settings }

procedure DefaultValues;
procedure LoadSettings(const OnlyVSTColumnsSize: Boolean = False);
procedure SaveSettings;
// Help > Reset settings: the settings file is kept as .bak and nothing is
// saved until Tero is closed (the next start is a first start)
procedure ResetSettings;

function LoadFormSettings(const AForm: TForm): String;
procedure SaveFormSettings(const AForm: TForm; const AExtra: String = '');

type

  { TXMLConfigSafeFlush }

  TXMLConfigSafeFlush = class helper for TXMLConfig
    // Flush, but without raising if the file can't be written
    procedure SafeFlush;
  end;

procedure LoadActors;
procedure SaveActors;

procedure UpdateValuesFromDefaultConvention;

{ Language }

procedure UpdateCommonActionString;
function GetRandomTipString: String;

{ Special folders }

function GetCustomFolderPath(const SubFolder: String): String;
function UserConfigDir: String;
function IsPackagedApp: Boolean;
function UserFilesOutsideApp: Boolean;
function GetCustomUserPath(const AFolder: String): String;
function GetCustomFilePath(const FileName: String): String;
function GetUserFilePath(const FileName: String): String;
function SettingsFileName: String;
function CurrentWorkFileName: String;
function LanguageFolder: String;
function LanguageFileName(Default: Boolean = False): String;
function LanguageIDFromFileName(const AFileName: String): String;
function ShortCutFolder: String;
function ShortCutUserFolder: String;
function ShortCutPresetFile(const APreset: String): String;
function ShortCutFileName: String;
function OCRFolder: String;
function IconsFolder: String;
function ExtensionsFolder: String;
function WaveformsFolder: String;
function ShotChangesFolder: String;
function ShotChangesFileName(const AMediaFileName, AExt: String): String;
function OnlineMediaFileName(const AURL, AExt: String): String;
function ScreenshotsFolder: String;
function MRUFileName: String;
function ConventionsFileName: String;
function StylesFileName: String;
function ActorsFileName: String;
function NamesFileName: String;
function HunspellFileName: String;
function libMPVFileName(const AFullRoot: Boolean = True): String;
function YTDLPFileName(const AFullRoot: Boolean = True): String;
function ffmpegFileName: String;
function SceneDetectFileName: String;
function FindSceneDetect: String;
function InstallSceneDetect: Boolean;
function UpdateSceneDetect(out AOutput: String): Boolean;
function LogMPVFileName: String;
function MPVTempSubFileName: String;
function WebPreviewTempFileName: String;
function DictionariesFolder: String;
function UserDictionariesFolder: String;
function DictionaryFolders: TStringArray;
function DictionaryFileName(const AName, AExt: String): String;
function LoadHunspellDictionary(const AName: String): Boolean;
function AddDictionaryWithDialog(out AName: String): Boolean;
function BackupFolder: String;
function ProjectsFolder: String;
function CustomFormatFolder: String;
function TranslationMemoryFolder: String;
function TerminologyFolder: String;
function WhisperFolder: String;
function WhisperCPPFolder: String;
function FasterWhisperFolder: String;
procedure MigrateWhisperFolders;
function ResolveWhisperCPP(const AFileName: String): String;
function WhisperFileName: String;
function WhisperModelsFolder: String;
function WhisperTranscriptionsFolder: String;
function TessDataFolder: String;
function FindTesseract: String;
function DownloadTesseract: Boolean;
function libmpvFolder: String;
function YTDLPFolder: String;
function ffmpegFolder: String;

procedure MakeFileExecutable(const AFileName: String);
function UpdateYTDLP(const AFileName: String; out AOutput: String): Boolean;
function DenoFileName: String;
function DownloadDeno: Boolean;
function YTDLPJSRuntime: String;
function YTDLPCookiesBrowser: String;
function SystemBrowserCookiesWarning: String;
function YTDLPCookiesErrorHint(const AError: String): String;
function YTDLPExtraArgs: TStringArray;
function YTDLPRawOptions: String;
function DownloadFFmpeg: Boolean;
function DownloadWhisperCPP: Boolean;
function DownloadFasterWhisper: Boolean;

function GetDictionaryNameFromCaption(const AText: String): String;
function GetExtractAppFile(const FFmpeg: Boolean = True): String;
function GetAudioToTextAppFile(const AOriginalName: Boolean = False): String;
function GetAudioToTextParams: String;
function SplitCommandLine(const ACommand: String): TStringArray;
{$IFDEF UNIX}
function GetInstallFolder(const AFileName: String): String;
{$ENDIF}

{ Check for updates}

procedure CheckForUpdates;

// -----------------------------------------------------------------------------

implementation

uses
  Graphics, BGRABitmapTypes, FileUtil, RegExpr, formMain, UWSystem.Encoding, UWSystem.SysUtils, Dialogs,
  procDialogs, UWSubtitleAPI.Formats, MPVPlayer, MPVPlayer.Core, procWorkspace, procColorTheme,
  LCLProc, UWSystem.Globalization, UWSystem.TimeUtils, libMPV.Client, procMPV,
  UWSpellcheck.Hunspell, procConventions, UWSystem.InetUtils, lazfileutils,
  fileinfo, winpeimagereader, elfreader, machoreader,LCLIntf, UWSystem.StrUtils, Math,
  UWSystem.Process, formDownload, Zipper, procSystemBrowser{$IFDEF UNIX}, BaseUnix{$ENDIF}
  {$IFDEF WINDOWS}, Registry, dynlibs{$ENDIF};

// -----------------------------------------------------------------------------

// TSubtitleErrorTypeSet has more than 32 items, it's saved in two integers,
// the first one as before (settings of older versions)
function ErrorSetToInteger(const ASet: TSubtitleErrorTypeSet; const APart: Integer): Integer;
var
  e: TSubtitleErrorType;
begin
  Result := 0;
  for e := Low(TSubtitleErrorType) to High(TSubtitleErrorType) do
    if (e in ASet) and (Ord(e) div 32 = APart) then
      Result := Result or Integer(1 shl (Ord(e) mod 32));
end;

// -----------------------------------------------------------------------------

function IntegersToErrorSet(const AValue1, AValue2: Integer): TSubtitleErrorTypeSet;
var
  e: TSubtitleErrorType;
  v: Integer;
begin
  Result := [];
  for e := Low(TSubtitleErrorType) to High(TSubtitleErrorType) do
  begin
    if Ord(e) < 32 then v := AValue1 else v := AValue2;
    if (v and Integer(1 shl (Ord(e) mod 32))) <> 0 then
      Include(Result, e);
  end;
end;

// -----------------------------------------------------------------------------

{ Settings }

// -----------------------------------------------------------------------------

procedure DefaultValues;
var
  i: Integer;
begin
  LastTickCount := 0;

  DefTimeFormat     := Format('hh:mm:ss%szzz', [DefaultFormatSettings.DecimalSeparator]);
  DefDurationFormat := Format('mm:ss%szzz', [DefaultFormatSettings.DecimalSeparator]);

  FillByte(Tools, SizeOf(TTools), 0);
  with Tools do
  begin
    {$IFDEF WINDOWS}
    if DirectoryExists(GetCustomUserPath('ffmpeg')) then
      FFmpeg := ConcatPaths([GetCustomUserPath('ffmpeg'), FFMPEG_EXE]);

    PySceneDetect := FindSceneDetect;

    if DirectoryExists(GetCustomUserPath('Whisper')) then
    begin
      // each engine in its own folder (an old install is moved by MigrateWhisperFolders)
      WhisperCPP    := ResolveWhisperCPP(ConcatPaths([WhisperCPPFolder, WHISPER_EXE]));
      FasterWhisper := ConcatPaths([FasterWhisperFolder, FASTERWHISPER_EXE]);
    end;

    if FileExists(GetCustomFilePath(YTDLP_EXE)) then
      YTDLP := GetCustomFilePath(YTDLP_EXE)
    else
      YTDLP := ConcatPaths([YTDLPFolder, YTDLP_EXE]);
    {$ELSE}
    if DirectoryExists(GetCustomUserPath('ffmpeg')) then
      FFmpeg := ConcatPaths([GetCustomUserPath('ffmpeg'), FFMPEG_EXE])
    else
      FFmpeg := GetInstallFolder(FFMPEG_EXE);

    PySceneDetect := FindSceneDetect;

    if DirectoryExists(GetCustomUserPath('Whisper')) then
    begin
      // each engine in its own folder (an old install is moved by MigrateWhisperFolders)
      WhisperCPP    := ResolveWhisperCPP(ConcatPaths([WhisperCPPFolder, WHISPER_EXE]));
      FasterWhisper := ConcatPaths([FasterWhisperFolder, FASTERWHISPER_EXE]);
    end
    else
    begin
      WhisperCPP    := ResolveWhisperCPP(GetInstallFolder(WHISPER_EXE));
      FasterWhisper := GetInstallFolder(FASTERWHISPER_EXE);
    end;

    if DirectoryExists(GetCustomUserPath('ytdlp')) then
      YTDLP := ConcatPaths([GetCustomUserPath('ytdlp'), YTDLP_EXE])
    else
      YTDLP := GetInstallFolder(YTDLP_EXE);
    {$ENDIF}

    Tesseract := FindTesseract;

    FFmpeg_ParamsForAudioExtract := FFMPEG_Params;
    FFmpeg_ParamsForShotChanges  := FFMPEG_SCParams;
    FFmpeg_ParamsForWhisper      := WHISPER_ffParams;
    AudioChannel                 := 0;     // all mixed
    WaveformVoiceFilter          := False; // ~6 times faster without it
    Demucs                       := '';
    DemucsVoice                  := False;
    TranslateEngine              := 0;
    AITranslateURL               := '';
    AITranslateModel             := '';
    AITranslateKey               := '';
    DeepLKey                     := '';
    PySceneDetect_Params         := SCENEDETECT_SCParams;
    WhisperCPP_Params            := WHISPER_Params;
  end;
  Tools.FasterWhisper_Params     := FASTERWHISPER_Params;

  with VSTOptions do
  begin
    BackgroundBlock  := NIL;
    DrawMode         := dmList;
    RepaintBckgBlock := False;
    DrawErrors       := True;
    DrawTags         := True;
  end;

  FillByte(MPVOptions, SizeOf(TMPVOptions), 0);
  with MPVOptions do
  begin
    SubtitleHandleByMPV    := False;
    TextColor              := '#FFFFFF';
    TextBorderColor        := '#000000';
    TextShadowColor        := '#000000';
    UseTextShadowColor     := True;
    TextBackgroundColor    := '#000000';
    UseTextBackgroundColor := False;
    TextPosition           := 'bottom';
    TextSize               := 40;
    TextFont               := '';
    TextShadowOffset       := 2;
    AutoStartPlaying       := False;
    PreviewFrameOnDrag     := True;
    AutoExtractWaveform    := False;
    ShotChangePreview      := True;
    SafeArea               := saNone;
    SeekTime               := 5000;
    FrameStep              := 1;
    Volume.Percent         := 75;
    Volume.Mute            := False;
    SetLength(AdditionalOptions, 0);
    MPVSetVideoAspectRatio(arDefault);
  end;

  FillByte(WAVEOptions, SizeOf(TWAVEOptions), 0);
  with WAVEOptions do
  begin
    LoopCount := 3;
  end;

  FillByte(Workspace, SizeOf(TWorkspace), 0);
  with Workspace do
  begin
    SMPTE         := False;
    WorkMode      := wmFrames; // SMPTE [HH:MM:SS:FF] by default
    FPS.DefFPS    := DefFPSList[0]; // 23.976;
    FPS.InputFPS  := FPS.DefFPS;
    FPS.OutputFPS := FPS.DefFPS;
    DefEncoding   := MaxEncodings-1; // utf-8
    DefFormat     := sfSubRip;
    VideoOffset   := 0;
    Transcription.Memo := NIL;
    Layout        := 0;
  end;

  FillByte(SubtitleInfo, SizeOf(TSubtitleInfo), 0);

  with AppOptions do
  begin
    FillByte(Conventions, SizeOf(TProfileItem), 0);
    with Conventions do
    begin
      Name               := 'Netflix (English) [adults]';
      RepeatableChars    := '-¡!¿?";\/_[]=';
      ProhibitedChars    := '@,http,www,#,*,–,—';
      CPSLineLenStrategy := '';
      NewSubtitleMS      := 833;
      MinDurationPerWord := 0;
      MinDuration        := 833;
      MaxDuration        := 7000;
      MaxLines           := 2;
      MinPause           := 2;
      PauseInFrames      := True;
      MaxCPS             := 20;
      RepeatedTolerance  := 100;
      WPM                := 0;
      CPL                := 42;
      CPLOneLine         := 0;
      ShotcutSnapArea    := 7;
      ShotcutThreshold   := 12;
      ShotcutInCues      := 0;
      ShotcutOutCues     := 2;
      Chaining           := 12;
      DotsOnSplit        := True;

      frmMain.mmoText.CPSBar.Max := MaxCPS;
    end;

    CommonErrors := [etBadValues, etTimeTooLong, etTimeTooShort, etPauseTooShort,
      etMaxCPS, etOverlapping, etFixTags, etEmpty, etUnbreak, etUnnecessarySpaces,
      etUnnecessaryDots, etRepeatedChars, etProhibitedChars, etHearingImpaired,
      etBreakLongLines, etRepeatedSubtitle, etEllipsesSingleSmartCharacter,
      etMaxLines, etOCR];

    DefChangePlayRate      := 50;
    DialogSegmentThreshold := 6000;
    ShiftTimeMS            := 500;
    AutoBackupSeconds      := 300;

    AutoLengthChar         := 60;
    AutoLengthWord         := 50;
    AutoLengthLine         := 50;
    ExpandMs               := 1500;
    ExpandChar             := 40;
    ExpandLen              := 1000;

    ShowWelcomeAtStartup   := True;
    UseOwnFileDialog       := False;
    AutoCheckErrors        := True;
    AskForDeleteLines      := True;
    AskForInputFPS         := True;
    WarnFPSMismatch        := True;
    OfferVideoSubtitles    := True;
    AskForInputEncoding    := True;
    CheckErrorsBeforeSave  := True;
    HIRoundBrackets        := True;
    QuoteStyle             := 1;
    SmartQuotesTyping      := False;
    AllowMultipleInstances := False;
    ProjectThumbnails      := True;
    ToolBarIconSize        := 0;
    TextToFind             := '';
    WebSearchURL           := URL_WordReference;
    GUILanguage            := GetOSLanguage;
    HunspellLanguage       := 'en_US';
    ShortCutPreset         := 'Tero.key';

    SetLength(UnicodeChars, Length(TUnicodeChars));
    for i := 0 to High(TUnicodeChars) do
      UnicodeChars[i] := TUnicodeChars[i];
  end;

  with frmMain do
  begin
    VST.Font.Size                  := GetDefaultFontSize(VST.Font);
    mmoText.Font.Size              := GetDefaultFontSize(mmoText.Font);
    mmoTranslation.Font.Size       := mmoText.Font.Size;
    actShowColumnNumber.Checked    := True;
    actShowColumnTimes.Checked     := True;
    actShowColumnDuration.Checked  := True;
    actViewShotChange.Checked      := False;
    actViewShotChangeExecute(NIL);
    actCenterWaveform.Checked      := True;
    actCenterWaveformExecute(NIL);
    actShowSpectrogram.Checked     := False;
    actShowSpectrogramExecute(NIL);
    actShowToolBarFile.Checked        := True;
    actShowToolBarGeneral.Checked     := True;
    actShowToolBarEntry.Checked       := True;
    actShowToolBarView.Checked        := False;
    actShowToolBarFPS.Checked         := True;
    actShowToolBarFormat.Checked      := False;
    actShowToolBarEncoding.Checked    := False;
    actShowToolbarQuickAction.Checked := True;
    actShowWaveformToolbarControls.Checked    := True;
    actShowWaveformToolbarEntry.Checked       := True;
    actShowWaveformToolbarZoom.Checked        := True;
    actShowWaveformToolbarShotchanges.Checked := False;
    actShowWaveformToolbarOther.Checked       := False;
    actShowEditorToolbarBasic.Checked     := True;
    actShowEditorToolbarFormat.Checked    := True;
    actShowEditorToolbarAlignment.Checked := True;
    actShowEditorToolbarEntry.Checked     := False;
    actShowEditorToolbarLines.Checked     := False;
    actShowEditorToolbarWords.Checked     := False;
    actShowVideoToolbarControls.Checked := True;
    actShowVideoToolbarEntry.Checked    := True;
    actShowVideoToolbarOther.Checked    := False;
    actShowVideoToolbarVolume.Checked   := True;

    // Toolbar: don't allow buttons to encroach others when repositioning #27,
    // the min width of the bands is set in FitCoolBars (with the form shown)
  end;

  Subtitles.WriteBOM := True;

  {$IFDEF WINDOWS}
  frmMain.MPV.RendererMode := rmEmbedding;
  {$ELSE}
  frmMain.MPV.RendererMode := rmOpenGL;
  {$ENDIF}
  ColorThemeInstance.ColorMode := cmAuto;
end;

// -----------------------------------------------------------------------------

const
  // increase it when a setting changes in a way an old value is wrong, and
  // convert the old one in MigrateSettings
  CurrentSettingsVersion = 1;

var
  SettingsResetPending: Boolean = False;

// -----------------------------------------------------------------------------

procedure MigrateSettings(const ACfg: TXMLConfig; const AVersion: Integer);
begin
  if AVersion >= CurrentSettingsVersion then Exit;
  // 0 = before SettingsVersion: nothing to convert yet. A new version adds
  // here what it changes, e.g.
  //   if AVersion < 2 then <move the old key to the new one>
end;

// -----------------------------------------------------------------------------

procedure ResetSettings;
var
  s: String;
begin
  s := SettingsFileName;
  if FileExists(s) then
  begin
    if FileExists(s + '.bak') then DeleteFile(s + '.bak');
    RenameFile(s, s + '.bak');
  end;
  // SettingsFileName gives a temporary file from now on, the settings and
  // forms saved when closing don't make the file again
  SettingsResetPending := True;
  DeleteFile(SettingsFileName);
end;

// -----------------------------------------------------------------------------

procedure LoadSettings(const OnlyVSTColumnsSize: Boolean = False);
var
  i, j, c: Integer;
  s: String;
  sl: TStringList;
  bands: array of Byte;
  cfg: TXMLConfig;
begin
  // Possibly first start
  if not FileExists(SettingsFileName) then
  begin
    if OnlyVSTColumnsSize then Exit;

    CoolBarsFirstStart := True;
    SetVideoPreview(False);
    SetWaveformPreview(False);
    AppOptions.GUILanguage := GetOSLanguage;
    if LanguageFileName(True) = '' then
      AppOptions.GUILanguage := '';

    UpdateValuesFromDefaultConvention;

    with frmMain do
    begin
      // the minimum pause of the convention in the timeline too (it stayed
      // with its default, 30 ms, until the settings were saved)
      WAVE.MinimumBlank := GetDefPause;

      CoolbarMain.BeginUpdate;
      CoolBarMain.AutosizeBands;
      UpdateCoolBar(CoolbarMain, ToolBarMainFile, actShowToolBarFile.Checked);
      UpdateCoolBar(CoolbarMain, ToolBarMainGeneral, actShowToolBarGeneral.Checked);
      UpdateCoolBar(CoolbarMain, ToolBarMainEntry, actShowToolBarEntry.Checked);
      UpdateCoolBar(CoolbarMain, ToolBarMainView, actShowToolBarView.Checked);
      UpdateCoolBar(CoolbarMain, ToolBarFPS, actShowToolBarFPS.Checked);
      UpdateCoolBar(CoolbarMain, ToolBarFormat, actShowToolBarFormat.Checked);
      UpdateCoolBar(CoolbarMain, ToolBarEncoding, actShowToolBarEncoding.Checked);
      UpdateCoolBar(CoolbarMain, edtQuickAction, actShowToolbarQuickAction.Checked);
      CoolbarMain.EndUpdate;

      CoolbarWaveform.BeginUpdate;
      CoolbarWaveform.AutosizeBands;
      UpdateCoolBar(CoolbarWaveform, ToolBarWaveformControls, actShowWaveformToolbarControls.Checked);
      UpdateCoolBar(CoolbarWaveform, ToolBarWaveformEntry, actShowWaveformToolbarEntry.Checked);
      UpdateCoolBar(CoolbarWaveform, ToolBarWaveformZoom, actShowWaveformToolbarZoom.Checked);
      UpdateCoolBar(CoolbarWaveform, ToolBarWaveformShotchanges, actShowWaveformToolbarShotchanges.Checked);
      UpdateCoolBar(CoolbarWaveform, ToolBarWaveformOther, actShowWaveformToolbarOther.Checked);
      CoolbarWaveform.EndUpdate;

      CoolbarEditor.BeginUpdate;
      CoolbarEditor.AutosizeBands;
      UpdateCoolBar(CoolbarEditor, ToolBarEditorBasic, actShowEditorToolbarBasic.Checked);
      UpdateCoolBar(CoolbarEditor, ToolBarEditorFormat, actShowEditorToolbarFormat.Checked);
      UpdateCoolBar(CoolbarEditor, ToolBarEditorAlignment, actShowEditorToolbarAlignment.Checked);
      UpdateCoolBar(CoolbarEditor, ToolBarEditorEntry, actShowEditorToolbarEntry.Checked);
      UpdateCoolBar(CoolbarEditor, ToolBarEditorLines, actShowEditorToolbarLines.Checked);
      UpdateCoolBar(CoolbarEditor, ToolBarEditorWords, actShowEditorToolbarWords.Checked);
      CoolbarEditor.EndUpdate;

      CoolbarVideo.BeginUpdate;
      CoolbarVideo.AutosizeBands;
      UpdateCoolBar(CoolbarVideo, ToolBarVideoControls, actShowVideoToolbarControls.Checked);
      UpdateCoolBar(CoolbarVideo, ToolBarVideoEntry, actShowVideoToolbarEntry.Checked);
      UpdateCoolBar(CoolbarVideo, ToolBarVideoOther, actShowVideoToolbarOther.Checked);
      UpdateCoolBar(CoolbarVideo, ToolBarVideoVolume, actShowVideoToolbarVolume.Checked);
      CoolbarVideo.EndUpdate;

      LayoutVideo.Width := Width div 2;
    end;

    Exit;
  end; //if not FileExists

  cfg := TXMLConfig.Create(NIL);
  with cfg do
  try
    FileName := SettingsFileName;

    if OnlyVSTColumnsSize then
    begin
      with VSTOptions, frmMain, VST do
      begin
        OpenKey('VST');
        if (DrawMode = dmList) and (Header.Columns.Count > 0) then
        begin
          for i := 0 to Header.Columns.Count-1 do
            Header.Columns[i].Width := Scale96ToForm(GetValue('Column' + IntToStr(i), 100));
        end;
        CloseKey;
      end;
      Exit;
    end;

    // the settings of an older version that must be changed (keys renamed,
    // values with another meaning...), see MigrateSettings
    MigrateSettings(cfg, GetValue('Settings/SettingsVersion', 0));

    with AppOptions do
    begin
      OpenKey('Settings');
      GUILanguage := GetValue('Language', GUILanguage);
      HunspellLanguage := GetValue('HunspellLanguage', HunspellLanguage);
      TMFileName := GetValue('TMFileName', TMFileName);
      TMSrcLang := GetValue('TMSrcLang', TMSrcLang);
      TMDstLang := GetValue('TMDstLang', TMDstLang);
      ShortCutPreset := GetValue('ShortCutFile', ShortCutPreset);
      ShowWelcomeAtStartup := GetValue('ShowWelcomeAtStartup', ShowWelcomeAtStartup);
      AutoBackupSeconds := GetValue('AutoBackupSeconds', AutoBackupSeconds);
      ColorThemeInstance.ColorMode := TColorMode(GetValue('ColorThemeMode', Integer(ColorThemeInstance.ColorMode)));
      AutoCheckErrors := GetValue('AutoCheckErrors', AutoCheckErrors);
      DefChangePlayRate := GetValue('DefChangePlayRate', DefChangePlayRate);
      DialogSegmentThreshold := GetValue('DialogSegmentThreshold', DialogSegmentThreshold);
      ShiftTimeMS := GetValue('ShiftTimeMS', ShiftTimeMS);
      AutoLengthChar := GetValue('AutoLengthChar', AutoLengthChar);
      AutoLengthWord := GetValue('AutoLengthWord', AutoLengthWord);
      AutoLengthLine := GetValue('AutoLengthLine', AutoLengthLine);
      ExpandMs := GetValue('ExpandMs', ExpandMs);
      ExpandChar := GetValue('ExpandChar', ExpandChar);
      ExpandLen := GetValue('ExpandLen', ExpandLen);
      UseOwnFileDialog := GetValue('UseOwnFileDialog', UseOwnFileDialog);
      AskForDeleteLines := GetValue('AskForDeleteLines', AskForDeleteLines);
      AskForInputFPS := GetValue('AskForInputFPS', AskForInputFPS);
      WarnFPSMismatch := GetValue('WarnFPSMismatch', WarnFPSMismatch);
      OfferVideoSubtitles := GetValue('OfferVideoSubtitles', OfferVideoSubtitles);
      AskForInputEncoding := GetValue('AskForInputEncoding', AskForInputEncoding);
      CheckErrorsBeforeSave := GetValue('CheckErrorsBeforeSave', CheckErrorsBeforeSave);
      HIRoundBrackets := GetValue('HIRoundBrackets', HIRoundBrackets);
      QuoteStyle := GetValue('QuoteStyle', QuoteStyle);
      SmartQuotesTyping := GetValue('SmartQuotesTyping', SmartQuotesTyping);
      // also read before the main form exists, see procSingleInstance
      AllowMultipleInstances := GetValue('AllowMultipleInstances', AllowMultipleInstances);
      ProjectThumbnails := GetValue('ProjectThumbnails', ProjectThumbnails);
      ToolBarIconSize := GetValue('ToolBarIconSize', ToolBarIconSize);
      WebSearchURL := GetValue('WebSearchURL', WebSearchURL);
      TextToFind := GetValue('TextToFind', TextToFind);
      CommonErrors := IntegersToErrorSet(GetValue('CommonErrors', ErrorSetToInteger(CommonErrors, 0)), GetValue('CommonErrors2', ErrorSetToInteger(CommonErrors, 1)));
      frmMain.mmoText.CPSBar.Visible := GetValue('ShowCPSBar', True);
      frmMain.mmoTranslation.CPSBar.Visible := frmMain.mmoText.CPSBar.Visible;
      Subtitles.WriteBOM := GetValue('WriteBOMOnSave', True);
      CloseKey;
      // Unicode favorite chars
      OpenKey('UnicodeChars');
      i := 0;
      sl := TStringList.Create;
      try
        sl.SkipLastLineBreak := True;
        repeat
          s := GetValue('Fav'+i.ToString, '');
          if not s.IsEmpty then sl.Add(s);
          Inc(i);
        until s = '';
      finally
        if sl.Count > 0 then
        begin
          SetLength(UnicodeChars, sl.Count);
          for i := 0 to sl.Count-1 do
            UnicodeChars[i] := sl[i];

          FillMenuWithUnicodeChars(frmMain.mnuEditInsertChar);
        end;
        sl.Free;
      end;
      CloseKey;

      with Workspace, frmMain do
      begin
        OpenKey('Workspace');
        SetViewMode(TViewMode(GetValue('ViewMode', 0)));
        WorkMode := TWorkMode(GetValue('WorkMode', Integer(WorkMode)));
        TranslatorMode := GetValue('TranslatorMode', TranslatorMode);
        SetTranslatorMode(TranslatorMode);
        FPS.DefFPS := DefFPSList[GetValue('DefFPS', 0)]; //StrToSingle(ReplaceString(GetValue('DefFPS', SingleToStr(FPS.DefFPS, FormatSettings)), '.', FormatSettings.DecimalSeparator), 25, FormatSettings);
        FPS.InputFPS := DefFPSList[GetValue('InputFPS', 0)]; //StrToSingle(ReplaceString(GetValue('InputFPS', SingleToStr(FPS.DefFPS, FormatSettings)), '.', FormatSettings.DecimalSeparator), 25, FormatSettings);
        FPS.OutputFPS := DefFPSList[GetValue('OutputFPS', 0)]; //StrToSingle(ReplaceString(GetValue('OutputFPS', SingleToStr(FPS.DefFPS, FormatSettings)), '.', FormatSettings.DecimalSeparator), 25, FormatSettings);
        DefEncoding  := GetValue('DefEncoding', DefEncoding);
        // by name, the index changes when a format is added (alphabetical order)
        DefFormat    := NameToFormat(GetValue('DefFormatName', ''), True);
        if DefFormat = sfInvalid then
        begin
          // settings of older versions, before D-Cinema Interop and SMPTE
          // (without the key, SubRip: before, its index of today was shifted
          // too and gave another format)
          i := GetValue('DefFormat', -1);
          if i < 0 then i := 39; // SubRip in the list of then
          if i >= 14 then Inc(i, 2);
          // and before MacCaption MCC (32, MacSUB then) and Scenarist SCC (37, SoftNI)
          if i >= 37 then Inc(i, 2)
          else if i >= 32 then Inc(i);
          // and before EBU-TT-D (after EBU, 22), IMSC 1.1 (after I-Author,
          // 25), PAC and SAMI (after Netflix, 37)
          if i > 37 then Inc(i, 4)
          else if i > 25 then Inc(i, 2)
          else if i > 22 then Inc(i);
          if (i > Integer(sfInvalid)) and (i <= Integer(High(TUWSubtitleFormats))) then
            DefFormat := TUWSubtitleFormats(i)
          else
            DefFormat := sfSubRip;
        end;
        SetVideoPreview(GetValue('VideoPreview', False));
        SetWaveformPreview(GetValue('AudioPreview', False));
        SetDockVideoWindow(GetValue('DockVideoControls', True));
        SetDockWaveformWindow(GetValue('DockAudioControls', True));
        //VideoOffset := GetValue('VideoOffset', 0);
        Workspace.Layout := GetValue('Layout', 0);
        SetWorkspaceLayout(Workspace.Layout);
        CloseKey;
      end;

      with Conventions do
      begin
        OpenKey('CommonErrorsCfg');
        Name := GetValue('Profile', Name);
        RepeatableChars := GetValue('RepeatableChars', RepeatableChars);
        ProhibitedChars := GetValue('ProhibitedChars', ProhibitedChars);
        CPSLineLenStrategy := GetValue('CPSLineLenStrategy', CPSLineLenStrategy);
        NewSubtitleMS := GetValue('NewSubtitleMS', NewSubtitleMS);
        MinDuration := GetValue('MinDuration', MinDuration);
        MinDurationPerWord := GetValue('MinDurationPerWord', MinDurationPerWord);
        MaxDuration := GetValue('MaxDuration', MaxDuration);
        MaxLines := GetValue('MaxLines', MaxLines);
        MinPause := GetValue('MinPause', MinPause);
        PauseInFrames := GetValue('PauseInFrames', PauseInFrames);
        MaxCPS := GetValue('MaxCPS', MaxCPS);
        RepeatedTolerance := GetValue('RepeatedTolerance', RepeatedTolerance);
        WPM := GetValue('WPM', WPM);
        CPL := GetValue('CPL', CPL);
        CPLOneLine := GetValue('CPLOneLine', CPLOneLine);
        ShotcutSnapArea := GetValue('ShotcutSnapArea', ShotcutSnapArea);
        ShotcutThreshold := GetValue('ShotcutThreshold', ShotcutThreshold);
        ShotcutInCues := GetValue('ShotcutInCues', ShotcutInCues);
        ShotcutOutCues := GetValue('ShotcutOutCues', ShotcutOutCues);
        Chaining := GetValue('Chaining', Chaining);
        DotsOnSplit := GetValue('DotsOnSplit', DotsOnSplit);
        CloseKey;

        if PauseInFrames then
          frmMain.WAVE.MinimumBlank := FramesToTime(MinPause, Workspace.FPS.OutputFPS.FPS)
        else
          frmMain.WAVE.MinimumBlank := MinPause;

        frmMain.mmoText.CPSBar.Max := MaxCPS;
      end;

      with VSTOptions, frmMain do
      begin
        OpenKey('VST');
        DrawErrors := GetValue('DrawErrors', DrawErrors);
        DrawTags := GetValue('DrawTags', DrawTags);
        DrawMode := TVSTDrawMode(GetValue('DrawMode', Integer(DrawMode)));
        actShowColumnNumber.Checked := GetValue('ColumnNumber', actShowColumnNumber.Checked);
        actShowColumnTimes.Checked := GetValue('ColumnTimes', actShowColumnTimes.Checked);
        actShowColumnDuration.Checked := GetValue('ColumnDuration', actShowColumnDuration.Checked);
        actShowColumnStyleAndActor.Checked := GetValue('ColumnStyleAndActor', actShowColumnStyleAndActor.Checked);
        actShowColumnCPS.Checked := GetValue('ColumnCPS', actShowColumnCPS.Checked);
        actShowColumnWPM.Checked := GetValue('ColumnWPM', actShowColumnWPM.Checked);
        actShowColumnCPL.Checked := GetValue('ColumnCPL', actShowColumnCPL.Checked);
        CloseKey;
      end;

      with MPVOptions, frmMain do
      begin
        OpenKey('MPV');
        SubtitleHandleByMPV := GetValue('SubtitleHandleByMPV', SubtitleHandleByMPV);
        MPV.Core.UseHWDec := GetValue('UseHWDec', MPV.Core.UseHWDec);
        AutoStartPlaying := GetValue('AutoStartPlaying', AutoStartPlaying);
        PreviewFrameOnDrag := GetValue('PreviewFrameOnDrag', PreviewFrameOnDrag);
        AutoExtractWaveform := GetValue('AutoExtractWaveform', AutoExtractWaveform);
        ShotChangePreview := GetValue('ShotChangePreview', ShotChangePreview);
        SafeArea := EnsureRange(GetValue('SafeArea', SafeArea), saNone, saClassic);
        SubtitleToShow := TSubtitleMode(GetValue('SubtitleToShow', Integer(SubtitleToShow)));
        actMediaAutoScroll.Checked := GetValue('UpdateListOnPreview', actMediaAutoScroll.Checked);
        actMediaChangePlayRate.Checked := GetValue('MediaChangePlayRate', actMediaChangePlayRate.Checked);
        actShowActorOnPreview.Checked := GetValue('ShowActorOnPreview', actShowActorOnPreview.Checked);
        TextBorderColor := GetValue('TextBorderColor', TextBorderColor);
        TextColor := GetValue('TextColor', TextColor);
        TextShadowColor := GetValue('TextShadowColor', TextShadowColor);
        TextBackgroundColor := GetValue('TextBackgroundColor', TextBackgroundColor);
        UseTextShadowColor := GetValue('UseTextShadowColor', UseTextShadowColor);
        UseTextBackgroundColor := GetValue('UseTextBackgroundColor', UseTextBackgroundColor);
        TextPosition := GetValue('TextPosition', TextPosition);
        TextSize := GetValue('TextSize', TextSize);
        TextFont := GetValue('TextFont', TextFont);
        TextShadowOffset := GetValue('TextShadowOffset', TextShadowOffset);
        MPV.RendererMode := TMPVPlayerRenderMode(GetValue('RendererMode', Integer({$IFDEF WINDOWS}rmEmbedding{$ELSE}rmOpenGL{$ENDIF})));
        SeekTime         := GetValue('SeekTime', 5000);
        FrameStep        := GetValue('FrameStep', 1);
        Volume.Percent   := GetValue('Volume', 75);
        Volume.Mute      := GetValue('Mute', False);
        sbrVolume.Position := Volume.Percent;
        actMediaVolumeMute.Checked := Volume.Mute;
        UpdateMuteIcon;
        MPVSetVideoAspectRatio(TMPVPlayerVideoAspectRatio(GetValue('AspectRatio', 0)));
        CloseKey;
        // MPV Additional Options
        OpenKey('MPVAdditionalOptions');
        i := 0;
        sl := TStringList.Create;
        try
          sl.SkipLastLineBreak := True;
          repeat
            s := GetValue('opt'+i.ToString, '');
            if not s.IsEmpty then sl.Add(s);
            Inc(i);
          until s = '';
        finally
          if sl.Count > 0 then
          begin
            SetLength(AdditionalOptions, sl.Count);
            for i := 0 to sl.Count-1 do
              AdditionalOptions[i] := sl[i];
          end;
          sl.Free;
        end;
        CloseKey;
      end;

      with WAVEOptions do
      begin
        OpenKey('WAVE');
        LoopCount := GetValue('LoopCount', LoopCount);
        frmMain.WAVE.DrawGAP := GetValue('DrawGAP', False);
        frmMain.WAVE.SubtitlesPercent := GetValue('SubtitlesPercent', 50);
        // colors chosen in Settings (the theme's ones if not)
        ColorThemeInstance.CustomWaveColor := TColor(GetValue('CustomWaveColor', Integer(clNone)));
        ColorThemeInstance.CustomWaveItemColor := TColor(GetValue('CustomWaveItemColor', Integer(clNone)));
        if ColorThemeInstance.CustomWaveItemColor <> clNone then
          frmMain.WAVE.CustomColors.Item := ColorToBGRA(ColorThemeInstance.CustomWaveItemColor);
        if ColorThemeInstance.CustomWaveColor <> clNone then
          frmMain.WAVE.CustomColors.Waveform := ColorToBGRA(ColorThemeInstance.CustomWaveColor);
        frmMain.actViewShotChange.Checked := GetValue('ViewShotChanges', False);
        frmMain.actViewShotChangeExecute(NIL);
        frmMain.actCenterWaveform.Checked := GetValue('CenterWaveform', False);
        frmMain.actCenterWaveformExecute(NIL);
        frmMain.actShowSpectrogram.Checked := GetValue('ShowSpectrogram', False);
        frmMain.actShowSpectrogramExecute(NIL);
        CloseKey;
      end;

      with Tools do
      begin
        OpenKey('Tools');
        FFmpeg                       := GetValue('FFmpeg', FFmpeg);
        FFmpeg_ParamsForAudioExtract := GetValue('FFmpeg_ParamsForAudioExtract', FFmpeg_ParamsForAudioExtract);
        FFmpeg_ParamsForShotChanges  := GetValue('FFmpeg_ParamsForShotChanges', FFmpeg_ParamsForShotChanges);
        FFmpeg_ParamsForWhisper      := GetValue('FFmpeg_ParamsForWhisper', FFmpeg_ParamsForWhisper);
        // the default of before had the voice filter (Windows only): now it's
        // the option of the Waveform extractor, off by default
        if (FFMPEG_ParamsOld <> '') and (FFmpeg_ParamsForAudioExtract = FFMPEG_ParamsOld) then
          FFmpeg_ParamsForAudioExtract := FFMPEG_Params;
        AudioChannel                 := GetValue('AudioChannel', AudioChannel);
        WaveformVoiceFilter          := GetValue('WaveformVoiceFilter', WaveformVoiceFilter);
        Demucs                       := GetValue('Demucs', Demucs);
        DemucsVoice                  := GetValue('DemucsVoice', DemucsVoice);
        TranslateEngine              := GetValue('TranslateEngine', TranslateEngine);
        AITranslateURL               := GetValue('AITranslateURL', AITranslateURL);
        AITranslateModel             := GetValue('AITranslateModel', AITranslateModel);
        AITranslateKey               := GetValue('AITranslateKey', AITranslateKey);
        DeepLKey                     := GetValue('DeepLKey', DeepLKey);
        // the path is saved even when empty: an empty one (saved before
        // installing PySceneDetect) or one that no longer exists would hide
        // the detected one forever
        if FileExists(GetValue('PySceneDetect', '')) then
          PySceneDetect := GetValue('PySceneDetect', PySceneDetect);
        PySceneDetect_Params := GetValue('PySceneDetect_Params', PySceneDetect_Params);
        // saved by older versions, which didn't use it: without a detector and
        // without %value the sensitivity would do nothing
        if (PySceneDetect_Params = '') or (PySceneDetect_Params = SCENEDETECT_SCParams_Old) then
          PySceneDetect_Params := SCENEDETECT_SCParams;
        if FFmpeg_ParamsForShotChanges = '' then
          FFmpeg_ParamsForShotChanges := FFMPEG_SCParams;
        WhisperCPP        := ResolveWhisperCPP(GetValue('WhisperCPP', WhisperCPP));
        WhisperCPP_Params := GetValue('WhisperCPP_Params', WhisperCPP_Params);
        WhisperCPP_Additional := GetValue('WhisperCPP_Additional', WhisperCPP_Additional);
        FasterWhisper        := GetValue('FasterWhisper', FasterWhisper);
        FasterWhisper_Params := GetValue('FasterWhisper_Params', FasterWhisper_Params);
        FasterWhisper_Additional := GetValue('FasterWhisper_Additional', FasterWhisper_Additional);
        CustomEngine := GetValue('CustomEngine', CustomEngine);
        // a value out of range (a newer version's engine) is the first one
        i := GetValue('WhisperEngine', 0);
        if (i < Ord(Low(TWhisperEngine))) or (i > Ord(High(TWhisperEngine))) then i := 0;
        WhisperEngine := TWhisperEngine(i);
        YTDLP := GetValue('YTDLP', YTDLP);
        YTDLP_Cookies := GetValue('YTDLP_Cookies', YTDLP_Cookies);
        Tesseract := GetValue('Tesseract', Tesseract);
        // older settings saved it empty, and an install moved/removed leaves a dead path
        if not FileExists(Tesseract) then
          Tesseract := FindTesseract;

        API_KEY_TTS := GetValue('API_KEY_TTS', '');
        CloseKey;
      end;

      with frmMain do
      begin
        OpenKey(Name);
        SetBounds(GetValue('X', Left), GetValue('Y', Top), GetValue('W', Width), GetValue('H', Height));
        // the defaults at 96 DPI too, they were scaled twice without a saved value
        LayoutVideo.Width := Scale96ToForm(GetValue('VW', ScaleFormTo96(LayoutVideo.Width)));
        LayoutWaveform.Height := Scale96ToForm(GetValue('WF', ScaleFormTo96(LayoutWaveform.Height)));
        VST.Font.Size := GetValue('VSTFontSize', VST.Font.Size);
        VST.Header.Font.Size := VST.Font.Size;
        mmoText.Font.Size := GetValue('TextBoxFontSize', mmoText.Font.Size);
        mmoTranslation.Font.Size := mmoText.Font.Size;
        CloseKey;

        OpenKey('CoolBarMain');
        c := CoolBarMain.Bands.Count;
        SetLength(bands, c);
        for i := 0 to c-1 do
        begin
          OpenKey('Id'+CoolBarMain.Bands[i].ID.ToString);
          CoolBarMain.Bands[i].Break := GetValue('Break', False);
          CoolBarMain.Bands[i].Visible := GetValue('Visible', True);
          CoolBarMain.Bands[i].Width := GetValue('Width', CoolBarMain.Bands[i].Width);
          bands[i] := GetValue('Pos', i);
          CloseKey;
        end;
        actShowToolBarFile.Checked        := GetValue('File', True);
        actShowToolBarGeneral.Checked     := GetValue('General', True);
        actShowToolBarEntry.Checked       := GetValue('Entry', True);
        actShowToolBarView.Checked        := GetValue('View', False);
        actShowToolBarFPS.Checked         := GetValue('FPS', True);
        actShowToolBarFormat.Checked      := GetValue('Format', False);
        actShowToolBarEncoding.Checked    := GetValue('Encoding', False);
        actShowToolbarQuickAction.Checked := GetValue('QuickAction', True);
        CloseKey;

        for i := 0 to c-1 do
          for j := 0 to c-1 do
            if bands[j] = i then
            begin
              CoolBarMain.Bands.FindItemID(j).Index := i;
              Break;
            end;
        SetLength(bands, 0);

        OpenKey('CoolBarWaveform');
        c := CoolbarWaveform.Bands.Count;
        SetLength(bands, c);
        for i := 0 to c-1 do
        begin
          OpenKey('Id'+CoolBarWaveform.Bands[i].ID.ToString);
          CoolBarWaveform.Bands[i].Break := GetValue('Break', False);
          CoolBarWaveform.Bands[i].Visible := GetValue('Visible', True);
          CoolBarWaveform.Bands[i].Width := GetValue('Width', CoolBarWaveform.Bands[i].Width);
          bands[i] := GetValue('Pos', i);
          CloseKey;
        end;
        actShowWaveformToolbarControls.Checked    := GetValue('WaveformControls', True);
        actShowWaveformToolbarEntry.Checked       := GetValue('WaveformEntry', True);
        actShowWaveformToolbarZoom.Checked        := GetValue('WaveformZoom', True);
        actShowWaveformToolbarShotchanges.Checked := GetValue('WaveformShotchanges', False);
        actShowWaveformToolbarOther.Checked       := GetValue('WaveformOther', False);
        CloseKey;

        for i := 0 to c-1 do
          for j := 0 to c-1 do
            if bands[j] = i then
            begin
              CoolbarWaveform.Bands.FindItemID(j).Index := i;
              Break;
            end;
        SetLength(bands, 0);

        OpenKey('CoolBarEditor');
        c := CoolbarEditor.Bands.Count;
        SetLength(bands, c);
        for i := 0 to c-1 do
        begin
          OpenKey('Id'+CoolbarEditor.Bands[i].ID.ToString);
          CoolbarEditor.Bands[i].Break := GetValue('Break', False);
          CoolbarEditor.Bands[i].Visible := GetValue('Visible', True);
          CoolbarEditor.Bands[i].Width := GetValue('Width', CoolbarEditor.Bands[i].Width);
          bands[i] := GetValue('Pos', i);
          CloseKey;
        end;
        actShowEditorToolbarBasic.Checked     := GetValue('EditorBasic', True);
        actShowEditorToolbarFormat.Checked    := GetValue('EditorFormat', True);
        actShowEditorToolbarAlignment.Checked := GetValue('EditorAlignment', True);
        actShowEditorToolbarEntry.Checked     := GetValue('EditorEntry', False);
        actShowEditorToolbarLines.Checked     := GetValue('EditorLines', False);
        actShowEditorToolbarWords.Checked     := GetValue('EditorWords', False);
        CloseKey;

        for i := 0 to c-1 do
          for j := 0 to c-1 do
            if bands[j] = i then
            begin
              CoolbarEditor.Bands.FindItemID(j).Index := i;
              Break;
            end;
        SetLength(bands, 0);

        OpenKey('CoolBarVideo');
        c := CoolbarVideo.Bands.Count;
        SetLength(bands, c);
        for i := 0 to c-1 do
        begin
          OpenKey('Id'+CoolbarVideo.Bands[i].ID.ToString);
          CoolbarVideo.Bands[i].Break := GetValue('Break', False);
          CoolbarVideo.Bands[i].Visible := GetValue('Visible', True);
          CoolbarVideo.Bands[i].Width := GetValue('Width', CoolbarVideo.Bands[i].Width);
          bands[i] := GetValue('Pos', i);
          CloseKey;
        end;
        actShowVideoToolbarControls.Checked := GetValue('VideoControls', True);
        actShowVideoToolbarEntry.Checked    := GetValue('VideoEntry', True);
        actShowVideoToolbarOther.Checked    := GetValue('VideoOther', False);
        actShowVideoToolbarVolume.Checked   := GetValue('VideoVolume', False);
        CloseKey;

        for i := 0 to c-1 do
          for j := 0 to c-1 do
            if bands[j] = i then
            begin
              CoolbarEditor.Bands.FindItemID(j).Index := i;
              Break;
            end;
        SetLength(bands, 0);

        UpdateCoolBar(CoolbarMain, NIL, False);
        UpdateCoolBar(CoolbarWaveform, NIL, False);
        UpdateCoolBar(CoolbarEditor, NIL, False);
        UpdateCoolBar(CoolbarVideo, NIL, False);
      end;
    end;
    // Format properties
    OpenKey('FormatProperties');
      //
      OpenKey(FormatToName(sfAdvancedSubtitles, True));
      with Subtitles.FormatProperties^.AdvancedSubtitles do
      begin
        Language  := GetValue('Language', Language);
        FontName  := GetValue('FontName', FontName);
        FontSize  := GetValue('FontSize', FontSize);
        FontColor := GetValue('FontColor', FontColor);
        X         := GetValue('X', X);
        Y         := GetValue('Y', Y);
        W         := GetValue('W', W);
        H         := GetValue('H', H);;
        Alignment := GetValue('Alignment', Alignment);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfCavena890, True));
      with Subtitles.FormatProperties^.Cavena890 do
      begin
        AnsiStringToAnsiChar(TapeNumber, GetValue('TapeNumber', TapeNumber));
        AnsiStringToAnsiChar(TranslatedTitle, GetValue('TranslatedTitle', TranslatedTitle));
        AnsiStringToAnsiChar(Translator, GetValue('Translator', Translator));
        AnsiStringToAnsiChar(TranslatedEpisode, GetValue('TranslatedEpisode', TranslatedEpisode));
        AnsiStringToAnsiChar(Comments, GetValue('Comments', Comments));
        AnsiStringToAnsiChar(PrimaryFont, GetValue('PrimaryFont', PrimaryFont));
        AnsiStringToAnsiChar(OriginalTitle, GetValue('OriginalTitle', OriginalTitle));
        AnsiStringToAnsiChar(SecondaryFont, GetValue('SecondaryFont', SecondaryFont));
        AnsiStringToAnsiChar(StartTime, GetValue('StartTime', StartTime));
        AnsiStringToAnsiChar(Producer, GetValue('Producer', Producer));
        AnsiStringToAnsiChar(EpisodeTitle, GetValue('EpisodeTitle', EpisodeTitle));
        PrimaryLanguage := GetValue('PrimaryLanguage', PrimaryLanguage);
      end;
      CloseKey;
      //
      OpenKey('DCinema');
      with Subtitles.FormatProperties^.DCinema do
      begin
        Title        := GetValue('Title', Title);
        ReelNumber   := GetValue('ReelNumber', ReelNumber);
        Language     := GetValue('Language', Language);
        FontId       := GetValue('FontId', FontId);
        FontURI      := GetValue('FontURI', FontURI);
        FontSize     := GetValue('FontSize', FontSize);
        FontColor    := Cardinal(GetValue('FontColor', Integer(FontColor)));
        Effect       := GetValue('Effect', Effect);
        EffectColor  := Cardinal(GetValue('EffectColor', Integer(EffectColor)));
        VPosition    := GetValue('VPosition', VPosition);
        LineSpacing  := GetValue('LineSpacing', LineSpacing);
        FadeUpTime   := GetValue('FadeUpTime', FadeUpTime);
        FadeDownTime := GetValue('FadeDownTime', FadeDownTime);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfDVDSubtitle, True));
      with Subtitles.FormatProperties^.DVDSubtitle do
      begin
        Assigned := GetValue('Assigned', Assigned);
        DiskId   := GetValue('DiskId', DiskId);
        DVDTitle := GetValue('DVDTitle', DVDTitle);
        Language := GetValue('Language', Language);
        Author   := GetValue('Author', Author);
        Web      := GetValue('Web', Web);
        Info     := GetValue('Info', Info);
        License  := GetValue('License', License);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfEBU, True));
      with Subtitles.FormatProperties^.EBU do
      begin
        DiskFormatCode            := GetValue('DiskFormatCode', DiskFormatCode);
        CodePageNumber            := GetValue('CodePageNumber', CodePageNumber);
        DisplayStandardCode       := GetValue('DisplayStandardCode', DisplayStandardCode);
        CharCodeTableNumber       := GetValue('CharCodeTableNumber', CharCodeTableNumber);
        LanguageCode              := GetValue('LanguageCode', LanguageCode);
        CountryOrigin             := GetValue('CountryOrigin', CountryOrigin);
        MaxNumberDisplayableChars := GetValue('MaxNumberDisplayableChars', MaxNumberDisplayableChars);
        MaxNumberDisplayableRows  := GetValue('MaxNumberDisplayableRows', MaxNumberDisplayableRows);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfAdvancedSubStationAlpha, True));
      with Subtitles.FormatProperties^.SSA do
      begin
        DefaultStyleSettings := GetValue('DefaultStyleSettings', DefaultStyleSettings);
      end;
      CloseKey;
      //
      OpenKey('TimedText');
      with Subtitles.FormatProperties^.TimedText do
      begin
        Language := GetValue('Language', Language);
      end;
      CloseKey;
      //
      OpenKey('iTunesTimedText');
      with Subtitles.FormatProperties^.ITunesTimedText do
      begin
        Language := GetValue('Language', Language);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfWebVTT, True));
      with Subtitles.FormatProperties^.WebVTT do
      begin
        WriteCueIdentifiers := GetValue('WriteCueIdentifiers', WriteCueIdentifiers);
        UseXTIMESTAMP       := GetValue('UseXTIMESTAMP', UseXTIMESTAMP);
        MPEGTS              := GetValue('MPEGTS', MPEGTS);
        LOCAL               := GetValue('LOCAL', LOCAL);
        VoiceColors         := GetValue('VoiceColors', VoiceColors);
      end;
      CloseKey;
      //
    CloseKey;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

// Writes the settings file. Creating it fails if another process has it
// locked (FPC locks the file while creating it, and then reports a bogus
// "Bad file number" error), e.g. another Tero instance saving at the same
// time or a sync/backup tool. Retry a few times and, if it still fails, don't
// raise: losing this save is better than the "Press Abort to kill the
// program" dialog. The previous file is not modified in that case.
procedure TXMLConfigSafeFlush.SafeFlush;
var
  i: Integer;
begin
  for i := 1 to 5 do
    try
      Flush;
      Exit;
    except
      on E: EStreamError do
        if i < 5 then
          Sleep(100)
        else
          // don't try again when it is freed
          FModified := False;
    end;
end;

// -----------------------------------------------------------------------------

procedure SaveSettings;
var
  i: Integer;
begin
  with TXMLConfig.Create(NIL) do
  try
    FileName := SettingsFileName;
    //Clear;
    RootName := RootCfg;
    SetValue('Settings/SettingsVersion', CurrentSettingsVersion);
    with AppOptions do
    begin
      OpenKey('Settings');
      SetValue('Language', GUILanguage);
      SetValue('HunspellLanguage', HunspellLanguage);
      SetValue('TMFileName', TMFileName);
      SetValue('TMSrcLang', TMSrcLang);
      SetValue('TMDstLang', TMDstLang);
      SetValue('ShortCutFile', ShortCutPreset);
      SetValue('ShowWelcomeAtStartup', ShowWelcomeAtStartup);
      SetValue('AutoBackupSeconds', AutoBackupSeconds);
      SetValue('ColorThemeMode', Integer(ColorThemeInstance.ColorMode));
      SetValue('AutoCheckErrors', AutoCheckErrors);
      SetValue('DefChangePlayRate', DefChangePlayRate);
      SetValue('DialogSegmentThreshold', DialogSegmentThreshold);
      SetValue('ShiftTimeMS', ShiftTimeMS);
      SetValue('AutoLengthChar', AutoLengthChar);
      SetValue('AutoLengthWord', AutoLengthWord);
      SetValue('AutoLengthLine', AutoLengthLine);
      SetValue('ExpandMs', ExpandMs);
      SetValue('ExpandChar', ExpandChar);
      SetValue('ExpandLen', ExpandLen);
      SetValue('UseOwnFileDialog', UseOwnFileDialog);
      SetValue('AskForDeleteLines', AskForDeleteLines);
      SetValue('AskForInputFPS', AskForInputFPS);
      SetValue('WarnFPSMismatch', WarnFPSMismatch);
      SetValue('OfferVideoSubtitles', OfferVideoSubtitles);
      SetValue('AskForInputEncoding', AskForInputEncoding);
      SetValue('CheckErrorsBeforeSave', CheckErrorsBeforeSave);
      SetValue('HIRoundBrackets', HIRoundBrackets);
      SetValue('QuoteStyle', QuoteStyle);
      SetValue('SmartQuotesTyping', SmartQuotesTyping);
      SetValue('AllowMultipleInstances', AllowMultipleInstances);
      SetValue('ProjectThumbnails', ProjectThumbnails);
      SetValue('ToolBarIconSize', ToolBarIconSize);
      SetValue('WebSearchURL', WebSearchURL);
      SetValue('TextToFind', TextToFind);
      SetValue('CommonErrors', ErrorSetToInteger(CommonErrors, 0));
      SetValue('CommonErrors2', ErrorSetToInteger(CommonErrors, 1));
      SetValue('ShowCPSBar', frmMain.mmoText.CPSBar.Visible);
      SetValue('WriteBOMOnSave', Subtitles.WriteBOM);
      CloseKey;
      // Unicode favorite chars
      if Length(UnicodeChars) > 0 then
      begin
        OpenKey('UnicodeChars');
        for i := 0 to High(UnicodeChars) do
          SetValue('Fav'+i.ToString, UnicodeChars[i]);
        CloseKey;
      end
      else
        DeletePath('UnicodeChars');

      with Conventions do
      begin
        OpenKey('CommonErrorsCfg');
        SetValue('Profile', Name);
        SetValue('RepeatableChars', RepeatableChars);
        SetValue('ProhibitedChars', ProhibitedChars);
        SetValue('MaxLines', MaxLines);
        SetValue('MaxDuration', MaxDuration);
        SetValue('MinDuration', MinDuration);
        SetValue('MinDurationPerWord', MinDurationPerWord);
        SetValue('MinPause', MinPause);
        SetValue('PauseInFrames', PauseInFrames);
        SetValue('MaxCPS', MaxCPS);
        SetValue('RepeatedTolerance', RepeatedTolerance);
        SetValue('WPM', WPM);
        SetValue('CPL', CPL);
        SetValue('CPLOneLine', CPLOneLine);
        SetValue('CPSLineLenStrategy', CPSLineLenStrategy);
        SetValue('NewSubtitleMS', NewSubtitleMS);
        SetValue('ShotcutSnapArea', ShotcutSnapArea);
        SetValue('ShotcutThreshold', ShotcutThreshold);
        SetValue('ShotcutInCues', ShotcutInCues);
        SetValue('ShotcutOutCues', ShotcutOutCues);
        SetValue('Chaining', Chaining);
        SetValue('DotsOnSplit', DotsOnSplit);
        CloseKey;
      end;

      with Workspace, frmMain do
      begin
        OpenKey('Workspace');
        SetValue('ViewMode', Integer(ViewMode));
        SetValue('WorkMode', Integer(WorkMode));
        SetValue('TranslatorMode', TranslatorMode);
        SetValue('DefFPS', FPSInfoToIndex(FPS.DefFPS)); //SingleToStr(FPS.DefFPS, FormatSettings).Replace(FormatSettings.DecimalSeparator, '.'));
        SetValue('InputFPS', FPSInfoToIndex(FPS.InputFPS)); //SingleToStr(FPS.InputFPS, FormatSettings).Replace(FormatSettings.DecimalSeparator, '.'));
        SetValue('OutputFPS', FPSInfoToIndex(FPS.OutputFPS)); //SingleToStr(FPS.OutputFPS, FormatSettings).Replace(FormatSettings.DecimalSeparator, '.'));
        SetValue('DefEncoding', DefEncoding);
        SetValue('DefFormat', Integer(DefFormat));
        SetValue('DefFormatName', FormatToName(DefFormat, True));
        SetValue('VideoPreview', actVideoPreview.Checked);
        SetValue('AudioPreview', actTimeline.Checked);
        SetValue('DockVideoControls', actUnDockVideo.Checked);
        SetValue('DockAudioControls', actUnDockWaveform.Checked);
        //SetValue('VideoOffset', VideoOffset);
        SetValue('Layout', Layout);
        CloseKey;
      end;

      with VSTOptions, frmMain, VST do
      begin
        OpenKey('VST');
        SetValue('DrawErrors', DrawErrors);
        SetValue('DrawTags', DrawTags);
        SetValue('DrawMode', Integer(DrawMode));
        SetValue('ColumnNumber', actShowColumnNumber.Checked);
        SetValue('ColumnTimes', actShowColumnTimes.Checked);
        SetValue('ColumnDuration', actShowColumnDuration.Checked);
        SetValue('ColumnStyleAndActor', actShowColumnStyleAndActor.Checked);
        SetValue('ColumnCPS', actShowColumnCPS.Checked);
        SetValue('ColumnWPM', actShowColumnWPM.Checked);
        SetValue('ColumnCPL', actShowColumnCPL.Checked);

        if (DrawMode = dmList) and (Header.Columns.Count > 0) then
        begin
          for i := 0 to Header.Columns.Count-1 do
            SetValue('Column' + IntToStr(i), ScaleFormTo96(Header.Columns[i].Width));
        end;

        CloseKey;
      end;

      with MPVOptions, frmMain do
      begin
        OpenKey('MPV');
        SetValue('SubtitleHandleByMPV', SubtitleHandleByMPV);
        SetValue('UseHWDec', MPV.Core.UseHWDec);
        SetValue('AutoStartPlaying', AutoStartPlaying);
        SetValue('PreviewFrameOnDrag', PreviewFrameOnDrag);
        SetValue('AutoExtractWaveform', AutoExtractWaveform);
        SetValue('ShotChangePreview', ShotChangePreview);
        SetValue('SafeArea', SafeArea);
        SetValue('SubtitleToShow', Integer(SubtitleToShow));
        SetValue('UpdateListOnPreview', actMediaAutoScroll.Checked);
        SetValue('MediaChangePlayRate', actMediaChangePlayRate.Checked);
        SetValue('ShowActorOnPreview', actShowActorOnPreview.Checked);
        SetValue('TextBorderColor', TextBorderColor);
        SetValue('TextColor', TextColor);
        SetValue('TextShadowColor', TextShadowColor);
        SetValue('TextBackgroundColor', TextBackgroundColor);
        SetValue('UseTextShadowColor', UseTextShadowColor);
        SetValue('UseTextBackgroundColor', UseTextBackgroundColor);
        SetValue('TextPosition', TextPosition);
        SetValue('TextSize', TextSize);
        SetValue('TextFont', TextFont);
        SetValue('TextShadowOffset', TextShadowOffset);
        SetValue('RendererMode', Integer(MPV.RendererMode));
        SetValue('SeekTime', SeekTime);
        SetValue('FrameStep', FrameStep);
        SetValue('Volume', Volume.Percent);
        SetValue('Mute', Volume.Mute);
        SetValue('AspectRatio', Integer(MPV.AspectRatio));
        CloseKey;
        // MPV Additional Options
        if Length(AdditionalOptions) > 0 then
        begin
          OpenKey('MPVAdditionalOptions');
          for i := 0 to High(AdditionalOptions) do
            SetValue('opt'+i.ToString, AdditionalOptions[i]);
          CloseKey;
        end
        else
          DeletePath('MPVAdditionalOptions');
      end;

      with WAVEOptions do
      begin
        OpenKey('WAVE');
        SetValue('LoopCount', LoopCount);
        SetValue('ViewShotChanges', frmMain.actViewShotChange.Checked);
        SetValue('CenterWaveform', frmMain.actCenterWaveform.Checked);
        SetValue('ShowSpectrogram', frmMain.actShowSpectrogram.Checked);
        SetValue('DrawGAP', frmMain.WAVE.DrawGAP);
        SetValue('SubtitlesPercent', frmMain.WAVE.SubtitlesPercent);
        SetValue('CustomWaveColor', Integer(ColorThemeInstance.CustomWaveColor));
        SetValue('CustomWaveItemColor', Integer(ColorThemeInstance.CustomWaveItemColor));
        CloseKey;
      end;

      with Tools do
      begin
        OpenKey('Tools');
        SetValue('FFmpeg', FFmpeg);
        SetValue('FFmpeg_ParamsForAudioExtract', FFmpeg_ParamsForAudioExtract);
        SetValue('FFmpeg_ParamsForShotChanges', FFmpeg_ParamsForShotChanges);
        SetValue('FFmpeg_ParamsForWhisper', FFmpeg_ParamsForWhisper);
        SetValue('AudioChannel', AudioChannel);
        SetValue('WaveformVoiceFilter', WaveformVoiceFilter);
        SetValue('Demucs', Demucs);
        SetValue('DemucsVoice', DemucsVoice);
        SetValue('TranslateEngine', TranslateEngine);
        SetValue('AITranslateURL', AITranslateURL);
        SetValue('AITranslateModel', AITranslateModel);
        SetValue('AITranslateKey', AITranslateKey);
        SetValue('DeepLKey', DeepLKey);
        SetValue('PySceneDetect', PySceneDetect);
        SetValue('PySceneDetect_Params', PySceneDetect_Params);
        SetValue('WhisperCPP', WhisperCPP);
        SetValue('WhisperCPP_Params', WhisperCPP_Params);
        SetValue('WhisperCPP_Additional', WhisperCPP_Additional);
        SetValue('FasterWhisper', FasterWhisper);
        SetValue('FasterWhisper_Params', FasterWhisper_Params);
        SetValue('FasterWhisper_Additional', FasterWhisper_Additional);
        SetValue('CustomEngine', CustomEngine);
        SetValue('WhisperEngine', Integer(WhisperEngine));
        SetValue('YTDLP', YTDLP);
        SetValue('YTDLP_Cookies', YTDLP_Cookies);
        SetValue('Tesseract', Tesseract);

        SetValue('API_KEY_TTS', API_KEY_TTS);
        CloseKey;
      end;

      with frmMain do
      begin
        OpenKey(Name);
        // not shown yet (Exit in the welcome window, macOS): its size, its
        // layout and its state (maximized...) are only restored when it is
        // shown, the saved ones stay (tester list of 22/12)
        if HasBeenShown then
        begin
          SetValue('X', Left);
          SetValue('Y', Top);
          SetValue('W', Width);
          SetValue('H', Height);
          SetValue('VW', ScaleFormTo96(LayoutVideo.Width));
          SetValue('WF', ScaleFormTo96(LayoutWaveform.Height));
          SetValue('State', Integer(WindowState));
        end;
        SetValue('VSTFontSize', VST.Font.Size);
        SetValue('TextBoxFontSize', mmoText.Font.Size);
        CloseKey;

        OpenKey('CoolBarMain');
        for i := 0 to CoolBarMain.Bands.Count-1 do
        begin
          OpenKey('Id'+CoolBarMain.Bands[i].ID.ToString);
          SetValue('Break', CoolBarMain.Bands[i].Break);
          SetValue('Visible', CoolBarMain.Bands[i].Visible);
          if HasBeenShown then SetValue('Width', CoolBarMain.Bands[i].Width);
          SetValue('Pos', i);
          CloseKey;
        end;
        SetValue('File', actShowToolBarFile.Checked);
        SetValue('General', actShowToolBarGeneral.Checked);
        SetValue('Entry', actShowToolBarEntry.Checked);
        SetValue('View', actShowToolBarView.Checked);
        SetValue('FPS', actShowToolBarFPS.Checked);
        SetValue('Format', actShowToolBarFormat.Checked);
        SetValue('Encoding', actShowToolBarEncoding.Checked);
        SetValue('QuickAction', actShowToolbarQuickAction.Checked);
        CloseKey;

        OpenKey('CoolBarWaveform');
        for i := 0 to CoolBarWaveform.Bands.Count-1 do
        begin
          OpenKey('Id'+CoolBarWaveform.Bands[i].ID.ToString);
          SetValue('Break', CoolBarWaveform.Bands[i].Break);
          SetValue('Visible', CoolBarWaveform.Bands[i].Visible);
          if HasBeenShown then SetValue('Width', CoolBarWaveform.Bands[i].Width);
          SetValue('Pos', i);
          CloseKey;
        end;
        SetValue('WaveformControls', actShowWaveformToolbarControls.Checked);
        SetValue('WaveformEntry', actShowWaveformToolbarEntry.Checked);
        SetValue('WaveformZoom', actShowWaveformToolbarZoom.Checked);
        SetValue('WaveformShotchanges', actShowWaveformToolbarShotchanges.Checked);
        SetValue('WaveformOther', actShowWaveformToolbarOther.Checked);
        CloseKey;

        OpenKey('CoolBarEditor');
        for i := 0 to CoolBarEditor.Bands.Count-1 do
        begin
          OpenKey('Id'+CoolBarEditor.Bands[i].ID.ToString);
          SetValue('Break', CoolBarEditor.Bands[i].Break);
          SetValue('Visible', CoolBarEditor.Bands[i].Visible);
          if HasBeenShown then SetValue('Width', CoolBarEditor.Bands[i].Width);
          SetValue('Pos', i);
          CloseKey;
        end;
        SetValue('EditorBasic', actShowEditorToolbarBasic.Checked);
        SetValue('EditorFormat', actShowEditorToolbarFormat.Checked);
        SetValue('EditorAlignment', actShowEditorToolbarAlignment.Checked);
        SetValue('EditorEntry', actShowEditorToolbarEntry.Checked);
        SetValue('EditorLines', actShowEditorToolbarLines.Checked);
        SetValue('EditorWords', actShowEditorToolbarWords.Checked);
        CloseKey;

        OpenKey('CoolBarVideo');
        for i := 0 to CoolBarVideo.Bands.Count-1 do
        begin
          OpenKey('Id'+CoolBarVideo.Bands[i].ID.ToString);
          SetValue('Break', CoolBarVideo.Bands[i].Break);
          SetValue('Visible', CoolBarVideo.Bands[i].Visible);
          if HasBeenShown then SetValue('Width', CoolBarVideo.Bands[i].Width);
          SetValue('Pos', i);
          CloseKey;
        end;
        SetValue('VideoControls', actShowVideoToolbarControls.Checked);
        SetValue('VideoEntry', actShowVideoToolbarEntry.Checked);
        SetValue('VideoOther', actShowVideoToolbarOther.Checked);
        SetValue('VideoVolume', actShowVideoToolbarVolume.Checked);
        CloseKey;
      end;
    end;
    // Format properties
    OpenKey('FormatProperties');
      //
      OpenKey(FormatToName(sfAdvancedSubtitles, True));
      with Subtitles.FormatProperties^.AdvancedSubtitles do
      begin
        SetValue('Language', Language);
        SetValue('FontName', FontName);
        SetValue('FontSize', FontSize);
        SetValue('FontColor', FontColor);
        SetValue('X', X);
        SetValue('Y', Y);
        SetValue('W', W);
        SetValue('H', H);
        SetValue('Alignment', Alignment);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfCavena890, True));
      with Subtitles.FormatProperties^.Cavena890 do
      begin
        SetValue('TapeNumber', TapeNumber);
        SetValue('TranslatedTitle', TranslatedTitle);
        SetValue('Translator', Translator);
        SetValue('TranslatedEpisode', TranslatedEpisode);
        SetValue('Comments', Comments);
        SetValue('PrimaryFont', PrimaryFont);
        SetValue('OriginalTitle', OriginalTitle);
        SetValue('SecondaryFont', SecondaryFont);
        SetValue('Producer', Producer);
        SetValue('EpisodeTitle', EpisodeTitle);
        SetValue('PrimaryLanguage', PrimaryLanguage);
      end;
      CloseKey;
      //
      OpenKey('DCinema');
      with Subtitles.FormatProperties^.DCinema do
      begin
        SetValue('Title', Title);
        SetValue('ReelNumber', ReelNumber);
        SetValue('Language', Language);
        SetValue('FontId', FontId);
        SetValue('FontURI', FontURI);
        SetValue('FontSize', FontSize);
        SetValue('FontColor', Integer(FontColor));
        SetValue('Effect', Effect);
        SetValue('EffectColor', Integer(EffectColor));
        SetValue('VPosition', VPosition);
        SetValue('LineSpacing', LineSpacing);
        SetValue('FadeUpTime', FadeUpTime);
        SetValue('FadeDownTime', FadeDownTime);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfDVDSubtitle, True));
      with Subtitles.FormatProperties^.DVDSubtitle do
      begin
        SetValue('Assigned', Assigned);
        SetValue('DiskId', DiskId);
        SetValue('DVDTitle', DVDTitle);
        SetValue('Language', Language);
        SetValue('Author', Author);
        SetValue('Web', Web);
        SetValue('Info', Info);
        SetValue('License', License);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfEBU, True));
      with Subtitles.FormatProperties^.EBU do
      begin
        SetValue('DiskFormatCode', DiskFormatCode);
        SetValue('CodePageNumber', CodePageNumber);
        SetValue('DisplayStandardCode', DisplayStandardCode);
        SetValue('CharCodeTableNumber', CharCodeTableNumber);
        SetValue('LanguageCode', LanguageCode);
        SetValue('CountryOrigin', CountryOrigin);
        SetValue('MaxNumberDisplayableChars', MaxNumberDisplayableChars);
        SetValue('MaxNumberDisplayableRows', MaxNumberDisplayableRows);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfAdvancedSubStationAlpha, True));
      with Subtitles.FormatProperties^.SSA do
      begin
        SetValue('DefaultStyleSettings', DefaultStyleSettings);
      end;
      CloseKey;
      //
      OpenKey('TimedText');
      with Subtitles.FormatProperties^.TimedText do
      begin
        SetValue('Language', Language);
      end;
      CloseKey;
      //
      OpenKey('iTunesTimedText');
      with Subtitles.FormatProperties^.ITunesTimedText do
      begin
        SetValue('Language', Language);
      end;
      CloseKey;
      //
      OpenKey(FormatToName(sfWebVTT, True));
      with Subtitles.FormatProperties^.WebVTT do
      begin
        SetValue('WriteCueIdentifiers', WriteCueIdentifiers);
        SetValue('VoiceColors', VoiceColors);
        SetValue('UseXTIMESTAMP', UseXTIMESTAMP);
        SetValue('MPEGTS', MPEGTS);
        SetValue('LOCAL', LOCAL);
      end;
      CloseKey;
      //
    CloseKey;
    //
    SafeFlush;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

function LoadFormSettings(const AForm: TForm): String;
var
  ws: TWindowState;
  x, y, w, h: Integer;
begin
  if not FileExists(SettingsFileName) then Exit;

  with TXMLConfig.Create(NIL) do
  try
    FileName := SettingsFileName;
    with AForm do
    begin
      OpenKey(Name);
      ws := TWindowState(GetValue('State', Integer(WindowState)));
      if ws = wsNormal then
      begin
        x := GetValue('X', Left);
        y := GetValue('Y', Top);
        w := GetValue('W', Width);
        h := GetValue('H', Height);
        // a window that can't be resized keeps the size of its design (already
        // scaled to the DPI): the saved one could be of another scaling or of
        // an older layout, and cut the controls without a way to fix it (#536)
        if BorderStyle in [bsNone, bsSingle, bsDialog, bsToolWindow] then
        begin
          w := Width;
          h := Height;
        end;
        // the position of a monitor that is no longer there: the default one
        if Screen.MonitorFromRect(Rect(x, y, x + w, y + h), mdNull) = NIL then
        begin
          x := Left;
          y := Top;
        end;
        SetBounds(x, y, w, h);
      end
      else
        AForm.WindowState := ws;

      Result := GetValue('Extra', '');
      CloseKey;
    end;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure SaveFormSettings(const AForm: TForm; const AExtra: String = '');
begin
  with TXMLConfig.Create(NIL) do
  try
    FileName := SettingsFileName;
    RootName := RootCfg;
    with AForm do
    begin
      OpenKey(Name);
      SetValue('X', Left);
      SetValue('Y', Top);
      SetValue('W', Width);
      SetValue('H', Height);
      SetValue('State', Integer(WindowState));
      SetValue('Extra', AExtra);
      CloseKey;
    end;
    SafeFlush;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure LoadActors;
begin
  with frmMain.cboActor do
    if FileExists(ActorsFileName) then
    try
      Items.LoadFromFile(ActorsFileName);
    except
    end;
end;

// -----------------------------------------------------------------------------

procedure SaveActors;
begin
  with frmMain.cboActor do
    if Items.Count > 0 then
    begin
      try
        Items.SaveToFile(ActorsFileName);
      except
      end;
    end
    else if FileExists(ActorsFileName) then
      DeleteFile(ActorsFileName);
end;

// -----------------------------------------------------------------------------

procedure UpdateValuesFromDefaultConvention;
var
  FProfiles: TProfiles;
  i: Integer;
begin
  FProfiles := TProfiles.Create(ConventionsFileName);
  try
    i := FProfiles.FindItemIndex(AppOptions.Conventions.Name);
    if i >= 0 then
      with AppOptions, FProfiles.Items[i]^ do
      begin
        Conventions.RepeatableChars    := RepeatableChars;
        Conventions.ProhibitedChars    := ProhibitedChars;
        Conventions.NewSubtitleMS      := NewSubtitleMS;
        Conventions.MinDuration        := MinDuration;
        Conventions.MinDurationPerWord := MinDurationPerWord;
        Conventions.MaxDuration        := MaxDuration;
        Conventions.MaxLines           := MaxLines;
        Conventions.MinPause           := MinPause;
        Conventions.PauseInFrames      := PauseInFrames;
        Conventions.MaxCPS             := MaxCPS;
        Conventions.WPM                := WPM;
        Conventions.CPL                := CPL;
        Conventions.CPLOneLine         := CPLOneLine;
        Conventions.ShotcutSnapArea    := ShotcutSnapArea;
        Conventions.ShotcutThreshold   := ShotcutThreshold;
        Conventions.ShotcutInCues      := ShotcutInCues;
        Conventions.ShotcutOutCues     := ShotcutOutCues;
        Conventions.Chaining           := Chaining;
        Conventions.DotsOnSplit        := DotsOnSplit;
        Conventions.AddHyphenSpace     := AddHyphenSpace;
      end;
  finally
    FProfiles.Free;
  end;
end;

// -----------------------------------------------------------------------------

{ Languages }

// -----------------------------------------------------------------------------

procedure UpdateCommonActionString;
begin
  with frmMain do
    begin
      actShiftTimeMore.Caption := Format(lngShiftTimeMore, [AppOptions.ShiftTimeMS]);
      actShiftTimeLess.Caption := Format(lngShiftTimeLess, [AppOptions.ShiftTimeMS]);
    end;
end;

// -----------------------------------------------------------------------------

//TODO: Localize: Check if the behaviour is okay
function GetRandomTipString: String;
var
  rndTip: Integer;
begin
  Result := '';
  rndTip := Random(3)+1;
  with frmMain do
    case rndTip of
      1: if (actPreviousSubtitle.ShortCut <> 0) and (actNextSubtitle.ShortCut <> 0) then Result := Format(lngtTip1, [ShortCutToTextEx(actPreviousSubtitle.ShortCut), ShortCutToTextEx(actNextSubtitle.ShortCut)]);
      2: if (actWebReference.ShortCut <> 0) then Result := Format(lngtTip2, [ShortCutToTextEx(actWebReference.ShortCut)]);
      3: if (actUnDockVideo.ShortCut <> 0) then Result := Format(lngtTip3, [ShortCutToTextEx(actUnDockVideo.ShortCut)]);
      4: if (actUnDockWaveform.ShortCut <> 0) then Result := Format(lngtTip4, [ShortCutToTextEx(actUnDockWaveform.ShortCut)]);
    end;
  SetStatusBarText(Result);
end;

// -----------------------------------------------------------------------------

{ Special folders }

// -----------------------------------------------------------------------------

function GetCustomFolderPath(const SubFolder: String): String;
begin
  {$IFDEF DARWIN}
  Result := IncludeTrailingPathDelimiter(ConcatPaths([NSStringToString(NSBundle.mainBundle.bundlePath), 'Contents', SubFolder]));
  {$ELSE}
  Result := IncludeTrailingPathDelimiter(ConcatPaths([ExtractFilePath(ParamStr(0)), SubFolder]));
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// the folder of the user files outside the program folder: GetAppConfigDir
// (%LOCALAPPDATA%\tero\, ~/.config/tero/) with the folder of the channel
// (tero-nightly...); ~/tero/ (or ~/tero-nightly/...) on macOS
function UserConfigDir: String;
begin
  {$IFDEF DARWIN}
  Result := GetUserDir + UserDirName + '/';
  {$ELSE}
  Result := IncludeTrailingPathDelimiter(ConcatPaths([
    ExtractFileDir(ExcludeTrailingPathDelimiter(GetAppConfigDir(False))), UserDirName]));
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// True when Tero runs from an MSIX package (Microsoft Store): its folder
// (C:\Program Files\WindowsApps\...) is read-only, so the user files go to
// UserConfigDir (%LOCALAPPDATA%\tero\) instead of next to tero.exe.
// TERO_PACKAGED=1 does the same without the package (to test it).
{$IFDEF WINDOWS}
var
  PackagedChecked: Boolean = False;
  PackagedValue: Boolean = False;
{$ENDIF}

function IsPackagedApp: Boolean;
{$IFDEF WINDOWS}
type
  TGetCurrentPackageFullName = function(var ALength: UInt32; AName: PWideChar): LongInt; stdcall;
const
  ERROR_INSUFFICIENT_BUFFER = 122; // packaged (APPMODEL_ERROR_NO_PACKAGE = 15700 otherwise)
var
  h: TLibHandle;
  f: TGetCurrentPackageFullName;
  len: UInt32;
{$ENDIF}
begin
  {$IFDEF WINDOWS}
  if not PackagedChecked then
  begin
    PackagedChecked := True;
    PackagedValue := GetEnvironmentVariable('TERO_PACKAGED') = '1';
    if not PackagedValue then
    begin
      // Windows 8 and later, looked up at runtime (Windows 7 doesn't have it)
      h := dynlibs.LoadLibrary('kernel32.dll');
      if h <> NilHandle then
      try
        f := TGetCurrentPackageFullName(dynlibs.GetProcedureAddress(h, 'GetCurrentPackageFullName'));
        len := 0;
        if Assigned(f) then
          PackagedValue := f(len, NIL) = ERROR_INSUFFICIENT_BUFFER;
      finally
        dynlibs.FreeLibrary(h);
      end;
    end;
  end;
  Result := PackagedValue;
  {$ELSE}
  Result := False;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// True when the user files (settings, backups, projects, downloaded tools...)
// go to UserConfigDir (%LOCALAPPDATA%\tero\) and not next to tero.exe: the
// MSIX package and a Tero installed with the installer (unins000.dat next to
// tero.exe). The program folder of an install is only writable by admins
// (Program Files): before, the installer gave Everyone full control over it so
// Tero could write there, and any user could replace tero.exe, unins000.exe,
// the DLLs or the tools, run later by an admin. The portable .zip keeps its
// files next to tero.exe, as before.
{$IFDEF WINDOWS}
var
  OutsideChecked: Boolean = False;
  OutsideValue: Boolean = False;
{$ENDIF}

function UserFilesOutsideApp: Boolean;
{$IFDEF WINDOWS}
var
  sr: TSearchRec;
{$ENDIF}
begin
  {$IFDEF WINDOWS}
  if not OutsideChecked then
  begin
    OutsideChecked := True;
    OutsideValue := IsPackagedApp;
    if not OutsideValue then
    begin
      // unins000.dat, unins001.dat... (Inno Setup)
      OutsideValue := FindFirst(ExtractFilePath(ParamStr(0)) + 'unins???.dat', faAnyFile, sr) = 0;
      FindClose(sr);
    end;
  end;
  Result := OutsideValue;
  {$ELSE}
  Result := False;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function GetCustomUserPath(const AFolder: String): String;
begin
  {$IFDEF DARWIN}
  Result := Format('%s%s/%s/', [GetUserDir, UserDirName, AFolder]);
  {$ELSE}
  if UserFilesOutsideApp then
    Result := IncludeTrailingPathDelimiter(ConcatPaths([UserConfigDir, AFolder]))
  else
    Result := GetCustomFolderPath(AFolder);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function GetCustomFilePath(const FileName: String): String;
begin
  {$IFDEF DARWIN}
  Result := ConcatPaths([NSStringToString(NSBundle.mainBundle.bundlePath), 'Contents', 'Frameworks', FileName]);
  {$ELSE}
  Result := ConcatPaths([ExtractFilePath(ParamStr(0)), FileName]);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// a file of the user (settings, recent files, styles...): ~/tero/ on macOS,
// UserConfigDir in the MSIX package and in an install (see
// UserFilesOutsideApp), next to the executable in the portable zip
function GetUserFilePath(const FileName: String): String;
begin
  {$IFDEF DARWIN}
  Result := GetUserDir + UserDirName + '/' + FileName;
  {$ELSE}
  if UserFilesOutsideApp then
    Result := ConcatPaths([UserConfigDir, FileName])
  else
    Result := GetCustomFilePath(FileName);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function SettingsFileName: String;
begin
  if SettingsResetPending then
    Exit(ConcatPaths([GetTempDir, RootCfg + '-reset.cfg']));
  Result := GetUserFilePath(RootCfg+'.cfg');
end;

// -----------------------------------------------------------------------------

function CurrentWorkFileName: String;
begin
  Result := GetUserFilePath(RootCfg+'.wsf');
end;

// -----------------------------------------------------------------------------

function LanguageFolder: String;
begin
  {$IFDEF DARWIN}
  Result := GetCustomFolderPath('Resources/Languages/');
  {$ELSE}
  Result := GetCustomFolderPath('Languages');
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function DefaultDialect(Language: String; const ReturnFullFileName: Boolean = True): String;
begin
  //English (USA) is default
  Result := 'en_US';
  if Language.StartsWith('es_') then Result := 'es_UY';
  //Other dialects might be added here

  if ReturnFullFileName then
    //Result := ConcatPaths([LanguageFolder, AppNameD, Result, '.po']);
    Result := LanguageFolder + AppNameD + Result + '.po';
end;

// -----------------------------------------------------------------------------

function LanguageFileName(Default: Boolean = False): String;
var
  LanguageFile: String;
  LangID: String;
begin
  Result := ''; //If no language is present, no localization will be loaded

  if Default then
    LangID := GetOSLanguage(False)
  else
    LangID := AppOptions.GUILanguage;

  LanguageFile := LanguageFolder + AppNameD + LangID + '.po';
  if FileExists(LanguageFile) then Exit(LanguageFile);

  LanguageFile := DefaultDialect(LangID);
  if FileExists(LanguageFile) then Exit(LanguageFile);

  LanguageFile := DefaultDialect('');
  if FileExists(LanguageFile) then Exit(LanguageFile);
end;

// -----------------------------------------------------------------------------

function LanguageIDFromFileName(const AFileName: String): String;
begin
  Result := Copy(ExtractFileNameOnly(AFileName), AppNameD.Length+1);
end;

// -----------------------------------------------------------------------------

function ShortCutFolder: String;
begin
  {$IFDEF DARWIN}
  Result := GetCustomFolderPath('Resources/Shortcuts/');
  {$ELSE}
  Result := GetCustomFolderPath('Shortcuts');
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// the presets saved by the user: in macOS (and the MSIX package of Windows)
// in the user folder, not inside the app (it breaks its signature, it can be read-only in /Applications and it's
// lost with each update); the ones of the app are the defaults
function ShortCutUserFolder: String;
begin
  // the same as ShortCutFolder on Windows/Linux, except in the MSIX package
  Result := GetCustomUserPath('Shortcuts');
end;

// -----------------------------------------------------------------------------

// the file of a preset (name.key): the user's one, otherwise the app's one
function ShortCutPresetFile(const APreset: String): String;
begin
  Result := ConcatPaths([ShortCutUserFolder, APreset]);
  if not FileExists(Result) then
    Result := ConcatPaths([ShortCutFolder, APreset]);
end;

// -----------------------------------------------------------------------------

function ShortCutFileName: String;
begin
  Result := ShortCutPresetFile(AppOptions.ShortCutPreset);
end;

// -----------------------------------------------------------------------------

function OCRFolder: String;
begin
  {$IFDEF DARWIN}
  Result := GetCustomFolderPath('Resources/OCR/');
  {$ELSE}
  Result := GetCustomFolderPath('OCR');
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function IconsFolder: String;
begin
  {$IFDEF DARWIN}
  Result := GetCustomFolderPath('Resources/Icons/');
  {$ELSE}
  Result := GetCustomFolderPath('Icons');
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function ExtensionsFolder: String;
begin
  {$IFDEF DARWIN}
  Result := GetCustomFolderPath('Resources/Extensions/');
  {$ELSE}
  Result := GetCustomFolderPath('Extensions');
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function WaveformsFolder: String;
begin
  Result := GetCustomUserPath('Waveforms');
end;

// -----------------------------------------------------------------------------

function ShotChangesFolder: String;
begin
  Result := GetCustomUserPath('ShotChanges');
end;

// -----------------------------------------------------------------------------

// the shot changes file of a media file (or url: "watch?v=..."), without the
// characters not allowed in a file name
function OnlineMediaFileName(const AURL, AExt: String): String;
const
  Invalid: array[0..12] of Char = ('\', '/', ':', '*', '?', '"', '<', '>', '|', '&', '=', '%', '#');
var
  c: Char;
begin
  // a valid file name (without path) for an url, e.g. www.youtube.com_watch_v_xxxx.peak
  Result := AURL;
  if Result.ToLower.StartsWith('https://') then
    Delete(Result, 1, 8)
  else if Result.ToLower.StartsWith('http://') then
    Delete(Result, 1, 7);

  for c in Invalid do
    Result := StringReplace(Result, c, '_', [rfReplaceAll]);

  if Length(Result) > 100 then
    SetLength(Result, 100);

  Result := Result + AExt;
end;

// -----------------------------------------------------------------------------

function ShotChangesFileName(const AMediaFileName, AExt: String): String;
const
  Invalid: array[0..8] of Char = ('\', '/', ':', '*', '?', '"', '<', '>', '|');
var
  s: String;
  c: Char;
begin
  s := ChangeFileExt(ExtractFileName(AMediaFileName), AExt);
  for c in Invalid do
    s := StringReplace(s, c, '_', [rfReplaceAll]);
  Result := ConcatPaths([ShotChangesFolder, s]);
end;

// -----------------------------------------------------------------------------

function ScreenshotsFolder: String;
begin
  Result := GetCustomUserPath('Screenshots');
end;

// -----------------------------------------------------------------------------

function MRUFileName: String;
begin
  Result := GetUserFilePath(RootCfg+'.mru');
end;

// -----------------------------------------------------------------------------

var
  ConventionsMerged: Boolean = False;

function ConventionsFileName: String;
var
  AppFile: String;
begin
  // the user's copy: the one of the app has the default profiles and it is
  // replaced when updating it, the added, updated or removed profiles were
  // lost (macOS: inside the bundle, read-only/translocated app; Windows: the
  // installer and the .zip of the nightly builds overwrite tero.cfs of the
  // program folder; Linux: /usr/share is read-only).
  // The first time, it is made from the one of the app.
  {$IFDEF DARWIN}
  Result  := GetUserDir + UserDirName+'/'+RootCfg+'.cfs';
  AppFile := GetCustomFolderPath('Resources') + RootCfg+'.cfs';
  {$ELSE}
  // %LOCALAPPDATA%\tero\ (Windows), ~/.config/tero/ (Linux)
  Result  := ConcatPaths([UserConfigDir, RootCfg+'.cfs']);
  AppFile := GetCustomFilePath(RootCfg+'.cfs');
  {$ENDIF}
  if not FileExists(Result) then
  begin
    // the folder also without the file of the app (to save the profiles)
    ForceDirectories(ExtractFileDir(Result));
    if FileExists(AppFile) and not CopyFile(AppFile, Result) then
      Result := AppFile
    else if FileExists(AppFile) then
      // the profiles of the app of this version (see MergeDefaultProfiles)
      CopyFile(AppFile, Result + '.default');
  end
  else if not ConventionsMerged then
    // the new/corrected profiles of an updated Tero (once per session):
    // before, the user's copy never got them
    MergeDefaultProfiles(Result, AppFile, Result + '.default');
  ConventionsMerged := True;
end;

// -----------------------------------------------------------------------------

function StylesFileName: String;
begin
  Result := GetUserFilePath(RootCfg+'.sts');
end;

// -----------------------------------------------------------------------------

function ActorsFileName: String;
begin
  Result := GetUserFilePath(RootCfg+'.act');
end;

// -----------------------------------------------------------------------------

function NamesFileName: String;
begin
  // names, places, acronyms... written as they must be kept, one per line
  // (convert case, smart)
  Result := GetUserFilePath(RootCfg+'.nam');
end;

// -----------------------------------------------------------------------------

function HunspellFileName: String;
begin
  Result := GetCustomFilePath(HunspellInstance.GetCorrectLibrayFileName);
end;

// -----------------------------------------------------------------------------

function libMPVFileName(const AFullRoot: Boolean = True): String;
{$IFNDEF LINUX}
var
  i: Byte;
{$ENDIF LINUX}
begin
  {$IFDEF LINUX}
  Result := GetInstallFolder(LIBMPV_DLL_NAME + '.so');
  {$ELSE}
  for i := Low(LIBMPV_DLL_VER) to High(LIBMPV_DLL_VER) do
  begin
    {$IFDEF WINDOWS}
    Result := ConcatPaths([libmpvFolder, LIBMPV_DLL_NAME + LIBMPV_DLL_VER[i] + '.dll']);
    {$ELSE}
    Result := ConcatPaths([libmpvFolder, LIBMPV_DLL_NAME + LIBMPV_DLL_VER[i] + '.dylib']);
    {$ENDIF WINDOWS}

    if FileExists(Result) then
      Break;
  end;
  {$ENDIF LINUX}

  if not AFullRoot then
    Result := ExtractFileName(Result);
end;

// -----------------------------------------------------------------------------

function YTDLPFileName(const AFullRoot: Boolean = True): String;
begin
  if AFullRoot then
    Result := Tools.YTDLP
  else
    Result := ExtractFileName(Tools.YTDLP);
end;

// -----------------------------------------------------------------------------

function ffmpegFileName: String;
begin
  Result := Tools.FFmpeg;
end;

// -----------------------------------------------------------------------------

function SceneDetectFileName: String;
begin
  Result := Tools.PySceneDetect;
end;

// -----------------------------------------------------------------------------

// Windows: the official build downloaded to our folder (the first place
// FindSceneDetect looks); macOS/Linux: it's a Python package, how to install
// it (pipx) and found next time it's asked for
{$IFDEF WINDOWS}
// the Windows zip of the latest PySceneDetect release (...-win64.zip)
function LatestSceneDetectURL: String;
var
  Json: String;
begin
  Result := URL_SCENEDETECT;
  if DownloadToString(URL_SCENEDETECT_API, Json) then
    with TRegExpr.Create do
    try
      Expression := '"browser_download_url"\s*:\s*"(https://[^"]+-win64\.zip)"';
      if Exec(Json) then Result := Match[1];
    finally
      Free;
    end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF UNIX}
// pipx (Homebrew, apt...): an app opened from Finder or a .desktop gets a
// short PATH, so the usual folders first
function FindPipx: String;
var
  Dir: String;
begin
  for Dir in TStringArray.Create(ConcatPaths([GetUserDir, '.local', 'bin']),
    '/opt/homebrew/bin', '/usr/local/bin', '/usr/bin') do
    if FileExists(ConcatPaths([Dir, 'pipx'])) then
      Exit(ConcatPaths([Dir, 'pipx']));
  Result := ExeSearch('pipx', GetEnvironmentVariable('PATH'));
  if (Result <> '') and not FileExists(Result) then Result := '';
end;
{$ENDIF}

// -----------------------------------------------------------------------------

// installs PySceneDetect, or updates it, always to its latest version.
// Windows: the zip of the latest release in our folder; macOS/Linux: with pipx
// (pipx install/upgrade, it goes to ~/.local/bin), without it AOutput says how
function UpdateSceneDetect(out AOutput: String): Boolean;
var
  {$IFDEF WINDOWS}
  Dir: String;
  {$ELSE}
  Pipx: String;
  sl: TStringList;
  ok: Boolean;
  {$ENDIF}
begin
  AOutput := '';
  {$IFDEF WINDOWS}
  Dir := GetCustomUserPath('PySceneDetect');
  ForceDirectories(Dir);
  // the zip is extracted over the files of the previous version
  ShowDownloadDialog(LatestSceneDetectURL, ConcatPaths([Dir, 'scenedetect.zip']));
  if FileExists(ConcatPaths([Dir, SCENEDETECT_EXE])) then
    Tools.PySceneDetect := ConcatPaths([Dir, SCENEDETECT_EXE]);
  {$ELSE}
  Pipx := FindPipx;
  if Pipx = '' then
  begin
    AOutput := lngSceneDetectInstallInfo;
    Tools.PySceneDetect := FindSceneDetect;
    Exit(False);
  end;
  sl := NIL;
  try
    // upgrade only works with a scenedetect installed by pipx
    ok := (FindSceneDetect <> '') and ExecuteAppLoop(Pipx, ['upgrade', 'scenedetect'], sl);
    if not ok then
    begin
      FreeAndNil(sl);
      ok := ExecuteAppLoop(Pipx, ['install', '--force', 'scenedetect[opencv]'], sl);
    end;
    if Assigned(sl) then AOutput := Trim(sl.Text);
  finally
    sl.Free;
  end;
  Tools.PySceneDetect := FindSceneDetect;
  if not ok then Exit(False);
  {$ENDIF}
  Result := FileExists(Tools.PySceneDetect);
  if Result and (AOutput = '') then AOutput := lngSuccess;
end;

// -----------------------------------------------------------------------------

// "PySceneDetect (install)..." of the shot changes window
function InstallSceneDetect: Boolean;
var
  s: String;
begin
  Result := False;
  {$IFDEF UNIX}
  if FindPipx = '' then
  begin
    ShowMessageDialog(lngSceneDetectInstallInfo);
    // maybe installed meanwhile
    Tools.PySceneDetect := FindSceneDetect;
    Exit(FileExists(Tools.PySceneDetect));
  end;
  {$ENDIF}
  if CustomQuestionDialog(lngAskDownloadSceneDetect, lngSceneDetectOptional, [dbYes, dbNo]) <> mrYes then Exit;
  Screen.Cursor := crHourGlass;
  try
    Result := UpdateSceneDetect(s);
  finally
    Screen.Cursor := crDefault;
  end;
  if not Result then
    ShowErrorMessageDialog(iff(s = '', lngFailed, s), '', False, False);
end;

// -----------------------------------------------------------------------------

// where PySceneDetect is usually installed: our folder, the official Windows
// installer, pip/pipx (~/.local/bin), Homebrew and python.org on macOS, and
// last the PATH (an app opened from Finder or a .desktop gets a short one)
function FindSceneDetect: String;

  function Check(const ADir: String; out AFileName: String): Boolean;
  begin
    AFileName := '';
    if ADir = '' then Exit(False);
    AFileName := ConcatPaths([ADir, SCENEDETECT_EXE]);
    Result := FileExists(AFileName);
  end;

begin
  if Check(GetCustomUserPath('PySceneDetect'), Result) then Exit;
  {$IFDEF WINDOWS}
  if Check(ConcatPaths([GetEnvironmentVariable('ProgramFiles'), 'PySceneDetect']), Result) then Exit;
  if Check(ConcatPaths([GetEnvironmentVariable('ProgramW6432'), 'PySceneDetect']), Result) then Exit;
  if Check(ConcatPaths([GetEnvironmentVariable('ProgramFiles(x86)'), 'PySceneDetect']), Result) then Exit;
  if Check(ConcatPaths([GetEnvironmentVariable('LOCALAPPDATA'), 'Programs', 'PySceneDetect']), Result) then Exit;
  {$ELSE}
  Result := GetInstallFolder(SCENEDETECT_EXE);
  if Result <> '' then Exit;
  if Check(ConcatPaths([GetUserDir, '.local', 'bin']), Result) then Exit;
  {$IFDEF DARWIN}
  if Check('/opt/homebrew/bin', Result) then Exit;
  if Check('/Library/Frameworks/Python.framework/Versions/Current/bin', Result) then Exit;
  {$ENDIF}
  {$ENDIF}
  Result := ExeSearch(SCENEDETECT_EXE, GetEnvironmentVariable('PATH'));
  if (Result <> '') and not FileExists(Result) then Result := '';
end;

// -----------------------------------------------------------------------------

function LogMPVFileName: String;
begin
  Result := GetUserFilePath(RootCfg+'_mpv.log');
end;

// -----------------------------------------------------------------------------

function MPVTempSubFileName: String;
begin
  Result := ConcatPaths([GetTempDir, '_tssubtmp.ass']);
end;

// -----------------------------------------------------------------------------

function WebPreviewTempFileName: String;
begin
  Result := ConcatPaths([GetTempDir, '_tswebprevtmp.html']);
end;

// -----------------------------------------------------------------------------

function DictionariesFolder: String;
{$IFDEF DARWIN}
const
  // dictionaries installed by the macOS .pkg (optional, outside the signed bundle)
  SharedDictionaries = '/Library/Application Support/Tero Subtitler/Dictionaries/';
var
  SR: TSearchRec;
{$ENDIF}
begin
  {$IFDEF DARWIN}
  if FindFirst(SharedDictionaries + '*.dic', faAnyFile, SR) = 0 then
  begin
    FindClose(SR);
    Exit(SharedDictionaries);
  end;
  Result := GetCustomFolderPath('Resources/Dictionaries/');
  {$ELSE}
  Result := GetCustomFolderPath('Dictionaries');
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// the dictionaries added by the user (Add dictionary...): always writable,
// not replaced when updating and without admin rights (the app folder can be
// read-only: Program Files, /usr, the signed bundle of macOS)
function UserDictionariesFolder: String;
begin
  {$IFDEF DARWIN}
  Result := GetCustomUserPath('Dictionaries');
  {$ELSE}
  // %LOCALAPPDATA%\tero\Dictionaries\ (Windows), ~/.config/tero/Dictionaries/ (Linux)
  Result := IncludeTrailingPathDelimiter(ConcatPaths([UserConfigDir, 'Dictionaries']));
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// where the dictionaries are looked for, the first one wins (a dictionary
// added by the user replaces the one of the app with the same name)
function DictionaryFolders: TStringArray;
{$IFDEF DARWIN}
const
  SharedDictionaries = '/Library/Application Support/Tero Subtitler/Dictionaries/';
{$ENDIF}
begin
  {$IFDEF DARWIN}
  // the ones of the .pkg and the ones of the bundle (.zip), both: before,
  // the ones of the bundle were ignored when the .pkg installed any
  Result := [UserDictionariesFolder, SharedDictionaries, GetCustomFolderPath('Resources/Dictionaries/')];
  {$ELSE}
  Result := [UserDictionariesFolder, GetCustomFolderPath('Dictionaries')];
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// the .dic/.aff of a dictionary (name without extension) in the first folder
// that has both, the one of the app if none
function DictionaryFileName(const AName, AExt: String): String;
var
  Dir: String;
begin
  for Dir in DictionaryFolders do
    if FileExists(Dir + AName + '.dic') and FileExists(Dir + AName + '.aff') then
      Exit(Dir + AName + AExt);
  Result := DictionariesFolder + AName + AExt;
end;

// -----------------------------------------------------------------------------

function LoadHunspellDictionary(const AName: String): Boolean;
begin
  Result := HunspellInstance.LoadDictionary(DictionaryFileName(AName, '.aff'), DictionaryFileName(AName, '.dic'));
end;

// -----------------------------------------------------------------------------

// copies the .dic files with their .aff found in AFileName (a .dic, or a .oxt
// or .zip: LibreOffice/OpenOffice extensions and dictionary packs) to the
// user folder; AName is the first one copied
function AddDictionaries(const AFileName: String; out AName: String): Integer;
var
  Src, Tmp, Dir: String;
  Files: TStringList;
  i: Integer;

  function CopyPair(const ADic: String): Boolean;
  var
    b: String;
  begin
    Result := False;
    b := ChangeFileExt(ADic, '');
    if not FileExists(b + '.aff') then Exit;
    if not CopyFile(ADic, Dir + ExtractFileName(b) + '.dic') then Exit;
    if not CopyFile(b + '.aff', Dir + ExtractFileName(b) + '.aff') then Exit;
    if AName = '' then AName := ExtractFileName(b);
    Result := True;
  end;

begin
  Result := 0;
  AName  := '';
  Dir    := UserDictionariesFolder;
  if not ForceDirectories(Dir) then Exit;

  Src := LowerCase(ExtractFileExt(AFileName));
  if Src = '.dic' then
  begin
    if CopyPair(AFileName) then Result := 1;
  end
  else if (Src = '.oxt') or (Src = '.zip') then
  begin
    Tmp := ConcatPaths([GetTempDir, 'tero-dic-' + IntToStr(GetTickCount64)]);
    Files := NIL;
    try
      ForceDirectories(Tmp);
      with TUnZipper.Create do
      try
        FileName   := AFileName;
        OutputPath := Tmp;
        try
          Examine;
          UnZipAllFiles;
        except
        end;
      finally
        Free;
      end;
      // hyphenation (hyph_*) and thesaurus (th_*) files of the .oxt aren't dictionaries
      Files := FindAllFiles(Tmp, '*.dic', True);
      for i := 0 to Files.Count-1 do
        if (Pos('hyph_', LowerCase(ExtractFileName(Files[i]))) <> 1) and
           (Pos('th_', LowerCase(ExtractFileName(Files[i]))) <> 1) and
           CopyPair(Files[i]) then
          Inc(Result);
    finally
      Files.Free;
      DeleteDirectory(Tmp, False);
    end;
  end;
end;

// -----------------------------------------------------------------------------

function AddDictionaryWithDialog(out AName: String): Boolean;
begin
  Result := False;
  AName  := '';
  with TOpenDialog.Create(NIL) do
  try
    Title   := lngAddDictionary;
    Filter  := lngDictionaryFiles + ' (*.dic;*.oxt;*.zip)|*.dic;*.oxt;*.zip';
    Options := Options + [ofPathMustExist, ofFileMustExist];
    if Execute then
    begin
      Result := AddDictionaries(FileName, AName) > 0;
      if not Result then
        ShowErrorMessageDialog(lngNoDictionaryFound);
    end;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

function BackupFolder: String;
begin
  Result := GetCustomUserPath('Backup');
end;

// -----------------------------------------------------------------------------

function ProjectsFolder: String;
begin
  Result := GetCustomUserPath('Projects');
end;

// -----------------------------------------------------------------------------

function CustomFormatFolder: String;
begin
  {$IFDEF DARWIN}
  Result := GetCustomFolderPath('Resources/CustomFormat/');
  {$ELSE}
  Result := GetCustomFolderPath('CustomFormat');
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function TranslationMemoryFolder: String;
begin
  Result := GetCustomUserPath('TM');
end;

// -----------------------------------------------------------------------------

function TerminologyFolder: String;
begin
  Result := GetCustomUserPath('Terminology');
end;

// -----------------------------------------------------------------------------

function WhisperFolder: String;
begin
  Result := GetCustomUserPath('Whisper');
end;

// -----------------------------------------------------------------------------

// whisper.cpp and faster-whisper with their libraries, each one in its own
// folder: before they were extracted together in the Whisper folder, it was
// hard to know which library was of which engine (e.g. to replace one)

function WhisperCPPFolder: String;
begin
  Result := IncludeTrailingPathDelimiter(ConcatPaths([WhisperFolder, 'whisper.cpp']));
end;

// -----------------------------------------------------------------------------

function FasterWhisperFolder: String;
begin
  Result := IncludeTrailingPathDelimiter(ConcatPaths([WhisperFolder, 'faster-whisper']));
end;

// -----------------------------------------------------------------------------

// moves the files (and folders) of the Whisper folder that match AMasks to
// ADest, all or nothing: if one can't be moved, the ones moved go back and the
// old install keeps working as before
function MoveWhisperFiles(const AMasks: array of String; const ADest: String): Boolean;
var
  root : String;
  names: TStringList;
  sr   : TSearchRec;
  i, x : Integer;
begin
  Result := False;
  root := IncludeTrailingPathDelimiter(WhisperFolder);
  names := TStringList.Create;
  try
    // first the names, renaming while FindNext is listing isn't safe
    for i := 0 to High(AMasks) do
      if SysUtils.FindFirst(root + AMasks[i], faAnyFile or faDirectory, sr) = 0 then
      try
        repeat
          if (sr.Name <> '.') and (sr.Name <> '..') and (names.IndexOf(sr.Name) < 0) then
            names.Add(sr.Name);
        until SysUtils.FindNext(sr) <> 0;
      finally
        SysUtils.FindClose(sr);
      end;

    if (names.Count = 0) or not ForceDirectories(ADest) then Exit;

    for i := 0 to names.Count-1 do
      if not RenameFile(root + names[i], ADest + names[i]) then
      begin
        for x := i-1 downto 0 do
          RenameFile(ADest + names[x], root + names[x]);
        Exit;
      end;

    Result := True;
  finally
    names.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure MigrateWhisperFolders;
const
  // what the zips of UW_WhisperCPP/UW_FasterWhisper (and the older downloads)
  // extracted in the Whisper folder
  {$IFDEF WINDOWS}
  CPP_FILES : array[0..5] of String = ('whisper-cli.exe', 'main.exe', 'whisper.dll', 'ggml*.dll', 'SDL2.dll', 'LICENSE.txt');
  FW_FILES  : array[0..7] of String = ('whisper-faster.exe', '_internal', 'openvino', 'cublas*.dll', 'cudnn*.dll', 'cudart*.dll', 'nvblas*.dll', 'zlibwapi.dll');
  {$ELSE}
  CPP_FILES : array[0..5] of String = ('whisper-cli', 'main', 'libwhisper*', 'libggml*', 'libc++*.dylib', 'LICENSE.txt');
  FW_FILES  : array[0..2] of String = ('whisper-faster', '_internal', 'openvino');
  {$ENDIF}
var
  root, ext: String;

  function InFolder(const AFileName, AFolder: String): Boolean;
  begin
    Result := (AFileName <> '') and SameFileName(ExpandFileName(ExtractFilePath(AFileName)), ExpandFileName(IncludeTrailingPathDelimiter(AFolder)));
  end;

begin
  root := IncludeTrailingPathDelimiter(WhisperFolder);
  if not DirectoryExists(root) then Exit;
  ext := ExtractFileExt(WHISPER_EXE);

  // whisper.cpp (whisper-cli, or main in older downloads)
  if (FileExists(root + WHISPER_EXE) or FileExists(root + 'main' + ext)) and
    not FileExists(ResolveWhisperCPP(WhisperCPPFolder + WHISPER_EXE)) and
    MoveWhisperFiles(CPP_FILES, WhisperCPPFolder) and InFolder(Tools.WhisperCPP, root) and
    FileExists(ResolveWhisperCPP(WhisperCPPFolder + ExtractFileName(Tools.WhisperCPP))) then
      Tools.WhisperCPP := ResolveWhisperCPP(WhisperCPPFolder + ExtractFileName(Tools.WhisperCPP));

  // the new folder is the default, an old install that couldn't be moved
  if InFolder(Tools.WhisperCPP, WhisperCPPFolder) and not FileExists(Tools.WhisperCPP) and
    (FileExists(root + WHISPER_EXE) or FileExists(root + 'main' + ext)) then
      Tools.WhisperCPP := ResolveWhisperCPP(root + WHISPER_EXE);

  // faster-whisper (+ GPU libraries)
  if FileExists(root + FASTERWHISPER_EXE) and
    not FileExists(FasterWhisperFolder + FASTERWHISPER_EXE) and
    MoveWhisperFiles(FW_FILES, FasterWhisperFolder) and InFolder(Tools.FasterWhisper, root) and
    FileExists(FasterWhisperFolder + ExtractFileName(Tools.FasterWhisper)) then
      Tools.FasterWhisper := FasterWhisperFolder + ExtractFileName(Tools.FasterWhisper);

  if InFolder(Tools.FasterWhisper, FasterWhisperFolder) and not FileExists(Tools.FasterWhisper) and
    FileExists(root + FASTERWHISPER_EXE) then
      Tools.FasterWhisper := root + FASTERWHISPER_EXE;
end;

// -----------------------------------------------------------------------------

function ResolveWhisperCPP(const AFileName: String): String;
var
  dir, ext, cli, main: String;
begin
  // whisper.cpp renamed main to whisper-cli (1.7.4), main is only a stub that
  // does nothing since then. Use whisper-cli when it's there (settings saved
  // with main), or main when whisper-cli isn't (older downloads)
  Result := AFileName;
  if AFileName = '' then Exit;
  dir  := ExtractFilePath(AFileName);
  ext  := ExtractFileExt(AFileName);
  cli  := dir + 'whisper-cli' + ext;
  main := dir + 'main' + ext;

  if SameText(ExtractFileName(AFileName), 'main' + ext) and FileExists(cli) then
    Result := cli
  else if not FileExists(AFileName) and SameText(ExtractFileName(AFileName), 'whisper-cli' + ext) and FileExists(main) then
    Result := main;
end;

// -----------------------------------------------------------------------------

function WhisperFileName: String;
begin
  Result := Tools.WhisperCPP;
end;

// -----------------------------------------------------------------------------

function WhisperModelsFolder: String;
begin
  Result := IncludeTrailingPathDelimiter(ConcatPaths([WhisperFolder, 'Models']));
end;

// -----------------------------------------------------------------------------

function WhisperTranscriptionsFolder: String;
begin
  Result := IncludeTrailingPathDelimiter(ConcatPaths([WhisperFolder, 'Transcriptions']));
end;

// -----------------------------------------------------------------------------

function TessDataFolder: String;
var
  s: String;
begin
  // The tessdata folder next to the executable is only used when we can write
  // there (Windows installer folder, our own build). System installs (Homebrew,
  // MacPorts, apt, Program Files) don't keep it there or don't let us write, and
  // with no Tesseract configured the old code returned the relative "tessdata",
  // so the downloaded languages ended up nowhere. The user folder always works,
  // and it's passed to tesseract with --tessdata-dir.
  if Tools.Tesseract <> '' then
  begin
    s := ConcatPaths([ExtractFileDir(Tools.Tesseract), 'tessdata']);
    if DirectoryExists(s) and DirectoryIsWritable(s) then
      Exit(s);
  end;

  Result := ExcludeTrailingPathDelimiter(GetCustomUserPath('tessdata'));
  // on Windows that's the Tero folder; if it was installed somewhere we can't
  // write (an old installer, a copy in Program Files...), use the user profile
  if not (ForceDirectories(Result) and DirectoryIsWritable(Result)) then
    Result := ConcatPaths([UserConfigDir, 'tessdata']);
end;

// -----------------------------------------------------------------------------

function FindTesseract: String;
{$IFDEF WINDOWS}
var
  dirs: array[0..2] of String;
  i: Integer;
{$ENDIF}
begin
  // our own copy first (portable / downloaded by Tero)
  Result := ConcatPaths([GetCustomUserPath('Tesseract'), TESSERACT_EXE]);
  if FileExists(Result) then Exit;

  {$IFDEF WINDOWS}
  // UB Mannheim installer, for all users or only for the current one
  dirs[0] := GetEnvironmentVariable('ProgramFiles');
  dirs[1] := GetEnvironmentVariable('ProgramFiles(x86)');
  dirs[2] := ConcatPaths([GetEnvironmentVariable('LOCALAPPDATA'), 'Programs']);
  for i := 0 to High(dirs) do
    if dirs[i] <> '' then
    begin
      Result := ConcatPaths([dirs[i], 'Tesseract-OCR', TESSERACT_EXE]);
      if FileExists(Result) then Exit;
    end;
  Result := '';
  {$ELSE}
  // Homebrew (Intel and Apple Silicon), MacPorts, apt...
  Result := GetInstallFolder(TESSERACT_EXE);
  if not FileExists(Result) then Result := '';
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function DownloadTesseract: Boolean;
var
  folder, exe, oldData, newData: String;
  files: TStringList;
  i: Integer;
begin
  // UW_Tesseract: a single static executable that also runs on old systems
  // (macOS 10.11+ Intel, Windows 7, glibc 2.17), see github.com/URUWorks/UW_Tesseract
  folder := GetCustomUserPath('Tesseract');
  exe := ConcatPaths([folder, TESSERACT_EXE]);
  oldData := TessDataFolder;
  ForceDirectories(folder);
  {$IFDEF DARWIN}
  ShowDownloadDialog(StringReplace(URL_TESSERACT, '%cpu', GetCPUArchitectureString, []), ConcatPaths([folder, 'tesseract.zip']));
  {$ELSE}
  ShowDownloadDialog(URL_TESSERACT, ConcatPaths([folder, 'tesseract.zip']));
  {$ENDIF}
  Result := FileExists(exe);
  if not Result then Exit;

  MakeFileExecutable(exe);
  Tools.Tesseract := exe;

  // the languages already downloaded stay available with the new tessdata folder
  newData := TessDataFolder;
  if (oldData <> newData) and DirectoryExists(oldData) then
  begin
    ForceDirectories(newData);
    files := FindAllFiles(oldData, '*.traineddata', False);
    try
      for i := 0 to files.Count-1 do
        if not FileExists(ConcatPaths([newData, ExtractFileName(files[i])])) then
          CopyFile(files[i], ConcatPaths([newData, ExtractFileName(files[i])]));
    finally
      files.Free;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function libmpvFolder: String;
{$IFDEF WINDOWS}
var
  i: Integer;
{$ENDIF}
begin
  {$IFDEF DARWIN}
  Result := GetCustomFolderPath('Frameworks');
  //Result := '/usr/local/lib/';
  {$ELSE}
  Result := GetCustomFolderPath('');
  {$IFDEF WINDOWS}
  // the one of the installer, next to tero.exe; if it isn't there, the one
  // downloaded by the Wizard, in the user folder (the program folder of an
  // install is read-only)
  if UserFilesOutsideApp then
  begin
    for i := Low(LIBMPV_DLL_VER) to High(LIBMPV_DLL_VER) do
      if FileExists(ConcatPaths([Result, LIBMPV_DLL_NAME + LIBMPV_DLL_VER[i] + '.dll'])) then
        Exit;
    Result := GetCustomUserPath('libmpv');
  end;
  {$ENDIF}
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function YTDLPFolder: String;
begin
  {$IFDEF UNIX}
  // DefaultValues looks for it there
  Result := GetCustomUserPath('ytdlp');
  {$ELSE}
  // next to tero.exe (portable), or in the user folder in the MSIX package
  // and in an install (read-only program folder)
  if UserFilesOutsideApp then
    Result := GetCustomUserPath('ytdlp')
  else
    Result := libmpvFolder;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure MakeFileExecutable(const AFileName: String);
{$IFDEF DARWIN}
var
  sl: TStringList;
{$ENDIF}
begin
  {$IFDEF UNIX}
  if not FileExists(AFileName) then Exit;
  FpChmod(AFileName, &755);
  {$IFDEF DARWIN}
  // Gatekeeper may block a quarantined executable
  sl := NIL;
  try
    ExecuteAppLoop('/usr/bin/xattr', ['-d', 'com.apple.quarantine', AFileName], sl);
  finally
    sl.Free;
  end;
  {$ENDIF}
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// Deno, the JavaScript runtime yt-dlp needs for YouTube since 2025.11 (without
// one it gets no formats or only some of them): next to yt-dlp
function DenoFileName: String;
begin
  if YTDLPFileName <> '' then
    Result := ConcatPaths([ExtractFileDir(YTDLPFileName), DENO_EXE])
  else
    Result := ConcatPaths([YTDLPFolder, DENO_EXE]);
  // a yt-dlp of the read-only program folder of an old install (the
  // settings keep its path): Deno goes to the user folder
  if UserFilesOutsideApp and not FileExists(Result) then
    Result := ConcatPaths([YTDLPFolder, DENO_EXE]);
end;

// -----------------------------------------------------------------------------

function DownloadDeno: Boolean;
var
  url: String;
begin
  url := URL_DENO;
  {$IFDEF DARWIN}
  if GetCPUArchitectureString = 'arm64' then
    url := StringReplace(url, '%cpu', 'aarch64', [])
  else
    url := StringReplace(url, '%cpu', 'x86_64', []);
  {$ENDIF}
  ForceDirectories(ExtractFileDir(DenoFileName));
  // the zip has only the executable, extracted next to it
  ShowDownloadDialog(url, ChangeFileExt(DenoFileName, '.zip'));
  Result := FileExists(DenoFileName);
  if Result then
    MakeFileExecutable(DenoFileName);
end;

// -----------------------------------------------------------------------------

// the value of yt-dlp's --js-runtimes, empty without our Deno (yt-dlp then
// looks for one in the PATH)
function YTDLPJSRuntime: String;
begin
  if FileExists(DenoFileName) then
    Result := 'deno:' + DenoFileName
  else
    Result := '';
end;

// -----------------------------------------------------------------------------

// the browser for --cookies-from-browser: the one chosen, or the default one
// of the system ('' if it can't be found or yt-dlp can't take its cookies,
// they aren't used then). '' = none
function YTDLPCookiesBrowser: String;
begin
  if Tools.YTDLP_Cookies = YTDLP_COOKIES_SYSTEM then
    Result := SystemBrowserYTDLPName
  else
    Result := Tools.YTDLP_Cookies;
end;

// -----------------------------------------------------------------------------

// the browsers yt-dlp can take the cookies from, by name (Firefox, Chrome...)
function YTDLPCookieBrowserNames: String;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(YTDLP_COOKIE_BROWSERS) do
  begin
    if Result <> '' then Result := Result + ', ';
    Result := Result + UpperCase(YTDLP_COOKIE_BROWSERS[i][1]) + Copy(YTDLP_COOKIE_BROWSERS[i], 2, MaxInt);
  end;
end;

// -----------------------------------------------------------------------------

// why the default browser of the system can't be used for the cookies: not
// found, or yt-dlp can't take its cookies
function SystemBrowserCookiesWarning: String;
begin
  if SystemBrowserId = '' then
    Result := Format(lngYTDLPSystemBrowserNotFound, [YTDLPCookieBrowserNames])
  else
    Result := Format(lngYTDLPSystemBrowserNotSupported, [SystemBrowserId, YTDLPCookieBrowserNames]);
end;

// -----------------------------------------------------------------------------

// what to add to the yt-dlp error of a url that couldn't be loaded, about the
// browser cookies ('' if it isn't about them)
function YTDLPCookiesErrorHint(const AError: String): String;
var
  s, browser, name: String;
begin
  Result := '';
  if AError = '' then Exit;
  s := LowerCase(AError);
  browser := YTDLPCookiesBrowser;

  // the site asks for a signed in session (age restricted, "not a bot"):
  // yt-dlp says "use --cookies-from-browser or --cookies"
  if Pos('--cookies', s) > 0 then
  begin
    if Tools.YTDLP_Cookies = '' then
      Result := lngYTDLPCookiesHint
    else if browser = '' then // the default browser, it can't be used
      Result := SystemBrowserCookiesWarning + LineEnding + LineEnding + lngYTDLPCookiesChooseHint
    else
      Result := Format(lngYTDLPCookiesSignIn, [UpperCase(browser[1]) + Copy(browser, 2, MaxInt)]);
    Exit;
  end;

  // yt-dlp couldn't read the cookies of the browser: not installed, locked,
  // encrypted (Chrome/Edge on Windows), no access (Safari on macOS)
  if (browser <> '') and ((Pos('cookie', s) > 0) or (Pos('dpapi', s) > 0) or
    (Pos('not permitted', s) > 0) or (Pos('permission denied', s) > 0)) then
  begin
    name := UpperCase(browser[1]) + Copy(browser, 2, MaxInt);
    {$IFDEF DARWIN}
    if browser = 'safari' then
      Result := lngYTDLPCookiesSafari
    else
    {$ENDIF}
    {$IFDEF WINDOWS}
    if browser <> 'firefox' then // the Chromium based ones
      Result := Format(lngYTDLPCookiesChromiumWindows, [name])
    else
    {$ENDIF}
      Result := Format(lngYTDLPCookiesFailed, [name]);
  end;
end;

// -----------------------------------------------------------------------------

// the options we pass to every yt-dlp run: our Deno and the browser cookies
function YTDLPExtraArgs: TStringArray;
begin
  Result := [];
  if YTDLPJSRuntime <> '' then
    Result := Concat(Result, ['--js-runtimes', YTDLPJSRuntime]);
  if YTDLPCookiesBrowser <> '' then
    Result := Concat(Result, ['--cookies-from-browser', YTDLPCookiesBrowser]);
end;

// -----------------------------------------------------------------------------

// the same for the mpv ytdl_hook (ytdl-raw-options, a key=value list; values
// with ":" or "," quoted with [])
function YTDLPRawOptions: String;
begin
  Result := '';
  if YTDLPJSRuntime <> '' then
    Result := 'js-runtimes=[' + YTDLPJSRuntime + ']';
  if YTDLPCookiesBrowser <> '' then
  begin
    if Result <> '' then Result := Result + ',';
    Result := Result + 'cookies-from-browser=' + YTDLPCookiesBrowser;
  end;
end;

// -----------------------------------------------------------------------------

// FFmpeg in its own folder, for the Setup wizard and Settings > Tools. Not on
// Linux: it comes from the packages of the distro. True if it was downloaded
function DownloadFFmpeg: Boolean;
var
  f: String;
begin
  Result := False;
  if URL_FFMPEG = '' then Exit;
  ForceDirectories(ffmpegFolder);
  f := ConcatPaths([ffmpegFolder, FFMPEG_EXE]);
  // a failed or cancelled download leaves the old one: not a success
  Result := (ShowDownloadDialog(URL_FFMPEG, ConcatPaths([ffmpegFolder, 'ffmpeg.zip'])) = dfCompleted) and FileExists(f);
  if Result then
  begin
    MakeFileExecutable(f);
    Tools.FFmpeg := f;
  end;
end;

// -----------------------------------------------------------------------------

// UW_WhisperCPP, the latest release, in its own folder (installed or updated
// over the one there). True if it's there after the download (#270)
function DownloadWhisperCPP: Boolean;
var
  f: String;
  r: TDownloadResult;
begin
  // its own folder, the libraries of each engine aren't mixed
  ForceDirectories(WhisperCPPFolder);
  {$IFDEF DARWIN}
  r := ShowDownloadDialog(StringReplace(URL_WHISPER, '%cpu', GetCPUArchitectureString, []), ConcatPaths([WhisperCPPFolder, 'whisper.zip']));
  {$ELSE}
  r := ShowDownloadDialog(URL_WHISPER, ConcatPaths([WhisperCPPFolder, 'whisper.zip']));
  {$ENDIF}
  f := ResolveWhisperCPP(ConcatPaths([WhisperCPPFolder, WHISPER_EXE]));
  // a failed or cancelled download leaves the old one: not a success
  Result := (r = dfCompleted) and FileExists(f);
  if Result then
  begin
    MakeFileExecutable(f);
    Tools.WhisperCPP := f;
  end;
end;

// -----------------------------------------------------------------------------

// UW_FasterWhisper, the latest release, in its own folder (installed or
// updated over the one there); on Windows the optional NVIDIA libraries are
// offered. True if it's there after the download (#270)
function DownloadFasterWhisper: Boolean;
var
  f: String;
  r: TDownloadResult;
  {$IFDEF DARWIN}
  cpu: String;
  {$ENDIF}
begin
  {$IFDEF DARWIN}
  // fasterwhisper_macos_x86_64.zip needs macOS 11; before Big Sur, the legacy build (10.11+)
  cpu := GetCPUArchitectureString;
  if (cpu = 'x86_64') and (GetDarwinMajorVersion < 20) then
    cpu := 'legacy_x86_64';
  {$ENDIF}
  // its own folder, the libraries of each engine aren't mixed
  ForceDirectories(FasterWhisperFolder);
  f := ConcatPaths([FasterWhisperFolder, FASTERWHISPER_EXE]);
  {$IFDEF DARWIN}
  r := ShowDownloadDialog(StringReplace(URL_FASTERWHISPER, '%cpu', cpu, []), ConcatPaths([FasterWhisperFolder, 'whisper.zip']));
  {$ELSE}
  r := ShowDownloadDialog(URL_FASTERWHISPER, ConcatPaths([FasterWhisperFolder, 'whisper.zip']));
  {$IFDEF WINDOWS}
  // the GPU libraries are big and optional (faster-whisper runs on the CPU
  // without them), only if they're wanted
  if (r = dfCompleted) and FileExists(f) and
    (CustomQuestionDialog(lngAskDownloadGPULibs, lngGPULibsOptional, [dbYes, dbNo]) = mrYes) then
    ShowDownloadDialog(URL_FASTERWHISPERCUDA, ConcatPaths([FasterWhisperFolder, 'cuda.zip']));
  {$ENDIF}
  {$ENDIF}
  // a failed or cancelled download leaves the old one: not a success
  Result := (r = dfCompleted) and FileExists(f);
  if Result then
  begin
    MakeFileExecutable(f);
    Tools.FasterWhisper := f;
  end;
end;

// -----------------------------------------------------------------------------

function UpdateYTDLP(const AFileName: String; out AOutput: String): Boolean;
var
  sl: TStringList;
  s: String;
begin
  Result  := False;
  AOutput := '';
  if AFileName.IsEmpty then Exit;

  // the standalone builds can update themselves
  if FileExists(AFileName) then
  begin
    sl := NIL;
    try
      Result := ExecuteAppLoop(AFileName, ['-U'], sl);
      if Assigned(sl) then
      begin
        AOutput := Trim(sl.Text);
        if Pos('ERROR', AOutput) > 0 then Result := False;
      end;
    finally
      sl.Free;
    end;
  end;

  // missing or unable to update itself (e.g. old macOS zip build), download it again
  if not Result then
  begin
    s := AFileName + '.new';
    if ShowDownloadDialog(URL_YTDLP, s) = dfCompleted then
    begin
      if FileExists(AFileName) then DeleteFile(AFileName);
      Result := RenameFile(s, AFileName);
      if Result then AOutput := lngSuccess;
    end;
    if FileExists(s) then DeleteFile(s);
  end;

  if Result then
  begin
    MakeFileExecutable(AFileName);
    // without a JavaScript runtime YouTube doesn't work
    if not FileExists(DenoFileName) then
      DownloadDeno;
  end;
end;

// -----------------------------------------------------------------------------

function ffmpegFolder: String;
begin
  // the program folder on Windows/Linux, the user folder on macOS and in the
  // MSIX package
  Result := GetCustomUserPath('ffmpeg');
end;

// -----------------------------------------------------------------------------

function GetDictionaryNameFromCaption(const AText: String): String;
begin
  with TRegExpr.Create do
  try
    Expression := '\[(.*?)\]';
    Exec(AText);
    Result := Match[1];
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

function GetExtractAppFile(const FFmpeg: Boolean = True): String;
begin
  if FFmpeg then
    Result := Tools.FFmpeg
  else
    Result := Tools.PySceneDetect;
end;

// -----------------------------------------------------------------------------

function GetAudioToTextAppFile(const AOriginalName: Boolean = False): String;
var
  AParts: TStringArray;
begin
  if Tools.WhisperEngine = TWhisperEngine.CustomEngine then
  begin
    // the first part of the command line; only a name ("python3"): it's
    // searched in the PATH
    Result := '';
    AParts := SplitCommandLine(Tools.CustomEngine);
    if Length(AParts) > 0 then
    begin
      Result := AParts[0];
      if AOriginalName then
        Result := ExtractFileName(Result)
      else if not FileExists(Result) and (ExtractFilePath(Result) = '') and
        (FindDefaultExecutablePath(Result) <> '') then
        Result := FindDefaultExecutablePath(Result);
    end;
  end
  else if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
  begin
    if AOriginalName then
      Result := WHISPER_EXE
    else
      Result := Tools.WhisperCPP;
  end
  else
  begin
    if AOriginalName then
      Result := FASTERWHISPER_EXE
    else
      Result := Tools.FasterWhisper;
  end;
end;

// -----------------------------------------------------------------------------

function GetAudioToTextParams: String;
begin
  if Tools.WhisperEngine = TWhisperEngine.CustomEngine then
    Result := Tools.CustomEngine
  else if Tools.WhisperEngine = TWhisperEngine.WhisperCPP then
    Result := Tools.WhisperCPP_Params
  else
    Result := Tools.FasterWhisper_Params;
end;

// -----------------------------------------------------------------------------

// the parts of a command line, separated by spaces; a part in double quotes
// can have spaces ("C:\My scripts\to srt.py"), the quotes are removed
function SplitCommandLine(const ACommand: String): TStringArray;
var
  i: Integer;
  InQuotes, HasPart: Boolean;
  s: String;
  AResult: TStringArray;

  procedure AddPart;
  begin
    if HasPart then
    begin
      SetLength(AResult, Length(AResult)+1);
      AResult[High(AResult)] := s;
    end;
    s := '';
    HasPart := False;
  end;

begin
  AResult := NIL;
  s := '';
  InQuotes := False;
  HasPart  := False;
  for i := 1 to Length(ACommand) do
    if ACommand[i] = '"' then
    begin
      InQuotes := not InQuotes;
      HasPart  := True; // "" is an empty part
    end
    else if (ACommand[i] in [' ', #9]) and not InQuotes then
      AddPart
    else
    begin
      s := s + ACommand[i];
      HasPart := True;
    end;
  AddPart;
  Result := AResult;
end;

// -----------------------------------------------------------------------------

{$IFDEF UNIX}
function GetInstallFolder(const AFileName: String): String;
const
  {$IFDEF LINUX}
  pathLst : array[0..8] of String = (
    '/usr/bin',
    '/bin',
    '/usr/local/bin',
    '/usr/lib',
    '/lib',
    '/usr/local/lib',
    '/lib64',
    '/usr/lib64',
    '/usr/lib/x86_64-linux-gnu'
  );
  {$ELSE}
  pathLst : array[0..5] of String = (
    '/usr/local/bin',
    '/opt/homebrew/bin', // Homebrew on Apple Silicon
    '/opt/local/bin',
    '/usr/local/lib',
    '/opt/homebrew/lib',
    '/opt/local/lib'
    );
  {$ENDIF}
var
  pathIdx : Integer;
  pathStr : String;
  sr      : TSearchRec;
  re      : Integer;
begin
  for pathIdx := Low(pathLst) to High(pathLst) do
  begin
    pathStr := pathLst[pathIdx];
    if not DirectoryExists(pathStr) then Continue;
    // look for file
    if FileExists(pathStr + PathDelim + AFileName) then
    begin
      Result := pathStr + PathDelim + AFileName;
      Exit;
    end;
    {$IFDEF LINUX}
    // look for .so.x
    re := SysUtils.FindFirst(pathStr + PathDelim + AFileName + '.*', faAnyFile, sr);
    {$ELSE}
    // look for x.dylib
    re := SysUtils.FindFirst(pathStr + PathDelim + ChangeFileExt(AFileName, '') + '.*.dylib', faAnyFile, sr);
    {$ENDIF}
    FindClose(sr);
    if (re = 0) then
    begin
      Result := pathStr + PathDelim + sr.Name;
      Exit;
    end;
  end;

  {$IFDEF DARWIN}
  Result := '/Applications/' + AFileName + '.app/Contents/MacOS/' + AFileName;
  if FileExists(Result) then
    Exit
  else
  begin
    Result := ExcludeTrailingPathDelimiter(GetUserDir) + Result; // FileExists doesn't expand '~'
    if FileExists(Result) then
      Exit;
  end;
  {$ENDIF}

  Result := '';
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{ Check for updates}

// -----------------------------------------------------------------------------

function CompareVersions(const A, B: String): Integer;
var
  pa, pb: TStringArray;
  i, va, vb: Integer;
begin
  // numeric compare by components: "1.10" > "1.9"
  pa := A.Trim.Split(['.']);
  pb := B.Trim.Split(['.']);
  for i := 0 to Max(High(pa), High(pb)) do
  begin
    if i <= High(pa) then va := StrToIntDef(pa[i].Trim, 0) else va := 0;
    if i <= High(pb) then vb := StrToIntDef(pb[i].Trim, 0) else vb := 0;
    if va <> vb then Exit(Sign(va - vb));
  end;
  Result := 0;
end;

procedure CheckForUpdates;
var
  sNew, sOld: String;
  FileVerInfo: TFileVersionInfo;
begin
  if DownloadToString(ProgramUpdateURL, sNew) then
  begin
    FileVerInfo := TFileVersionInfo.Create(NIL);
    try
      FileVerInfo.ReadFileInfo;
      sOld := FileVerInfo.VersionStrings.Values['FileVersion'];
      if CompareVersions(sNew, sOld) > 0 then // New version available
      begin
        if CustomQuestionDialog(lngNewVersionFound, lngSeeChangeList, [dbYes, dbNo]) = mrYes then
          OpenURL(ProgramReleaseURL);
      end
      else // you're using latest version
        ShowMessageDialog(lngNoNewVersion);
    finally
      FileVerInfo.Free;
    end;
  end
  else // no internet or file lost?
    ShowErrorMessageDialog(lngFailedToDownload);
end;

// -----------------------------------------------------------------------------
// -----------------------------------------------------------------------------

{$IFDEF WINDOWS}
// the first start of the MSIX package (Microsoft Store), or of an install
// whose user files were next to tero.exe (before UserFilesOutsideApp): the
// user files of a Tero installed before with the installer (or a copy in
// Program Files; an install: its own folder) are copied to UserConfigDir,
// the old install isn't changed and keeps working.
// Copied: settings, recent files, current work, styles, actors, names, the
// shortcut presets made or changed by the user, backups, projects, translation
// memories, terminology, shot changes and screenshots. Not copied: the tools
// (FFmpeg, yt-dlp, Whisper, Tesseract) and the Whisper models, they can be
// GBs; the settings keep the paths of the tools of the old install, so they
// still work while it's there. Waveforms are a cache, made again.
procedure MigrateToUserFolders;
const
  InnoUninstallKey = '\Software\Microsoft\Windows\CurrentVersion\Uninstall\{216B2DAF-093C-4C88-9C82-E34CE46580E5}_is1';
  REG_KEY_READ        = $20019;
  REG_KEY_WOW64_64KEY = $0100;
var
  Dst, Src, f, AppKey, UserKey: String;
  sr: TSearchRec;

  // the folder where the installer put Tero (per user or for all users)
  function InstallLocation(const AAllUsers: Boolean): String;
  begin
    Result := '';
    with TRegistry.Create(REG_KEY_READ or REG_KEY_WOW64_64KEY) do
    try
      if AAllUsers then
        RootKey := HKEY_LOCAL_MACHINE
      else
        RootKey := HKEY_CURRENT_USER;
      try
        if OpenKeyReadOnly(InnoUninstallKey) then
        begin
          Result := ReadString('InstallLocation');
          CloseKey;
        end;
      except
        Result := '';
      end;
    finally
      Free;
    end;
  end;

  // an old install with settings of the user in its folder
  function IsOldInstall(const ADir: String): Boolean;
  begin
    Result := (ADir <> '') and FileExists(ConcatPaths([ADir, RootCfg + '.cfg']));
  end;

  function FindOldInstall: String;
  var
    d: String;
  begin
    // only the stable channel is published in the Store
    if ChannelSuffix = '' then
    begin
      Result := InstallLocation(False);
      if IsOldInstall(Result) then Exit;
      Result := InstallLocation(True);
      if IsOldInstall(Result) then Exit;
    end;
    for d in TStringArray.Create(GetEnvironmentVariable('ProgramW6432'), GetEnvironmentVariable('ProgramFiles'),
      ConcatPaths([GetEnvironmentVariable('LOCALAPPDATA'), 'Programs'])) do
      if (d <> '') and IsOldInstall(ConcatPaths([d, ProgramName])) then
        Exit(ConcatPaths([d, ProgramName]));
    Result := '';
  end;

begin
  if not UserFilesOutsideApp then Exit;
  Dst := UserConfigDir;
  // already migrated, or used before
  if FileExists(Dst + RootCfg + '.cfg') then Exit;
  if IsPackagedApp then
    Src := FindOldInstall
  else if IsOldInstall(ExtractFileDir(ParamStr(0))) then
    // an install updated from a version with the user files in its folder
    Src := ExtractFileDir(ParamStr(0))
  else
    Src := '';
  if Src = '' then Exit;
  // only now: without anything to copy, a nightly imports the stable files
  // (ImportStableUserFiles, only when its folder doesn't exist)
  ForceDirectories(Dst);
  Src := IncludeTrailingPathDelimiter(Src);
  try
    for f in TStringArray.Create('.mru', '.wsf', '.sts', '.act', '.nam', '.cfg') do
      if FileExists(Src + RootCfg + f) and not FileExists(Dst + RootCfg + f) then
        CopyFile(Src + RootCfg + f, Dst + RootCfg + f);

    // the presets of the user: the ones the app doesn't have or that were
    // changed (an unchanged copy would hide the updated ones of the app)
    AppKey := ShortCutFolder;
    if FindFirst(Src + 'Shortcuts' + PathDelim + '*.key', faAnyFile, sr) = 0 then
    try
      ForceDirectories(Dst + 'Shortcuts');
      repeat
        UserKey := Src + 'Shortcuts' + PathDelim + sr.Name;
        if ((sr.Attr and faDirectory) = 0) and
          (not FileExists(AppKey + sr.Name) or (ReadFileToString(UserKey) <> ReadFileToString(AppKey + sr.Name))) and
          not FileExists(Dst + 'Shortcuts' + PathDelim + sr.Name) then
          CopyFile(UserKey, Dst + 'Shortcuts' + PathDelim + sr.Name);
      until FindNext(sr) <> 0;
    finally
      FindClose(sr);
    end;

    for f in TStringArray.Create('Backup', 'Projects', 'TM', 'Terminology', 'ShotChanges', 'Screenshots') do
      if DirectoryExists(Src + f) then
        CopyDirTree(Src + f, Dst + f, [cffCreateDestDirectory, cffPreserveTime]);
  except
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

// the first start of a nightly/beta/RC build: a copy of the settings, profiles,
// styles, actors, names, shortcut presets and dictionaries of the stable one,
// so it starts as the user has it but never writes the stable files. The
// caches (waveforms, shot changes, thumbnails), backups and tools aren't copied.
procedure ImportStableUserFiles;
var
  Src, Dst, f, d: String;
  sr: TSearchRec;
begin
  if ChannelSuffix = '' then Exit;
  Dst := UserConfigDir;
  if DirectoryExists(Dst) then Exit;
  Src := ConcatPaths([ExtractFileDir(ExcludeTrailingPathDelimiter(Dst)), RootCfg]) + PathDelim;
  if not ForceDirectories(Dst) or not DirectoryExists(Src) then Exit;
  try
    if FindFirst(Src + RootCfg + '.*', faAnyFile, sr) = 0 then
    try
      repeat
        f := sr.Name;
        // the current work (.wsf) belongs to the stable one
        if ((sr.Attr and faDirectory) = 0) and (LowerCase(ExtractFileExt(f)) <> '.wsf') then
          CopyFile(Src + f, Dst + f);
      until FindNext(sr) <> 0;
    finally
      FindClose(sr);
    end;
    // both folders only have files
    for d in TStringArray.Create('Shortcuts', 'Dictionaries') do
      if ForceDirectories(Dst + d) and (FindFirst(Src + d + PathDelim + '*', faAnyFile, sr) = 0) then
      try
        repeat
          if (sr.Attr and faDirectory) = 0 then
            CopyFile(Src + d + PathDelim + sr.Name, Dst + d + PathDelim + sr.Name);
        until FindNext(sr) <> 0;
      finally
        FindClose(sr);
      end;
  except
  end;
end;

// -----------------------------------------------------------------------------

initialization
  {$IFDEF WINDOWS}
  MigrateToUserFolders;
  {$ENDIF}
  ImportStableUserFiles;

end.
