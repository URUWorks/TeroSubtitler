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

unit formSettings;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Spin,
  ExtCtrls, UWLayout, UWCheckBox, UWHotKey, ActnList, procConventions, LCLProc,
  ComCtrls, UWSubtitleAPI.Formats, LCLTranslator, laz.VirtualTrees, LCLIntf,
  procLocalize;

type

  { TfrmSettings }

  TfrmSettings = class(TForm)
    btnClose: TButton;
    btnFFMPEG: TButton;
    btnFFMPEGUpdate: TButton;
    btnMinus: TButton;
    btnPlus: TButton;
    btnSceneDetect: TButton;
    btnSceneDetectUpdate: TButton;
    btnProfile: TButton;
    btnWhisperCPP: TButton;
    btnWhisperCPPUpdate: TButton;
    btnFasterWhisper: TButton;
    btnFasterWhisperUpdate: TButton;
    btnYTDLP: TButton;
    btnYTDLPUpdate: TButton;
    cboYTDLPCookies: TComboBox;
    btnShortCutApply: TButton;
    btnShortCutSave: TButton;
    btnTesseract: TButton;
    cbnWaveColor: TColorButton;
    cbnWaveEntry: TColorButton;
    cboDefaultFileFormat: TComboBox;
    cboLanguage: TComboBox;
    cboShortCutPreset: TComboBox;
    cboTheme: TComboBox;
    cboListMode: TComboBox;
    cboIconSize: TComboBox;
    cboTimeCodeMode: TComboBox;
    cboDefaultFrameRate: TComboBox;
    cboDefaultFileEncoding: TComboBox;
    chkPromptForInputFPS: TUWCheckBox;
    chkWarnFPSMismatch: TUWCheckBox;
    chkOfferVideoSubtitles: TUWCheckBox;
    chkPromptForInputEncoding: TUWCheckBox;
    chkPromptForSaveWithErrors: TUWCheckBox;
    chkHIRoundBrackets: TUWCheckBox;
    lblQuoteStyle: TLabel;
    cboQuoteStyle: TComboBox;
    chkSmartQuotesTyping: TUWCheckBox;
    chkAllowMultipleInstances: TUWCheckBox;
    chkProjectThumbnails: TUWCheckBox;
    chkPromptForSaveWithErrors1: TUWCheckBox;
    chkWriteBOM: TUWCheckBox;
    chkSubtitleHandleByMPV: TUWCheckBox;
    chkSubBackground: TCheckBox;
    chkDotsOnSplit: TUWCheckBox;
    chkDrawWaveformGAP: TUWCheckBox;
    chkShowCPSBar: TUWCheckBox;
    chkDrawErrors: TUWCheckBox;
    chkDrawTags: TUWCheckBox;
    chkPromptForDeleteSubtitles: TUWCheckBox;
    chkShowSplashWindow: TUWCheckBox;
    chkAutoPlay: TUWCheckBox;
    chkSubShadow: TCheckBox;
    chkUseHWDec: TUWCheckBox;
    chkPreviewFrameOnDrag: TUWCheckBox;
    chkAutoExtractWaveform: TUWCheckBox;
    chkShotChangePreview: TUWCheckBox;
    chkUseOwnFileDialog: TUWCheckBox;
    cboProfile: TComboBox;
    cboShortcutCat: TComboBox;
    cbnSub: TColorButton;
    cbnSubBorder: TColorButton;
    cbnSubShadow: TColorButton;
    cbnSubBackground: TColorButton;
    cboPauseMode: TComboBox;
    edtAPI_TTS: TEdit;
    edtCPSStrategy: TEdit;
    edtSceneDetect: TEdit;
    edtWhisperCPP: TEdit;
    edtFasterWhisper: TEdit;
    edtYTDLP: TEdit;
    edtTesseract: TEdit;
    imlFileTypes: TImageList;
    lblAdditionalMPVOptions: TLabel;
    lblListFontSize: TLabel;
    lblCPSStrategy: TLabel;
    lblTextBoxFontSize: TLabel;
    lblSceneDetect: TLabel;
    lblDialogSegmentsDetectionThreshold: TLabel;
    lblWhisperCPP: TLabel;
    lblFasterWhisper: TLabel;
    lblYTDLP: TLabel;
    lblYTDLPCookies: TLabel;
    lblSCSnapArea: TLabel;
    lblSCSnapInCues: TLabel;
    lblSCSnapOutCues: TLabel;
    lblChaining: TLabel;
    lblShortCutInUse: TLabel;
    lblShortCutPreset: TLabel;
    lblWaveEntry: TLabel;
    lblWaveColor: TLabel;
    lblSubSize: TLabel;
    lblSubFont: TLabel;
    lblSubColor: TLabel;
    lblSubBorder: TLabel;
    lblSubShadow: TLabel;
    lblSubBackground: TLabel;
    lblSubtitles: TLabel;
    lblSeekTime: TLabel;
    lblFrameStep: TLabel;
    lblWaveform: TLabel;
    lblTesseract: TLabel;
    lstMPVOptions: TListBox;
    lyoFileTypeAssociations: TUWLayout;
    spnTextBoxFontSize: TSpinEdit;
    spnSCSnapArea: TSpinEdit;
    spnChaining: TSpinEdit;
    spnSCSnapThreshold: TSpinEdit;
    spnSCSnapInCues: TSpinEdit;
    spnSCSnapOutCues: TSpinEdit;
    spnDetectDialogSegment: TSpinEdit;
    spnSubSize: TSpinEdit;
    cboSubFont: TComboBox;
    spnSeekTime: TSpinEdit;
    spnFrameStep: TSpinEdit;
    spnListFontSize: TSpinEdit;
    edtFFMPEG: TEdit;
    edtWebReference: TEdit;
    edtRepeatableChars: TEdit;
    edtProhibitedChars: TEdit;
    lblAPI_TTS: TLabel;
    lblZeroToDisable: TLabel;
    lblDefaultFileFormat: TLabel;
    lblWPM: TLabel;
    lblCPL: TLabel;
    lblMaxLineCount: TLabel;
    lblShortcut: TLabel;
    lblShortcutCat: TLabel;
    lblLanguage: TLabel;
    lblProfile: TLabel;
    lblCPS: TLabel;
    lblTheme: TLabel;
    lblMaxDurationMs: TLabel;
    lblMinDurationMs: TLabel;
    lblNewSubtitleMs: TLabel;
    lblShiftTimeMs: TLabel;
    lblSubtitlePauseMs: TLabel;
    lblRepeatableChars: TLabel;
    lblProhibitedChars: TLabel;
    lblListMode: TLabel;
    lblIconSize: TLabel;
    lblFFMPEG: TLabel;
    lblTimeCodeMode: TLabel;
    lblDefaultFrameRate: TLabel;
    lblDefaultFileEncoding: TLabel;
    lblAutoBackup: TLabel;
    lblWebReference: TLabel;
    lstTree: TListBox;
    lstShortcuts: TListBox;
    lyoAppearance: TUWLayout;
    lyoTools: TUWLayout;
    lyoShortcuts: TUWLayout;
    spnMaxDurationMs: TSpinEdit;
    spnMaxLineCount: TSpinEdit;
    spnMinDurationMs: TSpinEdit;
    spnMinDurationPerWord: TSpinEdit;
    spnNewSubtitleMs: TSpinEdit;
    spnAutoBackupMinutes: TSpinEdit;
    spnShiftTimeMs: TSpinEdit;
    spnSubtitlePauseMs: TSpinEdit;
    lyoGeneral: TUWLayout;
    lyoConventions: TUWLayout;
    hkShortcut: TUWHotKey;
    spnCPS: TSpinEdit;
    spnWPM: TSpinEdit;
    spnCPL: TSpinEdit;
    spnCPLOneLine: TSpinEdit;
    lyoMPV: TUWLayout;
    tlbFileTypeIco: TToolBar;
    procedure btnCloseClick(Sender: TObject);
    procedure btnFasterWhisperClick(Sender: TObject);
    procedure btnFFMPEGClick(Sender: TObject);
    procedure btnFFMPEGUpdateClick(Sender: TObject);
    procedure btnMinusClick(Sender: TObject);
    procedure btnPlusClick(Sender: TObject);
    procedure btnProfileClick(Sender: TObject);
    procedure btnSceneDetectClick(Sender: TObject);
    procedure btnSceneDetectUpdateClick(Sender: TObject);
    procedure btnShortCutApplyClick(Sender: TObject);
    procedure btnShortCutSaveClick(Sender: TObject);
    procedure btnTesseractClick(Sender: TObject);
    procedure btnWhisperCPPClick(Sender: TObject);
    procedure btnYTDLPClick(Sender: TObject);
    procedure btnYTDLPUpdateClick(Sender: TObject);
    procedure btnWhisperCPPUpdateClick(Sender: TObject);
    procedure btnFasterWhisperUpdateClick(Sender: TObject);
    procedure cboProfileSelect(Sender: TObject);
    procedure cboShortcutCatSelect(Sender: TObject);
    procedure cboShortCutPresetSelect(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure hkShortcutChange(Sender: TObject);
    procedure lblAPI_TTSClick(Sender: TObject);
    procedure lblFasterWhisperClick(Sender: TObject);
    procedure lblFFMPEGClick(Sender: TObject);
    procedure lblSceneDetectClick(Sender: TObject);
    procedure lblTesseractClick(Sender: TObject);
    procedure lblWhisperCPPClick(Sender: TObject);
    procedure lblYTDLPClick(Sender: TObject);
    procedure lstShortcutsSelectionChange(Sender: TObject; User: boolean);
    procedure lstTreeSelectionChange(Sender: TObject; User: boolean);
    procedure spnConventionChange(Sender: TObject);
  private
    FProfiles: TProfiles;
    FShortCutListIndex: array of Byte;
    FShortCutListCategory: TStrings;
    FLngList: TStrings;
    FWaveColor, FWaveItemColor: TColor; // to know if they were changed
    {$IFDEF WINDOWS}
    FUpdateFileTypes: Boolean;
    procedure PrepareToolbarAndImagelistIcos;
    procedure UpdateFileTypeAssociations;
    procedure FileTypeIconClick(Sender: TObject);
    {$ENDIF}
    function GetActionFromShortCut(const AShortCut: TShortCut): TAction;
    procedure SetLayoutPage(const APage: TUWLayout);
    procedure FillComboWithShortcuts;
    procedure FillComboWithSubFonts;
    procedure SelectSubFont(const AFont: String);
    procedure UpdateToolButtons;
    procedure edtToolChange(Sender: TObject);
    procedure cboYTDLPCookiesChange(Sender: TObject);
  public

  end;

var
  frmSettings: TfrmSettings;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procConfig, procDialogs, UWSystem.SysUtils, procIcons,
  procColorTheme, formMain, UWSystem.Globalization, formConventions,
  procShortCut, procMPV, UWSystem.TimeUtils, UWSubtitles.Utils, procSystemBrowser
  {$IFDEF WINDOWS}
  , FileUtil, procFileTypes
  {$ENDIF};

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmSettings }

// -----------------------------------------------------------------------------

procedure TfrmSettings.FormCreate(Sender: TObject);
var
  i: Integer;
begin
  // Download/Update by the tool being found (see UpdateToolButtons)
  edtFFMPEG.OnChange := @edtToolChange;
  edtSceneDetect.OnChange := @edtToolChange;
  edtWhisperCPP.OnChange := @edtToolChange;
  edtFasterWhisper.OnChange := @edtToolChange;
  edtYTDLP.OnChange := @edtToolChange;
  {$IFDEF LINUX}
  // FFmpeg comes from the distro packages (as in the Setup wizard)
  btnFFMPEGUpdate.Visible := False;
  edtFFMPEG.AnchorSideRight.Control := btnFFMPEG;
  {$ENDIF}
  UpdateToolButtons;

  // the browser names as is (proper names), the first one "none", the second
  // one the default browser of the system (asked again, it may have changed)
  ResetSystemBrowser;
  cboYTDLPCookies.Items.Add(lngYTDLPNoCookies);
  if SystemBrowserYTDLPName <> '' then
    cboYTDLPCookies.Items.Add(Format('%s (%s)', [lngYTDLPSystemBrowser, SystemBrowserDisplayName]))
  else
    cboYTDLPCookies.Items.Add(Format('%s (%s)', [lngYTDLPSystemBrowser, lngYTDLPBrowserNotSupported]));
  for i := 0 to High(YTDLP_COOKIE_BROWSERS) do
    cboYTDLPCookies.Items.Add(UpperCase(YTDLP_COOKIE_BROWSERS[i][1]) + Copy(YTDLP_COOKIE_BROWSERS[i], 2, MaxInt));
  cboYTDLPCookies.OnChange := @cboYTDLPCookiesChange;

  FLngList := TStringList.Create;
  try
    with lstTree.Items do
    begin
      Add(lngssGeneral);
      Add(lngssConventions);
      Add(lngssAppearance);
      Add(lngssShortcuts);
      Add(lngssMPV);
      Add(lngssTools);
      {$IFDEF WINDOWS}
      // the MSIX package (Microsoft Store) has its file types in its manifest,
      // the registry keys of a packaged app aren't seen by Explorer
      if not IsPackagedApp then
        Add(lngssFileTypeAssociations);
      {$ENDIF}
    end;
    lstTree.ItemIndex := 0;
    with cboPauseMode.Items do
    begin
      BeginUpdate;
      Add(lngssMilliseconds);
      Add(lngssFrames);
      EndUpdate;
    end;

    hkShortcut.EmptyText  := lngssShortCutNone;
    FShortCutListCategory := TStringList.Create;

    FillComboWithLanguages(cboLanguage, FLngList);
    FillComboWithFPS(cboDefaultFrameRate, Workspace.FPS.DefFPS);
    FillComboWithFormats(cboDefaultFileFormat);
    FillComboWithEncodings(cboDefaultFileEncoding);
    FillComboWithShortcuts;
    FillComboWithShortCutsPreset(cboShortCutPreset);
    FillComboWithSubFonts;
    {$IFDEF WINDOWS}
    PrepareToolbarAndImagelistIcos;
    {$ENDIF}
    cboDefaultFileEncoding.ItemIndex := Workspace.DefEncoding;
    btnShortCutApply.Enabled := False;

    cboTimeCodeMode.AddItem(lngHHMMSSZZZ, NIL);
    cboTimeCodeMode.AddItem(lngHHMMSSFF, NIL);
    cboTheme.AddItem(lngssAutoMode, NIL);
    cboTheme.AddItem(lngssLightMode, NIL);
    cboTheme.AddItem(lngssDarkMode, NIL);
    cboListMode.AddItem(lngssListMode, NIL);
    cboListMode.AddItem(lngssBlockMode, NIL);
    // the sizes at 100%, they follow the scale of the screen
    cboIconSize.AddItem(lngssIconSizeDefault, NIL);
    for i := 1 to High(ToolBarIconSizes) do
      cboIconSize.AddItem(Format(lngssIconSizePx, [ToolBarIconSizes[i]]), NIL);
  finally
  end;

  with AppOptions do
  begin
    edtWebReference.Text := WebSearchURL;
    with Conventions do
    begin
      if PauseInFrames then
        cboPauseMode.ItemIndex := 1
      else
        cboPauseMode.ItemIndex := 0;

      edtRepeatableChars.Text     := RepeatableChars;
      edtProhibitedChars.Text     := ProhibitedChars;
      edtCPSStrategy.Text         := CPSLineLenStrategy;
      spnNewSubtitleMs.Value      := NewSubtitleMs;
      spnMinDurationMs.Value      := MinDuration;
      spnMinDurationPerWord.Value := MinDurationPerWord;
      spnMaxDurationMs.Value      := MaxDuration;
      spnMaxLineCount.Value       := MaxLines;
      spnSubtitlePauseMs.Value    := MinPause;
      spnCPS.Value                := MaxCPS;
      spnWPM.Value                := WPM;
      spnCPL.Value                := CPL;
      spnCPLOneLine.Value         := CPLOneLine;
      spnSCSnapArea.Value         := ShotcutSnapArea;
      spnSCSnapThreshold.Value    := ShotcutThreshold;
      spnSCSnapInCues.Value       := ShotcutInCues;
      spnSCSnapOutCues.Value      := ShotcutOutCues;
      spnChaining.Value           := Chaining;
      chkDotsOnSplit.Checked      := DotsOnSplit;
    end;
    spnShiftTimeMs.Value         := ShiftTimeMS;
    spnDetectDialogSegment.Value := DialogSegmentThreshold;
    spnAutoBackupMinutes.Value   := AutoBackupSeconds div 60;
    chkShowSplashWindow.Checked  := ShowWelcomeAtStartup;
    chkUseOwnFileDialog.Checked  := UseOwnFileDialog;
    chkDrawTags.Checked                 := VSTOptions.DrawTags;
    chkDrawErrors.Checked               := VSTOptions.DrawErrors;
    chkShowCPSBar.Checked               := frmMain.mmoText.CPSBar.Visible;
    chkWriteBOM.Checked                 := Subtitles.WriteBOM;
    chkDrawWaveformGAP.Checked          := frmMain.WAVE.DrawGAP;
    chkPromptForDeleteSubtitles.Checked := AskForDeleteLines;
    chkPromptForInputFPS.Checked        := AskForInputFPS;
    chkWarnFPSMismatch.Checked          := WarnFPSMismatch;
    chkOfferVideoSubtitles.Checked      := OfferVideoSubtitles;
    chkPromptForInputEncoding.Checked   := AskForInputEncoding;
    chkPromptForSaveWithErrors.Checked  := CheckErrorsBeforeSave;
    chkHIRoundBrackets.Checked          := HIRoundBrackets;
    cboQuoteStyle.Items.Clear;
    for i := 0 to High(QuoteStyles) do
      cboQuoteStyle.Items.Add(QuoteStyles[i].Name);
    if (QuoteStyle >= 0) and (QuoteStyle < cboQuoteStyle.Items.Count) then
      cboQuoteStyle.ItemIndex := QuoteStyle
    else
      cboQuoteStyle.ItemIndex := 1;
    chkSmartQuotesTyping.Checked := SmartQuotesTyping;
    chkAllowMultipleInstances.Checked := AllowMultipleInstances;
    chkProjectThumbnails.Checked := ProjectThumbnails;

    cboTheme.ItemIndex := Integer(ColorThemeInstance.ColorMode);
    cboIconSize.ItemIndex := ToolBarIconSizeIndex(ToolBarIconSize);
  end;

  spnListFontSize.Value            := frmMain.VST.Font.Size;
  spnTextBoxFontSize.Value         := frmMain.mmoText.Font.Size;
  with MPVOptions do
  begin
    chkAutoPlay.Checked            := AutoStartPlaying;
    chkSubtitleHandleByMPV.Checked := SubtitleHandleByMPV;
    chkUseHWDec.Checked            := frmMain.MPV.Core.UseHWDec;
    chkPreviewFrameOnDrag.Checked  := PreviewFrameOnDrag;
    chkAutoExtractWaveform.Checked := AutoExtractWaveform;
    chkShotChangePreview.Checked   := ShotChangePreview;
    spnSeekTime.Value              := SeekTime;
    spnFrameStep.Value             := FrameStep;

    cbnSub.ButtonColor             := HexStrToColor(TextColor);
    cbnSubBorder.ButtonColor       := HexStrToColor(TextBorderColor);
    cbnSubShadow.ButtonColor       := HexStrToColor(TextShadowColor);
    chkSubShadow.Checked           := UseTextShadowColor;
    cbnSubBackground.ButtonColor   := HexStrToColor(TextBackgroundColor);
    chkSubBackground.Checked       := UseTextBackgroundColor;
    spnSubSize.Value               := TextSize;
    SelectSubFont(TextFont);

    if Length(AdditionalOptions) > 0 then
      for i := 0 to High(AdditionalOptions) do
        lstMPVOptions.Items.Add(AdditionalOptions[i]);

    btnMinus.Enabled := lstMPVOptions.Count > 0;
  end;

  with frmMain.WAVE do
  begin
    cbnWaveColor.ButtonColor := CustomColors.Waveform;
    cbnWaveEntry.ButtonColor := CustomColors.Item;
  end;
  FWaveColor     := cbnWaveColor.ButtonColor;
  FWaveItemColor := cbnWaveEntry.ButtonColor;

  edtFFMPEG.Text := Tools.FFmpeg;
  edtSceneDetect.Text := Tools.PySceneDetect;
  edtWhisperCPP.Text := Tools.WhisperCPP;
  edtFasterWhisper.Text := Tools.FasterWhisper;
  edtYTDLP.Text := Tools.YTDLP;
  cboYTDLPCookies.ItemIndex := 0;
  if Tools.YTDLP_Cookies = YTDLP_COOKIES_SYSTEM then
    cboYTDLPCookies.ItemIndex := 1
  else
    for i := 0 to High(YTDLP_COOKIE_BROWSERS) do
      if YTDLP_COOKIE_BROWSERS[i] = Tools.YTDLP_Cookies then
        cboYTDLPCookies.ItemIndex := i+2;
  edtTesseract.Text := Tools.Tesseract;
  edtAPI_TTS.Text := Tools.API_KEY_TTS;

  cboTimeCodeMode.ItemIndex := Integer(Workspace.WorkMode);
  cboListMode.ItemIndex := Integer(VSTOptions.DrawMode);

  FProfiles := TProfiles.Create(ConventionsFileName);
  FillItemsWithConventions(cboProfile.Items, FProfiles);
  cboProfile.Items.Insert(0, lngasCustom);
  i := cboProfile.Items.IndexOf(AppOptions.Conventions.Name);
  if i >= 0 then
    cboProfile.ItemIndex := i
  else
    cboProfile.ItemIndex := 0;

  hkShortcut.HotKey := 0;
  {$IFNDEF WINDOWS}
  cboTheme.Enabled := False;
  // only Windows can start Tero more than once (see procSingleInstance)
  chkAllowMultipleInstances.Visible := False;
  PrepareCustomControls(Self);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.FormClose(Sender: TObject; var CloseAction: TCloseAction);
var
  i: Integer;
  OldMPVOptions: TStringArray;
begin
  with AppOptions do
  begin
   if (cboLanguage.ItemIndex >= 0) and (Length(FLngList.Strings[cboLanguage.ItemIndex].Split([';'])) > 0) then
      GUILanguage := FLngList.Strings[cboLanguage.ItemIndex].Split([';'])[0]
    else
      GUILanguage := 'en_US';

    WebSearchURL := edtWebReference.Text;
    with Conventions do
    begin
      if cboProfile.ItemIndex > 0 then
        Name             := cboProfile.Text
      else
        Name             := '';

      RepeatableChars    := edtRepeatableChars.Text;
      ProhibitedChars    := edtProhibitedChars.Text;
      CPSLineLenStrategy := edtCPSStrategy.Text;
      PauseInFrames      := cboPauseMode.ItemIndex = 1;
      NewSubtitleMS      := spnNewSubtitleMs.Value;
      MinDuration        := spnMinDurationMs.Value;
      MaxDuration        := spnMaxDurationMs.Value;
      MaxLines           := spnMaxLineCount.Value;
      MinDurationPerWord := spnMinDurationPerWord.Value;
      MinPause           := spnSubtitlePauseMs.Value;
      MaxCPS             := spnCPS.Value;
      WPM                := spnWPM.Value;
      CPL                := spnCPL.Value;
      CPLOneLine         := spnCPLOneLine.Value;
      ShotcutSnapArea    := spnSCSnapArea.Value;
      ShotcutThreshold   := spnSCSnapThreshold.Value;
      ShotcutInCues      := spnSCSnapInCues.Value;
      ShotcutOutCues     := spnSCSnapOutCues.Value;
      Chaining           := spnChaining.Value;
      DotsOnSplit        := chkDotsOnSplit.Checked;

      if PauseInFrames then
        frmMain.WAVE.MinimumBlank := FramesToTime(MinPause, Workspace.FPS.OutputFPS.FPS)
      else
        frmMain.WAVE.MinimumBlank := MinPause;

      frmMain.mmoText.CPSBar.Max := MaxCPS;
    end;
    ShiftTimeMS            := spnShiftTimeMs.Value;
    DialogSegmentThreshold := spnDetectDialogSegment.Value;
    AutoBackupSeconds      := spnAutoBackupMinutes.Value*60;
    ShowWelcomeAtStartup   := chkShowSplashWindow.Checked;
    UseOwnFileDialog       := chkUseOwnFileDialog.Checked;
    VSTOptions.DrawTags    := chkDrawTags.Checked;
    VSTOptions.DrawErrors  := chkDrawErrors.Checked;
    frmMain.WAVE.DrawGAP   := chkDrawWaveformGAP.Checked;
    frmMain.mmoText.CPSBar.Visible        := chkShowCPSBar.Checked;
    frmMain.mmoTranslation.CPSBar.Visible := chkShowCPSBar.Checked;
    Subtitles.WriteBOM := chkWriteBOM.Checked;
    AskForDeleteLines   := chkPromptForDeleteSubtitles.Checked;
    AskForInputFPS      := chkPromptForInputFPS.Checked;
    WarnFPSMismatch     := chkWarnFPSMismatch.Checked;
    OfferVideoSubtitles := chkOfferVideoSubtitles.Checked;
    AskForInputEncoding := chkPromptForInputEncoding.Checked;
    CheckErrorsBeforeSave := chkPromptForSaveWithErrors.Checked;
    HIRoundBrackets := chkHIRoundBrackets.Checked;
    QuoteStyle := cboQuoteStyle.ItemIndex;
    SmartQuotesTyping := chkSmartQuotesTyping.Checked;
    AllowMultipleInstances := chkAllowMultipleInstances.Checked;
    ProjectThumbnails := chkProjectThumbnails.Checked;
  end; //with

  frmMain.VST.Font.Size            := spnListFontSize.Value;
  frmMain.VST.Canvas.Font.Size     := frmMain.VST.Font.Size;
  frmMain.VST.Header.Font.Size     := frmMain.VST.Font.Size;
  frmMain.mmoText.Font.Size        := spnTextBoxFontSize.Value;
  frmMain.mmoTranslation.Font.Size := frmMain.mmoText.Font.Size;

  with MPVOptions do
  begin
    AutoStartPlaying       := chkAutoPlay.Checked;
    SubtitleHandleByMPV    := chkSubtitleHandleByMPV.Checked;
    frmMain.MPV.Core.UseHWDec   := chkUseHWDec.Checked;
    PreviewFrameOnDrag     := chkPreviewFrameOnDrag.Checked;
    AutoExtractWaveform    := chkAutoExtractWaveform.Checked;
    // turned on: the row of thumbnails is hidden, the frame is shown over
    // the line of the shot change instead (tester list of 26/12)
    if chkShotChangePreview.Checked and not ShotChangePreview and
      frmMain.actShowThumbnails.Checked then
    begin
      frmMain.actShowThumbnails.Checked := False;
      frmMain.actShowThumbnailsExecute(NIL);
    end;
    ShotChangePreview      := chkShotChangePreview.Checked;
    SeekTime               := spnSeekTime.Value;
    FrameStep              := spnFrameStep.Value;
    TextColor              := ColorToHexStr(cbnSub.ButtonColor);
    TextBorderColor        := ColorToHexStr(cbnSubBorder.ButtonColor);
    TextShadowColor        := ColorToHexStr(cbnSubShadow.ButtonColor);
    UseTextShadowColor     := chkSubShadow.Checked;
    TextBackgroundColor    := ColorToHexStr(cbnSubBackground.ButtonColor);
    UseTextBackgroundColor := chkSubBackground.Checked;
    TextSize               := spnSubSize.Value;
    if cboSubFont.ItemIndex > 0 then
      TextFont := cboSubFont.Items[cboSubFont.ItemIndex]
    else
      TextFont := '';

    OldMPVOptions := Copy(AdditionalOptions);
    SetLength(AdditionalOptions, lstMPVOptions.Count);
    if Length(AdditionalOptions) > 0 then
      for i := 0 to High(AdditionalOptions) do
        AdditionalOptions[i] := lstMPVOptions.Items[i];
  end;

  // saved with the settings and kept by the color theme (it replaced them)
  if cbnWaveColor.ButtonColor <> FWaveColor then
    ColorThemeInstance.CustomWaveColor := cbnWaveColor.ButtonColor;
  if cbnWaveEntry.ButtonColor <> FWaveItemColor then
    ColorThemeInstance.CustomWaveItemColor := cbnWaveEntry.ButtonColor;

  with frmMain.WAVE do
  begin
    CustomColors.Waveform := cbnWaveColor.ButtonColor;
    CustomColors.Item     := cbnWaveEntry.ButtonColor;
  end;

  Tools.FFmpeg := edtFFMPEG.Text;
  Tools.PySceneDetect := edtSceneDetect.Text;
  Tools.WhisperCPP := edtWhisperCPP.Text;
  Tools.FasterWhisper := edtFasterWhisper.Text;
  Tools.YTDLP := edtYTDLP.Text;
  if cboYTDLPCookies.ItemIndex = 1 then
    Tools.YTDLP_Cookies := YTDLP_COOKIES_SYSTEM
  else if cboYTDLPCookies.ItemIndex > 1 then
    Tools.YTDLP_Cookies := YTDLP_COOKIE_BROWSERS[cboYTDLPCookies.ItemIndex-2]
  else
    Tools.YTDLP_Cookies := '';
  Tools.Tesseract := edtTesseract.Text;
  Tools.API_KEY_TTS := edtAPI_TTS.Text;

  if Workspace.WorkMode <> TWorkMode(cboTimeCodeMode.ItemIndex) then
    SetWorkMode(TWorkMode(cboTimeCodeMode.ItemIndex));

  Workspace.FPS.DefFPS  := DefFPSList[cboDefaultFrameRate.ItemIndex]; //StrToFloatDef(cboDefaultFrameRate.Text, DefFPS, FormatSettings);
  Workspace.DefEncoding := cboDefaultFileEncoding.ItemIndex;
  Workspace.DefFormat   := TUWSubtitleFormats(cboDefaultFileFormat.ItemIndex+1);
  if SubtitleInfo.Text.FileName.IsEmpty then
    frmMain.cboFormat.ItemIndex := Integer(Workspace.DefFormat)-1;

  if not IsWorkAreaEnabled then // Only change if work area is disabled
  begin
    frmMain.cboInputFPS.ItemIndex := cboDefaultFrameRate.ItemIndex;
    frmMain.cboInputFPSSelect(NIL);
  end;
  VSTOptions.DrawMode := TVSTDrawMode(cboListMode.ItemIndex);

  ColorThemeInstance.ColorMode := TColorMode(cboTheme.ItemIndex);
  CheckColorTheme;
  // after the theme: it applies it again only if the size changed
  if cboIconSize.ItemIndex >= 0 then
    AppOptions.ToolBarIconSize := ToolBarIconSizes[cboIconSize.ItemIndex];
  UpdateToolBarIconSize(True);

  SetLength(FShortCutListIndex, 0);
  AppOptions.ShortCutPreset := cboShortCutPreset.Text + '.key';

  UpdateMPVOptions;
  UpdateMPVStartOptions(OldMPVOptions); // applied the next time a video is loaded

  {$IFDEF WINDOWS}
  if not IsPackagedApp then
    UpdateFileTypeAssociations;
  {$ENDIF}

  FShortCutListCategory.Free;
  FProfiles.Free;
  FLngList.Free;
  CloseAction := caFree;
  frmSettings := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.FormShow(Sender: TObject);
begin
  UpdateToolButtons;
  CheckColorTheme(Self);
  tlbFileTypeIco.Images := imlFileTypes;
  lstTreeSelectionChange(NIL, False); // place the first page like the others
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.SetLayoutPage(const APage: TUWLayout);
var
  C: TComponent;
begin
  for C in Self do
    if (C is TUWLayout) then
      if TUWLayout(C) = APage then
      begin
        // next to the list (fixed values didn't follow the DPI scaling)
        TUWLayout(C).Left := lstTree.Left + lstTree.Width + lstTree.Left;
        TUWLayout(C).Top  := lstTree.Top;
        TUWLayout(C).Show;
      end
      else
        TUWLayout(C).Hide;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lstTreeSelectionChange(Sender: TObject; User: boolean);
begin
  case lstTree.ItemIndex of
    0: SetLayoutPage(lyoGeneral);
    1: SetLayoutPage(lyoConventions);
    2: SetLayoutPage(lyoAppearance);
    3: SetLayoutPage(lyoShortcuts);
    4: SetLayoutPage(lyoMPV);
    5: SetLayoutPage(lyoTools);
    {$IFDEF WINDOWS}
    6: SetLayoutPage(lyoFileTypeAssociations);
    {$ENDIF}
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnFFMPEGClick(Sender: TObject);
begin
  edtFFMPEG.Text := GetFileFromOpenDialog(edtFFMPEG.Text);
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnSceneDetectClick(Sender: TObject);
begin
  edtSceneDetect.Text := GetFileFromOpenDialog(edtSceneDetect.Text);
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnWhisperCPPClick(Sender: TObject);
begin
  edtWhisperCPP.Text := GetFileFromOpenDialog(edtWhisperCPP.Text);
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnFasterWhisperClick(Sender: TObject);
begin
  edtFasterWhisper.Text := GetFileFromOpenDialog(edtFasterWhisper.Text);
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnYTDLPClick(Sender: TObject);
begin
  edtYTDLP.Text := GetFileFromOpenDialog(edtYTDLP.Text);
end;

// -----------------------------------------------------------------------------

// the buttons of the tools say Download when the tool isn't found (not
// installed or the path is wrong) and Update when it is
procedure TfrmSettings.UpdateToolButtons;

  function ToolCaption(const AFound: Boolean): String;
  begin
    if AFound then
      Result := lngbtnUpdate
    else
      Result := lngbtnDownload;
  end;

begin
  btnFFMPEGUpdate.Caption := ToolCaption(FileExists(Trim(edtFFMPEG.Text)));
  btnSceneDetectUpdate.Caption := ToolCaption(FileExists(Trim(edtSceneDetect.Text)));
  btnWhisperCPPUpdate.Caption := ToolCaption(FileExists(ResolveWhisperCPP(Trim(edtWhisperCPP.Text))));
  btnFasterWhisperUpdate.Caption := ToolCaption(FileExists(Trim(edtFasterWhisper.Text)));
  btnYTDLPUpdate.Caption := ToolCaption(FileExists(Trim(edtYTDLP.Text)));
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.edtToolChange(Sender: TObject);
begin
  UpdateToolButtons;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.cboYTDLPCookiesChange(Sender: TObject);
begin
  // the default browser chosen but yt-dlp can't take its cookies (or it
  // wasn't found): said now, not when a video fails to load
  if (cboYTDLPCookies.ItemIndex = 1) and (SystemBrowserYTDLPName = '') then
    ShowMessageDialog(SystemBrowserCookiesWarning);
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnFFMPEGUpdateClick(Sender: TObject);
begin
  btnFFMPEGUpdate.Enabled := False;
  try
    if DownloadFFmpeg then
    begin
      edtFFMPEG.Text := Tools.FFmpeg;
      ShowMessageDialog(lngSuccess);
    end
    else
      ShowErrorMessageDialog(lngFailed);
  finally
    btnFFMPEGUpdate.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnSceneDetectUpdateClick(Sender: TObject);
var
  s: String;
begin
  // installed or updated to the latest version (Windows: the official zip;
  // macOS/Linux: pipx)
  btnSceneDetectUpdate.Enabled := False;
  Screen.Cursor := crHourGlass;
  try
    if UpdateSceneDetect(s) then
    begin
      edtSceneDetect.Text := Tools.PySceneDetect;
      Screen.Cursor := crDefault;
      ShowMessageDialog(s);
    end
    else
    begin
      Screen.Cursor := crDefault;
      if s.IsEmpty then s := lngFailed;
      ShowErrorMessageDialog(s, '', False, False);
    end;
  finally
    Screen.Cursor := crDefault;
    btnSceneDetectUpdate.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnYTDLPUpdateClick(Sender: TObject);
var
  f, s: String;
begin
  f := Trim(edtYTDLP.Text);
  if f.IsEmpty then f := ConcatPaths([YTDLPFolder, YTDLP_EXE]);

  btnYTDLPUpdate.Enabled := False;
  Screen.Cursor := crHourGlass;
  try
    if UpdateYTDLP(f, s) then
    begin
      edtYTDLP.Text := f;
      Screen.Cursor := crDefault;
      ShowMessageDialog(s);
    end
    else
    begin
      Screen.Cursor := crDefault;
      if s.IsEmpty then s := lngFailed;
      ShowErrorMessageDialog(s, '', False, False);
    end;
  finally
    Screen.Cursor := crDefault;
    btnYTDLPUpdate.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

// Whisper.cpp and Faster-Whisper: the latest UW_WhisperCPP/UW_FasterWhisper
// release over the installed one, the same download as the Setup wizard (#270)
procedure TfrmSettings.btnWhisperCPPUpdateClick(Sender: TObject);
begin
  btnWhisperCPPUpdate.Enabled := False;
  try
    if DownloadWhisperCPP then
    begin
      edtWhisperCPP.Text := Tools.WhisperCPP;
      ShowMessageDialog(lngSuccess);
    end
    else
      ShowErrorMessageDialog(lngFailed);
  finally
    btnWhisperCPPUpdate.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnFasterWhisperUpdateClick(Sender: TObject);
begin
  btnFasterWhisperUpdate.Enabled := False;
  try
    if DownloadFasterWhisper then
    begin
      edtFasterWhisper.Text := Tools.FasterWhisper;
      ShowMessageDialog(lngSuccess);
    end
    else
      ShowErrorMessageDialog(lngFailed);
  finally
    btnFasterWhisperUpdate.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnTesseractClick(Sender: TObject);
begin
  edtTesseract.Text := GetFileFromOpenDialog(edtTesseract.Text);
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnProfileClick(Sender: TObject);
var
  i, c: Integer;
  s: String;
  Src, Dst: TControl;
begin
  with TfrmConventions.Create(Self) do
  try
    for i := 0 to lyoConvention.ControlCount-1 do
      for c := 0 to lyoConventions.ControlCount-1 do
        if lyoConvention.Controls[i].Name = lyoConventions.Controls[c].Name then
        begin
          lyoConvention.Controls[i].Caption := lyoConventions.Controls[c].Caption;
          Break;
        end;

    cboPauseMode.Items.Assign(Self.cboPauseMode.Items);

    // the current values (Custom profile) to create a new convention from
    // them, otherwise the fields are the ones of the form and "Min. gap"
    // without its unit (Milliseconds/Frames)
    for i := 0 to lyoConvention.ControlCount-1 do
    begin
      Dst := lyoConvention.Controls[i];
      Src := NIL;
      for c := 0 to lyoConventions.ControlCount-1 do
        if lyoConventions.Controls[c].Name = Dst.Name then
        begin
          Src := lyoConventions.Controls[c];
          Break;
        end;

      if Src = NIL then Continue;

      if (Dst is TSpinEdit) and (Src is TSpinEdit) then
        TSpinEdit(Dst).Value := TSpinEdit(Src).Value
      else if (Dst is TComboBox) and (Src is TComboBox) then
        TComboBox(Dst).ItemIndex := TComboBox(Src).ItemIndex
      else if (Dst is TUWCheckBox) and (Src is TUWCheckBox) then
        TUWCheckBox(Dst).Checked := TUWCheckBox(Src).Checked
      else if (Dst is TEdit) and (Src is TEdit) then
        TEdit(Dst).Text := TEdit(Src).Text;
    end;
    if cboPauseMode.ItemIndex < 0 then
      cboPauseMode.ItemIndex := 0;
    edtName.Text := '';

    FList := FProfiles;
    FList.FillTStrings(lstTree.Items);
    if (cboProfile.ItemIndex > 0) and (cboProfile.ItemIndex <= lstTree.Count) then
    begin
      lstTree.ItemIndex := cboProfile.ItemIndex-1;
      lstTreeSelectionChange(NIL, False);
    end;
    s := cboProfile.Text;
    ShowModal;

    FillItemsWithConventions(cboProfile.Items, FProfiles);
    cboProfile.Items.Insert(0, lngasCustom);
    i := cboProfile.Items.IndexOf(s);
    if i >= 0 then
      cboProfile.ItemIndex := i
    else
      cboProfile.ItemIndex := 0;

    cboProfileSelect(Sender);
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.cboShortcutCatSelect(Sender: TObject);
var
  i: Integer;
  s, sc: String;
begin
  lstShortcuts.Clear;
  with frmMain do
    for i := 0 to ActionList.ActionCount-1 do
    begin
      with TAction(ActionList.Actions[i]) do
      begin
        if FShortCutListCategory[cboShortcutCat.ItemIndex] = Category then
        begin
          if ShortCut <> 0 then
            sc := ShortCutToTextEx(ShortCut)
          else
            sc := '';

          s := Caption + ' [' + sc + ']';
          lstShortcuts.AddItem(s, NIL);
          SetLength(FShortCutListIndex, lstShortcuts.Count);
          FShortCutListIndex[lstShortcuts.Count-1] := Index;
        end;
      end;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.cboShortCutPresetSelect(Sender: TObject);
begin
  LoadShortCutsFromFile(ShortCutPresetFile(cboShortCutPreset.Text + '.key'), frmMain.ActionList);
  cboShortcutCatSelect(Sender);
  btnShortCutApply.Enabled := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.FillComboWithSubFonts;
var
  i: Integer;
  List: TStringList;
begin
  // the fonts of the system, for the subtitles of the preview (mpv); the
  // first item is the default one of mpv
  List := TStringList.Create;
  try
    List.Sorted     := True;
    List.Duplicates := dupIgnore;
    for i := 0 to Screen.Fonts.Count-1 do
      if (Screen.Fonts[i] <> '') and (Screen.Fonts[i][1] <> '@') then // '@': vertical (Windows)
        List.Add(Screen.Fonts[i]);

    with cboSubFont.Items do
    begin
      BeginUpdate;
      Clear;
      Add(lngssDefaultFont);
      AddStrings(List);
      EndUpdate;
    end;
  finally
    List.Free;
  end;
  cboSubFont.ItemIndex := 0;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.SelectSubFont(const AFont: String);
var
  i: Integer;
begin
  if AFont = '' then
  begin
    cboSubFont.ItemIndex := 0;
    Exit;
  end;
  // not in the list (a font removed from the system): kept
  i := cboSubFont.Items.IndexOf(AFont);
  if i < 1 then
    i := cboSubFont.Items.Add(AFont);
  cboSubFont.ItemIndex := i;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.FillComboWithShortcuts;
var
  i: Integer;
begin
  with frmMain do
  begin
    for i := 0 to ActionList.ActionCount-1 do
      with TAction(ActionList.Actions[i]) do
      begin
        if FShortCutListCategory.IndexOf(Category) < 0 then
        begin
          cboShortcutCat.AddItem(LocalizeCategory(ActionList.Actions[i].Category), NIL);
          FShortCutListCategory.Add(Category);
        end; //if
      end; //with TAction

    if cboShortcutCat.Items.Count > 0 then cboShortcutCat.ItemIndex := 0;
    cboShortcutCatSelect(NIL);
  end; //with frmMain
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lstShortcutsSelectionChange(Sender: TObject;
  User: boolean);
begin
  if lstShortcuts.Count > 0 then
  begin
    lstShortcuts.Hint := TAction(frmMain.ActionList.Actions[FShortCutListIndex[lstShortcuts.ItemIndex]]).Name;
    hkShortcut.HotKey := TAction(frmMain.ActionList.Actions[FShortCutListIndex[lstShortcuts.ItemIndex]]).ShortCut;
  end
  else
    lstShortcuts.Hint := '';
end;

// -----------------------------------------------------------------------------

function TfrmSettings.GetActionFromShortCut(const AShortCut: TShortCut): TAction;
var
  i: Integer;
begin
  Result := NIL;
  with frmMain do
    for i := 0 to ActionList.ActionCount-1 do
      if AShortCut = TAction(ActionList.Actions[i]).ShortCut then
        Exit(TAction(ActionList.Actions[i]));
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.hkShortcutChange(Sender: TObject);
var
  AAction: TAction;
begin
  lblShortCutInUse.Caption := '';
  if (lstShortcuts.ItemIndex >= 0) then
    with TAction(frmMain.ActionList.Actions[FShortCutListIndex[lstShortcuts.ItemIndex]]) do
      if (ShortCut <> hkShortcut.HotKey) then
      begin
        AAction := GetActionFromShortCut(hkShortcut.HotKey);
        if (AAction <> NIL) and (hkShortcut.HotKey <> 0) then
        begin
          {if MsgReplaceShortCut(AAction.Caption) = mrNo then
          begin
            hkShortcut.HotKey := 0;
            Exit;
          end
          else
            AAction.ShortCut := 0;}

          lblShortCutInUse.Caption := Format(lngShortCutInUse, [AAction.Caption]);
        end;

        ShortCut := hkShortcut.HotKey;
        lstShortcuts.Items[lstShortcuts.ItemIndex] := Caption + ' [' + ShortCutToTextEx(ShortCut) + ']'; //cboShortcutCatSelect(NIL);
        btnShortCutApply.Enabled := True;
      end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lblAPI_TTSClick(Sender: TObject);
begin
  OpenURL('https://elevenlabs.io/sign-up');
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lblFasterWhisperClick(Sender: TObject);
begin
  OpenURL('https://github.com/URUWorks/UW_FasterWhisper');
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lblFFMPEGClick(Sender: TObject);
begin
  OpenURL('https://ffmpeg.org');
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lblSceneDetectClick(Sender: TObject);
begin
  OpenURL('https://www.scenedetect.com');
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lblWhisperCPPClick(Sender: TObject);
begin
  OpenURL('https://github.com/URUWorks/UW_WhisperCPP');
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lblYTDLPClick(Sender: TObject);
begin
  OpenURL('https://github.com/yt-dlp/yt-dlp');
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.lblTesseractClick(Sender: TObject);
begin
  OpenURL('https://github.com/tesseract-ocr/tesseract');
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnShortCutApplyClick(Sender: TObject);
begin
  AppOptions.ShortCutPreset := cboShortCutPreset.Text + '.key';
  // always in the user folder (macOS), it's preferred to the app's one
  ForceDirectories(ShortCutUserFolder);
  SaveShortCutsToFile(ConcatPaths([ShortCutUserFolder, AppOptions.ShortCutPreset]), frmMain.ActionList);
  btnShortCutApply.Enabled := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnShortCutSaveClick(Sender: TObject);
var
  s, f: String;
begin
  s := InputDialog(lngNewShortCutPreset, lngNewShortCutPresetName, '');
  if not s.IsEmpty then
  begin
    f := ConcatPaths([ShortCutUserFolder, s + '.key']);
    if not FileExists(ShortCutPresetFile(s + '.key')) then
    begin
      ForceDirectories(ShortCutUserFolder);
      SaveShortCutsToFile(f, frmMain.ActionList);
      cboShortCutPreset.ItemIndex := cboShortCutPreset.Items.Add(s);
    end
    else
      cboShortCutPreset.ItemIndex := cboShortCutPreset.Items.IndexOf(s);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.cboProfileSelect(Sender: TObject);
var
  Profile: PProfileItem;
begin
  Profile := NIL;
  if cboProfile.ItemIndex = 0 then
    Profile := @AppOptions.Conventions
  else if (FProfiles.Items.Count > 0) and (cboProfile.ItemIndex > 0) and (cboProfile.ItemIndex <= FProfiles.Items.Count) then
    Profile := FProfiles.Items[cboProfile.ItemIndex-1];

  // an index without profile: nothing to show (it was undefined, #506)
  if Profile = NIL then Exit;

  with Profile^ do
  begin
    cboProfile.Tag := 1;

    if PauseInFrames then
      cboPauseMode.ItemIndex := 1
    else
      cboPauseMode.ItemIndex := 0;

    edtRepeatableChars.Text     := RepeatableChars;
    edtProhibitedChars.Text     := ProhibitedChars;
    edtCPSStrategy.Text         := CPSLineLenStrategy;
    spnNewSubtitleMs.Value      := NewSubtitleMs;
    spnMinDurationMs.Value      := MinDuration;
    spnMinDurationPerWord.Value := MinDurationPerWord;
    spnMaxDurationMs.Value      := MaxDuration;
    spnMaxLineCount.Value       := MaxLines;
    spnSubtitlePauseMs.Value    := MinPause;
    spnCPS.Value                := MaxCPS;
    spnWPM.Value                := WPM;
    spnCPL.Value                := CPL;
    spnCPLOneLine.Value         := CPLOneLine;
    spnSCSnapArea.Value         := ShotcutSnapArea;
    spnSCSnapThreshold.Value    := ShotcutThreshold;
    spnSCSnapInCues.Value       := ShotcutInCues;
    spnSCSnapOutCues.Value      := ShotcutOutCues;
    spnChaining.Value           := Chaining;
    chkDotsOnSplit.Checked      := DotsOnSplit;

    cboProfile.Tag := 0;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.spnConventionChange(Sender: TObject);
begin
  if (cboProfile.Tag = 0) and (cboProfile.ItemIndex <> 0) then
    cboProfile.ItemIndex := 0;
end;

// -----------------------------------------------------------------------------

{$IFDEF WINDOWS}
procedure TfrmSettings.PrepareToolbarAndImagelistIcos;
var
  Icos: TStringList;
  Picture: TPicture;
  x, i: Integer;
begin
  FUpdateFileTypes := False;
  Icos := TStringList.Create;
  try
    Icos.Sorted := True;
    FindAllFiles(Icos, IconsFolder, '*.ico', False);

    if Icos.Count > 0 then
    begin
      Picture := TPicture.Create;
      try
        for x := 0 to Icos.Count-1 do
        begin
          Picture.LoadFromFile(Icos[x]);
          i := imlFileTypes.AddIcon(Picture.Icon);

          with TToolButton.Create(tlbFileTypeIco) do
          begin
            Parent     := tlbFileTypeIco;
            Caption    := ChangeFileExt(ExtractFileName(Icos[x]), '');
            Style      := tbsCheck;
            AutoSize   := True;
            OnClick    := @FileTypeIconClick;
            ImageIndex := i;
            Down       := IsRegisteredFileType('.' + Caption);
          end;
        end;
      finally
        Picture.Free;
      end;
    end;
  finally
    Icos.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.UpdateFileTypeAssociations;
var
  x: Integer;
begin
  for x := 0 to tlbFileTypeIco.ButtonCount-1 do
    RegisterFileType('.' + tlbFileTypeIco.Buttons[x].Caption, IconsFolder + tlbFileTypeIco.Buttons[x].Caption + '.ico', tlbFileTypeIco.Buttons[x].Down, FUpdateFileTypes and (x = tlbFileTypeIco.ButtonCount-1));
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.FileTypeIconClick(Sender: TObject);
begin
  FUpdateFileTypes := True;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnMinusClick(Sender: TObject);
begin
  if (lstMPVOptions.Count > 0) and (lstMPVOptions.ItemIndex >= 0) then
    lstMPVOptions.Items.Delete(lstMPVOptions.ItemIndex);

  btnMinus.Enabled := lstMPVOptions.Count > 0;
end;

// -----------------------------------------------------------------------------

procedure TfrmSettings.btnPlusClick(Sender: TObject);
var
  s, l: String;
begin
  s := InputDialog(lngAdditionalOption, '', '');
  // pasted with several lines: one option per line (before, all of them in
  // one item, with the line breaks, cut in the list and wrong for mpv)
  for l in s.Replace(#13, '').Split([#10]) do
    if not l.Trim.IsEmpty and (Pos('=', l) > 0) then
      lstMPVOptions.Items.Add(l.Trim);

  btnMinus.Enabled := lstMPVOptions.Count > 0;
end;

// -----------------------------------------------------------------------------

end.

