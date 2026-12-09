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

unit formFormatProperties;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Spin,
  UWLayout, UWCheckBox, UWTimeEdit,procLocalize;

type

  { TfrmFormatProperties }

  TfrmFormatProperties = class(TForm)
    btnApply: TButton;
    btnClose: TButton;
    cbnASFontColor: TColorButton;
    cboDVDLanguage: TComboBox;
    cboEBUDFC: TComboBox;
    cboEBUDSC: TComboBox;
    cboEBUCCT: TComboBox;
    cboFormats: TComboBox;
    cboASAlignment: TComboBox;
    cboASLanguage: TComboBox;
    cboCavenaLanguage: TComboBox;
    chkVTTUseXTIMESTAMP: TUWCheckBox;
    edtASFontName: TEdit;
    edtDVDWeb: TEdit;
    edtDVDAuthor: TEdit;
    edtDVDTitle: TEdit;
    edtDVDInfo: TEdit;
    edtEBUCPN: TEdit;
    edtCavenaComment: TEdit;
    edtCavenaTranslatedTitle: TEdit;
    edtCavenaOriginalTitle: TEdit;
    edtCavenaTranslator: TEdit;
    edtEBULC: TEdit;
    edtEBUCO: TEdit;
    lblASFontColor: TLabel;
    lblVTTMPEGTS: TLabel;
    lblVTTLOCAL: TLabel;
    lblDVDWeb: TLabel;
    lblDVDLanguage: TLabel;
    lblDVDAuthor: TLabel;
    lblDVDTitle: TLabel;
    lblCavenaTranslator: TLabel;
    lblDVDInfo: TLabel;
    lblEBUCPN: TLabel;
    lblCavenaComment: TLabel;
    lblCavenaTranslatedTitle: TLabel;
    lblEBUDSC: TLabel;
    lblEBUCCT: TLabel;
    lblCavenaOriginalTitle: TLabel;
    lblCavenaLanguage: TLabel;
    lblCavenaTCStart: TLabel;
    lblEBUNDR: TLabel;
    lblEBUDFC: TLabel;
    lblASPositionX: TLabel;
    lblEBULC: TLabel;
    lblASPositionY: TLabel;
    lblEBUCO: TLabel;
    lblASWidth: TLabel;
    lblASHeight: TLabel;
    lblASAlignment: TLabel;
    lblASLanguage: TLabel;
    lblASFontName: TLabel;
    lblASFontSize: TLabel;
    lblEBUNDC: TLabel;
    lyoDVDSubtitle: TUWLayout;
    lyoDCinema: TUWLayout;
    lblDCTitle, lblDCReel, lblDCLanguage, lblDCFont, lblDCFontSize, lblDCEffect,
    lblDCVPosition, lblDCLineSpacing, lblDCFadeUp: TLabel;
    edtDCTitle, edtDCLanguage, edtDCFont: TEdit;
    spnDCReel, spnDCFontSize, spnDCVPosition, spnDCLineSpacing, spnDCFadeUp,
    spnDCFadeDown: TSpinEdit;
    cboDCEffect: TComboBox;
    cbnDCFontColor, cbnDCEffectColor: TColorButton;
    lyoEBU: TUWLayout;
    lyoCavena890: TUWLayout;
    lyoWebVTT: TUWLayout;
    lyoTimedText: TUWLayout;
    lblTTLanguage: TLabel;
    lblTTLanguageHint: TLabel;
    cboTTLanguage: TComboBox;
    lyoITT: TUWLayout;
    lblITTLanguage: TLabel;
    lblITTLanguageHint: TLabel;
    cboITTLanguage: TComboBox;
    chkVTTWriteCueIdentifiers: TUWCheckBox;
    chkVTTVoiceColors: TUWCheckBox;
    lyoAdvancedSubtitles: TUWLayout;
    spnASFontSize: TSpinEdit;
    spnVTTMPEGTS: TSpinEdit;
    spnASPositionX: TSpinEdit;
    spnASPositionY: TSpinEdit;
    spnEBUNDC: TSpinEdit;
    spnEBUNDR: TSpinEdit;
    spnASWidth: TSpinEdit;
    spnASHeight: TSpinEdit;
    tedCavenaTCStart: TUWTimeEdit;
    tedVTTLOCAL: TUWTimeEdit;
    procedure btnApplyClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure cboFormatsSelect(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FTTOtherLanguage: String; // xml:lang that is not in the culture list (es-419...)
    FITTOtherLanguage: String; // xml:lang of an iTT file that is not in the FCP list
    procedure FillComboWithFormatProperties;
    procedure SetLayoutPage(const APage: TUWLayout);
    procedure cboTTLanguageSelect(Sender: TObject);
    function GetTTLanguage: String;
    procedure cboITTLanguageSelect(Sender: TObject);
    function GetITTLanguage: String;
  public

  end;

var
  frmFormatProperties: TfrmFormatProperties;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, LazUTF8, procWorkspace, UWSubtitleAPI.Formats, UWSystem.TimeUtils,
  UWTranslateAPI.Google, Cavena890.Types, LCLTranslator, UWSystem.Globalization,
  Math, ITunesTimedText;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

// D-Cinema colors are AARRGGBB, TColor is BGR
function DCColorToColor(const AColor: Cardinal): TColor;
begin
  Result := RGBToColor((AColor shr 16) and $FF, (AColor shr 8) and $FF, AColor and $FF);
end;

// -----------------------------------------------------------------------------

function ColorToDCColor(const AColor: TColor): Cardinal;
var
  C: TColor;
begin
  C := ColorToRGB(AColor);
  Result := $FF000000 or (Cardinal(Red(C)) shl 16) or (Cardinal(Green(C)) shl 8) or Cardinal(Blue(C));
end;

// -----------------------------------------------------------------------------

procedure FillComboWithCavenaLangs(const ACombo: TCombobox);
var
  i: Integer;
begin
  with ACombo do
  begin
    Items.BeginUpdate;
    Clear;
    for i := 0 to Length(LanguageId)-1 do
      Items.Add(GoogleCultureInfo[GoogleGetLanguageIndex(LanguageId[i].ShortName)].DisplayName);
    Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

{ TfrmFormatProperties }

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.FormCreate(Sender: TObject);
var
  i: Integer;
begin
  FillComboWithFormatProperties;
  FillComboWithGoogleLanguages(cboASLanguage);
  FillComboWithCavenaLangs(cboCavenaLanguage);
  cboASLanguage.Items.Delete(0); // delete "auto" item
  cboDVDLanguage.Items.Assign(cboASLanguage.Items);

  try
    // Advanced Subtitles
    with Subtitles.FormatProperties^.AdvancedSubtitles do
    begin
      cboASLanguage.ItemIndex := GoogleGetLanguageIndex(Language)-1;
      edtASFontName.Text := FontName;
      spnASFontSize.Value := FontSize;
      cbnASFontColor.ButtonColor := TColor(FontColor);
      spnASPositionX.Value := X;
      spnASPositionY.Value := Y;
      spnASWidth.Value := W;
      spnASHeight.Value := H;
      with cboASAlignment.Items do
      begin
        Add(lngfoCenter);
        Add(lngfoLeft);
        Add(lngfoRight);
      end;
      cboASAlignment.ItemIndex := Alignment;
    end;
    // Cavena 890
    with Subtitles.FormatProperties^.Cavena890 do
    begin
      edtCavenaTranslatedTitle.Text := TranslatedTitle;
      edtCavenaOriginalTitle.Text := OriginalTitle;
      edtCavenaTranslator.Text := Translator;
      edtCavenaComment.Text := Comments;
      cboCavenaLanguage.ItemIndex := GetCavena890LangIndex(PrimaryLanguage);
      tedCavenaTCStart.Value := StringToTime(StartTime, False, GetFPS);
    end;
    // D-Cinema (Interop and SMPTE)
    with Subtitles.FormatProperties^.DCinema do
    begin
      edtDCTitle.Text := Title;
      spnDCReel.MinValue := 1;
      spnDCReel.Value := ReelNumber;
      edtDCLanguage.Text := Language;
      edtDCFont.Text := FontURI;
      spnDCFontSize.MinValue := 1;
      spnDCFontSize.Value := FontSize;
      cbnDCFontColor.ButtonColor := DCColorToColor(FontColor);
      with cboDCEffect.Items do
      begin
        Add('none');
        Add('border');
        Add('shadow');
      end;
      cboDCEffect.ItemIndex := Effect;
      cbnDCEffectColor.ButtonColor := DCColorToColor(EffectColor);
      spnDCVPosition.Value := VPosition;
      spnDCLineSpacing.MinValue := 1;
      spnDCLineSpacing.Value := LineSpacing;
      spnDCFadeUp.Value := FadeUpTime;
      spnDCFadeDown.Value := FadeDownTime;
    end;
    // DVD Subtitle
    with Subtitles.FormatProperties^.DVDSubtitle do
    begin
      edtDVDTitle.Text := DVDTitle;
      edtDVDAuthor.Text := Author;
      edtDVDInfo.Text := Info;
      edtDVDWeb.Text := Web;
      cboDVDLanguage.ItemIndex := GoogleGetLanguageIndex(Language)-1;
    end;
    // EBU
    with Subtitles.FormatProperties^.EBU do
    begin
      with cboEBUDFC.Items do
      begin
        Add('STL25.01');
        Add('STL30.01');
      end;

      with cboEBUDSC.Items do
      begin
        Add(lngfoUndefined);
        Add(lngfoOpenSubtitling);
        Add(lngfoLevel1Teletext);
        Add(lngfoLevel2Teletext);
      end;

      case DisplayStandardCode of
        $30: i:= 1;
        $31: i:= 2;
        $32: i:= 3;
      else
        i := 0;
      end;

      with cboEBUCCT.Items do
      begin
        Add(lngfoLatin);
        Add(lngfoLatinCyrillic);
        Add(lngfoLatinArabic);
        Add(lngfoLatinGreek);
        Add(lngfoLatinHebrew);
      end;

      cboEBUDFC.ItemIndex := DiskFormatCode;
      cboEBUDSC.ItemIndex := i;
      cboEBUCCT.ItemIndex := StrToIntDef(CharCodeTableNumber, 0);
      edtEBUCPN.Text := CodePageNumber;
      edtEBULC.Text := LanguageCode;
      edtEBUCO.Text := CountryOrigin;
      spnEBUNDC.Value := MaxNumberDisplayableChars.ToInteger;
      spnEBUNDR.Value := MaxNumberDisplayableRows.ToInteger;
    end;
    // iTunes Timed Text: only the subtitle languages of Final Cut Pro
    with Subtitles.FormatProperties^.ITunesTimedText do
    begin
      cboITTLanguage.Items.BeginUpdate;
      cboITTLanguage.Items.Clear;
      for i := 0 to High(ITTLanguages) do
        cboITTLanguage.Items.Add(ITTLanguages[i].Name);
      cboITTLanguage.Items.EndUpdate;
      FITTOtherLanguage := '';
      if Trim(Language).IsEmpty then
        cboITTLanguage.ItemIndex := ITTLanguageIndex('en')
      else if ITTLanguageIndex(Language) >= 0 then
        cboITTLanguage.ItemIndex := ITTLanguageIndex(Language)
      else
      begin
        // a code from a file that is not in the list: shown as is, so it's
        // kept when saving
        FITTOtherLanguage := Trim(Language);
        cboITTLanguage.ItemIndex := cboITTLanguage.Items.Add(FITTOtherLanguage);
      end;
      cboITTLanguage.OnSelect := @cboITTLanguageSelect;
      cboITTLanguageSelect(NIL);
    end;
    // Timed Text (TTML, Netflix): any BCP 47 tag can be typed
    with Subtitles.FormatProperties^.TimedText do
    begin
      FillCultureTStrings(cboTTLanguage.Items);
      FTTOtherLanguage := '';
      if not GetCultureDisplayName(Language).IsEmpty then
        cboTTLanguage.ItemIndex := GetCultureIndex(Language.Replace('_', '-'))
      else
      begin
        // a code that is not in the list (from the file, like es-419 or en):
        // shown as is, so it's kept when saving
        FTTOtherLanguage := Trim(Language);
        if FTTOtherLanguage.IsEmpty then FTTOtherLanguage := 'en';
        cboTTLanguage.ItemIndex := cboTTLanguage.Items.Add(FTTOtherLanguage);
      end;
      cboTTLanguage.OnSelect := @cboTTLanguageSelect;
      cboTTLanguageSelect(NIL);
    end;
    // WebVTT
    with Subtitles.FormatProperties^.WebVTT do
    begin
      chkVTTWriteCueIdentifiers.Checked := WriteCueIdentifiers;
      chkVTTVoiceColors.Checked := VoiceColors;
      chkVTTUseXTIMESTAMP.Checked := UseXTIMESTAMP;
      spnVTTMPEGTS.Value := MPEGTS;
      tedVTTLOCAL.Value := LOCAL;
    end;
  finally

  end;

  cboFormatsSelect(NIL);

  {$IFNDEF WINDOWS}
  PrepareCustomControls(Self);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  frmFormatProperties := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.btnApplyClick(Sender: TObject);
begin
  // Advanced Subtitles
  with Subtitles.FormatProperties^.AdvancedSubtitles do
  begin
    Language := GoogleCultureInfo[cboASLanguage.ItemIndex+1].DisplayName;
    FontName := edtASFontName.Text;
    FontSize := spnASFontSize.Value;
    FontColor := Integer(cbnASFontColor.ButtonColor);
    X := spnASPositionX.Value;
    Y := spnASPositionY.Value;
    W := spnASWidth.Value;
    H := spnASHeight.Value;
    Alignment := cboASAlignment.ItemIndex;
  end;
  // Cavena 890
  with Subtitles.FormatProperties^.Cavena890 do
  begin
    TranslatedTitle := edtCavenaTranslatedTitle.Text;
    OriginalTitle := edtCavenaOriginalTitle.Text;
    Translator := edtCavenaTranslator.Text;
    Comments := edtCavenaComment.Text;
    PrimaryLanguage := LanguageId[cboCavenaLanguage.ItemIndex].Hex;
    StartTime := TimeToString(tedCavenaTCStart.Value, 'hh:mm:ss:ff', GetFPS);
  end;
  // D-Cinema (Interop and SMPTE)
  with Subtitles.FormatProperties^.DCinema do
  begin
    Title := edtDCTitle.Text;
    ReelNumber := spnDCReel.Value;
    Language := edtDCLanguage.Text;
    FontURI := edtDCFont.Text;
    FontSize := spnDCFontSize.Value;
    FontColor := ColorToDCColor(cbnDCFontColor.ButtonColor);
    Effect := Max(0, cboDCEffect.ItemIndex);
    EffectColor := ColorToDCColor(cbnDCEffectColor.ButtonColor);
    VPosition := spnDCVPosition.Value;
    LineSpacing := spnDCLineSpacing.Value;
    FadeUpTime := spnDCFadeUp.Value;
    FadeDownTime := spnDCFadeDown.Value;
  end;
  // DVD Subtitle
  with Subtitles.FormatProperties^.DVDSubtitle do
  begin
    DVDTitle := edtDVDTitle.Text;
    Author := edtDVDAuthor.Text;
    Info := edtDVDInfo.Text;
    Web := edtDVDWeb.Text;
    Language := GoogleCultureInfo[cboDVDLanguage.ItemIndex+1].CultureName;
  end;
  // EBU
  with Subtitles.FormatProperties^.EBU do
  begin
    case cboEBUDSC.ItemIndex of
      1: DisplayStandardCode := $30;
      2: DisplayStandardCode := $31;
      3: DisplayStandardCode := $32;
    else
      DisplayStandardCode := 0;
    end;
    DiskFormatCode := cboEBUDFC.ItemIndex;
    CharCodeTableNumber := cboEBUCCT.ItemIndex.ToString;
    CodePageNumber := edtEBUCPN.Text;
    LanguageCode := edtEBULC.Text;
    CountryOrigin := edtEBUCO.Text;
    MaxNumberDisplayableChars := spnEBUNDC.Value.ToString;
    MaxNumberDisplayableRows := spnEBUNDR.Value.ToString;
  end;
  // Timed Text
  with Subtitles.FormatProperties^.TimedText do
  begin
    Language := GetTTLanguage;
  end;
  // iTunes Timed Text
  with Subtitles.FormatProperties^.ITunesTimedText do
  begin
    Language := GetITTLanguage;
  end;
  // WebVTT
  with Subtitles.FormatProperties^.WebVTT do
  begin
    WriteCueIdentifiers := chkVTTWriteCueIdentifiers.Checked;
    VoiceColors := chkVTTVoiceColors.Checked;
    UseXTIMESTAMP := chkVTTUseXTIMESTAMP.Checked;
    MPEGTS := spnVTTMPEGTS.Value;
    LOCAL := tedVTTLOCAL.Value;
  end;

  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.FillComboWithFormatProperties;
begin
  with cboFormats.Items do
  begin
    BeginUpdate;
    Clear;
    Add(FormatToName(sfAdvancedSubtitles));
    Add(FormatToName(sfCavena890));
    Add('D-Cinema (Interop, SMPTE)');
    Add(FormatToName(sfDVDSubtitle));
    Add(FormatToName(sfEBU));
    Add(FormatToName(sfITunesTimedText));
    Add('Timed Text (TTML, Netflix)');
    Add(FormatToName(sfWebVTT));
    EndUpdate;
  end;
  cboFormats.ItemIndex := 0;
end;

// -----------------------------------------------------------------------------

function TfrmFormatProperties.GetTTLanguage: String;
begin
  if (cboTTLanguage.ItemIndex < 0) or (not FTTOtherLanguage.IsEmpty and
    (cboTTLanguage.ItemIndex = cboTTLanguage.Items.Count-1)) then
    Result := FTTOtherLanguage
  else
    Result := GetCultureName(cboTTLanguage.ItemIndex);

  if Result.IsEmpty then
    Result := 'en';
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.cboTTLanguageSelect(Sender: TObject);
begin
  lblTTLanguageHint.Caption := 'xml:lang="' + GetTTLanguage + '"';
end;

// -----------------------------------------------------------------------------

function TfrmFormatProperties.GetITTLanguage: String;
begin
  if (cboITTLanguage.ItemIndex >= 0) and (cboITTLanguage.ItemIndex <= High(ITTLanguages)) then
    Result := ITTLanguages[cboITTLanguage.ItemIndex].Code
  else
    Result := FITTOtherLanguage;

  if Result.IsEmpty then
    Result := 'en';
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.cboITTLanguageSelect(Sender: TObject);
begin
  lblITTLanguageHint.Caption := 'xml:lang="' + GetITTLanguage + '"';
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.SetLayoutPage(const APage: TUWLayout);
var
  C: TComponent;
begin
  for C in Self do
    if (C is TUWLayout) then
      if TUWLayout(C) = APage then
      begin
        // at 96 DPI, the pages were placed over other controls with more scaling
        TUWLayout(C).Left := Scale96ToForm(8);
        TUWLayout(C).Top  := Scale96ToForm(40);
        TUWLayout(C).Show;
      end
      else
        TUWLayout(C).Hide;
end;

// -----------------------------------------------------------------------------

procedure TfrmFormatProperties.cboFormatsSelect(Sender: TObject);
begin
  case cboFormats.ItemIndex of
    0: SetLayoutPage(lyoAdvancedSubtitles);
    1: SetLayoutPage(lyoCavena890);
    2: SetLayoutPage(lyoDCinema);
    3: SetLayoutPage(lyoDVDSubtitle);
    4: SetLayoutPage(lyoEBU);
    5: SetLayoutPage(lyoITT);
    6: SetLayoutPage(lyoTimedText);
    7: SetLayoutPage(lyoWebVTT);
  end;
end;

// -----------------------------------------------------------------------------

end.

