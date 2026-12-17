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

unit formWizard;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  UWLayout, UWRadioButton, LCLTranslator, procLocalize, UWSystem.Globalization;

type

  { TfrmWizard }

  TfrmWizard = class(TForm)
    btnDownloadFFMPEG: TButton;
    btnDownloadWhisper: TButton;
    btnDownloadFasterWhisper: TButton;
    btnDownloadYTDLP: TButton;
    btnNext: TButton;
    btnDownload: TButton;
    btnPrevious: TButton;
    btnCancel: TButton;
    cboLanguage: TComboBox;
    cboTimeCode: TComboBox;
    imgLayout0: TImage;
    imgLayout1: TImage;
    imgLayout2: TImage;
    imgLogo: TImage;
    lblFasterWhisper: TLabel;
    lblFasterWhisper_Hint: TLabel;
    lblFFMPEG_Hint: TLabel;
    lblLanguage: TLabel;
    lbllibMPV_Hint: TLabel;
    lblChooseLayout: TLabel;
    lblWhisper_Hint: TLabel;
    lblWhisperStatus: TLabel;
    lblWhisper: TLabel;
    lblFasterWhisperStatus: TLabel;
    lblYTDLP_Hint: TLabel;
    lblYTDLPStatus: TLabel;
    lblYTDLP: TLabel;
    lblLibMPVStatus: TLabel;
    lblFFMPEGStatus: TLabel;
    lblFFMPEG: TLabel;
    lblRequiredFiles: TLabel;
    lbllibMPV: TLabel;
    lblExperience: TLabel;
    lblWelcome: TLabel;
    lyoPage0: TUWLayout;
    lyoPage1: TUWLayout;
    lyoPage2: TUWLayout;
    rdoLayout0: TUWRadioButton;
    rdoLayout1: TUWRadioButton;
    rdoLayout2: TUWRadioButton;
    procedure btnDownloadClick(Sender: TObject);
    procedure btnDownloadFFMPEGClick(Sender: TObject);
    procedure btnDownloadYTDLPClick(Sender: TObject);
    procedure btnDownloadWhisperClick(Sender: TObject);
    procedure btnDownloadFasterWhisperClick(Sender: TObject);
    procedure btnNextClick(Sender: TObject);
    procedure btnPreviousClick(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure cboLanguageChange(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FIndex: Integer;
    FLngList: TStrings;
    FReopened: Boolean; // opened from the menu, not on first start
    FFinished: Boolean; // closed from the last page, not cancelled
    FOldLanguage: String; // restored when cancelled
    procedure SetPageStep(const AForward: Boolean = True);
    function CheckState_libMPV: Boolean;
    function CheckState_ytdlp: Boolean;
    function CheckState_ffmpeg: Boolean;
    function CheckState_whispercpp: Boolean;
    function CheckState_fasterwhisper: Boolean;
  public
  end;

// -----------------------------------------------------------------------------

var
  frmWizard: TfrmWizard;
  // the wizard was already shown in this session: reopened from the menu
  // before the settings file is written (on close) is not a first start
  WizardShown: Boolean = False;

implementation

uses
  procTypes, procWorkspace, procConfig, procColorTheme, formDownload,
  UWSystem.SysUtils, UWSpellcheck.Hunspell, formMain, procDialogs,
  formCustomQuestionDlg, DynLibs{$IFDEF DARWIN}, BaseUnix{$ENDIF};

{$R *.lfm}

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

// the legacy libmpv for the systems that the current one doesn't support:
// Windows before 10 and macOS before 10.15 (Darwin 19)
function GetLibMPVURL: String;
{$IFDEF MSWINDOWS}
type
  TOSVersionInfoW = record
    dwOSVersionInfoSize, dwMajorVersion, dwMinorVersion, dwBuildNumber, dwPlatformId: DWord;
    szCSDVersion: array[0..127] of WideChar;
  end;
  TRtlGetVersion = function(var AInfo: TOSVersionInfoW): LongInt; stdcall;
var
  h: TLibHandle;
  f: TRtlGetVersion;
  vi: TOSVersionInfoW;
{$ENDIF}
{$IFDEF DARWIN}
var
  u: UtsName;
  r: String;
{$ENDIF}
begin
  Result := URL_LIBMPV;
  {$IFDEF MSWINDOWS}
  {$IFNDEF CPUAARCH64}
  // RtlGetVersion gives the real version, GetVersionEx depends on the manifest
  h := LoadLibrary('ntdll.dll');
  if h <> NilHandle then
  try
    f := TRtlGetVersion(GetProcAddress(h, 'RtlGetVersion'));
    FillChar(vi, SizeOf(vi), 0);
    vi.dwOSVersionInfoSize := SizeOf(vi);
    if Assigned(f) and (f(vi) = 0) and (vi.dwMajorVersion < 10) then
      Result := URL_LIBMPV_LEGACY;
  finally
    FreeLibrary(h);
  end;
  {$ENDIF}
  {$ENDIF}
  {$IFDEF DARWIN}
  if fpUname(u) = 0 then
  begin
    r := PChar(@u.release[0]);
    if StrToIntDef(Copy(r, 1, Pos('.', r)-1), 99) < 19 then
      Result := URL_LIBMPV_LEGACY;
  end;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

{ TfrmWizard }

// -----------------------------------------------------------------------------

procedure TfrmWizard.FormCreate(Sender: TObject);
begin
  FLngList  := TStringList.Create;
  FIndex    := 0;
  // before, only the settings file was checked: reopened before closing Tero
  // for the first time it acted as a first start, the layout options were
  // not set from the current one and layout 0 was applied on close
  FReopened := FileExists(SettingsFileName) or WizardShown;
  WizardShown := True;
  FFinished := False;
  FOldLanguage := AppOptions.GUILanguage;
  // reopened from the menu it can be cancelled (button, Esc or the close
  // button of the window), without changing anything; on first start the
  // steps must be done
  btnCancel.Visible := FReopened;
  if FReopened then
    BorderIcons := [biSystemMenu];

  btnDownloadYTDLP.Caption   := btnDownload.Caption;
  btnDownloadFFMPEG.Caption  := btnDownload.Caption;
  btnDownloadWhisper.Caption := btnDownload.Caption;

  {$IFDEF LINUX}
  // libmpv and ffmpeg come from the distro packages
  btnDownload.Visible              := False;
  btnDownloadFFMPEG.Visible        := False;
  {$IFNDEF CPUX86_64}
  // UW_WhisperCPP has aarch64 builds, UW_FasterWhisper is x86_64 only
  btnDownloadFasterWhisper.Visible := False;
  {$ENDIF}
  {$ENDIF};

  {$IFDEF DARWIN}
  // yt-dlp needs macOS 10.15 or newer: on older systems (the legacy Intel
  // build) it can't work, so it isn't offered for download (#519)
  if not IsMacOSAtLeast(10, 15) then
  begin
    lblYTDLP.Visible         := False;
    lblYTDLPStatus.Visible   := False;
    lblYTDLP_Hint.Visible    := False;
    btnDownloadYTDLP.Visible := False;
    // FFmpeg goes up, below libmpv
    lblFFMPEG.AnchorSideTop.Control := lbllibMPV_Hint;
  end;
  {$ENDIF}

  CheckState_libMPV;
  CheckState_ytdlp;
  CheckState_ffmpeg;
  CheckState_whispercpp;
  CheckState_fasterwhisper;

  lblLanguage.Visible := False;
  cboLanguage.Visible := False;

  // first start: suggest the OS language, otherwise keep the current one
  if not FReopened then
    AppOptions.GUILanguage := LanguageIDFromFileName(LanguageFileName(True));
  FillComboWithLanguages(cboLanguage, FLngList);
  cboTimeCode.Items.Add('');
  cboTimeCode.Items.Add('');
  cboLanguageChange(NIL);
  // SMPTE [HH:MM:SS:FF] is listed first and preselected on first start
  // (default WorkMode is wmFrames), Media [HH:MM:SS.ZZZ] remains available
  if Workspace.WorkMode = wmTime then
    cboTimeCode.ItemIndex := 1
  else
    cboTimeCode.ItemIndex := 0;

  if FReopened then
  begin
    rdoLayout0.Checked := (Workspace.Layout = 0);
    rdoLayout1.Checked := (Workspace.Layout = 1);
    rdoLayout2.Checked := (Workspace.Layout = 2);
  end;

  {$IFNDEF WINDOWS}
  PrepareCustomControls(Self);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.FormClose(Sender: TObject; var CloseAction: TCloseAction);
var
  i : Integer;
begin
  CloseAction := caFree;

  // cancelled (reopened from the menu and closed before the last page):
  // nothing changes, the language was changed while choosing it
  if FReopened and not FFinished then
  begin
    if AppOptions.GUILanguage <> FOldLanguage then
    begin
      AppOptions.GUILanguage := FOldLanguage;
      SetGUILanguage;
    end;
    FLngList.Free;
    frmWizard := NIL;
    Exit;
  end;

  if rdoLayout1.Checked then
    Workspace.Layout := 1
  else if rdoLayout2.Checked then
    Workspace.Layout := 2
  else
    Workspace.Layout := 0;

  SetWorkspaceLayout(Workspace.Layout);

  // item 0 = SMPTE [HH:MM:SS:FF], item 1 = Media [HH:MM:SS.ZZZ]
  if cboTimeCode.ItemIndex = 1 then
  begin
    if Workspace.WorkMode <> wmTime then
      SetWorkMode(wmTime);
  end
  else
  begin
    if Workspace.WorkMode <> wmFrames then
      SetWorkMode(wmFrames);
  end;

  // don't replace the dictionary chosen by the user when reopened
  if not FReopened and (AppOptions.HunspellLanguage <> AppOptions.GUILanguage) and FileExists(DictionaryFileName(AppOptions.GUILanguage, '.dic')) and FileExists(DictionaryFileName(AppOptions.GUILanguage, '.aff')) then
  begin
    AppOptions.HunspellLanguage := AppOptions.GUILanguage;
    UpdateStatusBar(True);
    LoadHunspellDictionary(AppOptions.HunspellLanguage);

    with frmMain do
      for i := 0 to popDictionaries.Items.Count-1 do
        popDictionaries.Items[i].Checked := (AppOptions.HunspellLanguage = GetDictionaryNameFromCaption(popDictionaries.Items[i].Caption));
  end;

  FLngList.Free;
  frmWizard := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnCancelClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.FormShow(Sender: TObject);
var
  png: TPortableNetworkGraphic;
begin
  CheckColorTheme(Self);
  png := TPortableNetworkGraphic.Create;
  try
    if ColorThemeInstance.GetRealColorMode = cmDark then
    begin
      png.LoadFromLazarusResource('terosubtitler_dark');
      imgLogo.Picture.Graphic := png;
      png.LoadFromLazarusResource('guilayout0_dark');
      imgLayout0.Picture.Graphic := png;
      png.LoadFromLazarusResource('guilayout1_dark');
      imgLayout1.Picture.Graphic := png;
      png.LoadFromLazarusResource('guilayout2_dark');
      imgLayout2.Picture.Graphic := png;
    end
    else
    begin
      png.LoadFromLazarusResource('terosubtitler');
      imgLogo.Picture.Graphic := png;
      png.LoadFromLazarusResource('guilayout0');
      imgLayout0.Picture.Graphic := png;
      png.LoadFromLazarusResource('guilayout1');
      imgLayout1.Picture.Graphic := png;
      png.LoadFromLazarusResource('guilayout2');
      imgLayout2.Picture.Graphic := png;
    end;
  finally
    png.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.SetPageStep(const AForward: Boolean = True);
var
  i: Integer;
begin
  if AForward then
    Inc(FIndex)
  else
    Dec(FIndex);

  if FIndex = 3 then
  begin
    FFinished := True;
    Close;
    Exit;
  end;

  for i := 0 to ControlCount-1 do
    if Controls[i] is TUWLayout then
      with TUWLayout(Controls[i]) do
      begin
        if Tag = FIndex then
          Visible := True
        else
          Visible := False
      end;

  btnPrevious.Visible := (FIndex > 0);
  lblLanguage.Visible := btnPrevious.Visible;
  cboLanguage.Visible := lblLanguage.Visible;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnNextClick(Sender: TObject);
begin
  SetPageStep;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnPreviousClick(Sender: TObject);
begin
  SetPageStep(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.cboLanguageChange(Sender: TObject);

  procedure FixStateLang(const ALabel: TLabel);
  begin
    ALabel.Caption := iff(ALabel.Tag = 1, lngSuccess, lngNotLocated);
  end;

var
  langs : TStringArray;
  currIdx : Integer;
begin
  langs := FLngList.Strings[cboLanguage.ItemIndex].Split([';']);
  if Length(langs) > 0 then
    AppOptions.GUILanguage := langs[0]
  else
    AppOptions.GUILanguage := 'en_US';

  currIdx := cboTimeCode.ItemIndex;
  SetGUILanguage;

  if lngwizLanguage <> 'Language' then
    lblLanguage.Caption := 'Language / ' + lngwizLanguage
  else
    lblLanguage.Caption := lngwizLanguage;

  btnCancel.Caption := lngbtnCancel;

  cboTimeCode.Items[0] := lngHHMMSSFF;
  cboTimeCode.Items[1] := lngHHMMSSZZZ;
  cboTimeCode.ItemIndex := currIdx;

  FixStateLang(lblLibMPVStatus);
  FixStateLang(lblYTDLPStatus);
  FixStateLang(lblFFMPEGStatus);
  FixStateLang(lblWhisperStatus);
  FixStateLang(lblFasterWhisperStatus);
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnDownloadClick(Sender: TObject);
begin
  // an install: in the user folder, it may not exist yet
  ForceDirectories(libmpvFolder);
  ShowDownloadDialog(GetLibMPVURL, ConcatPaths([libmpvFolder, 'libmpv.zip']));
  {$IFDEF WINDOWS}
  // see TfrmMain.FormCreate
  if UserFilesOutsideApp and FileExists(libMPVFileName) then
    frmMain.MPV.Core.MPVFileName := libMPVFileName;
  {$ENDIF}
  CheckState_libMPV;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnDownloadYTDLPClick(Sender: TObject);
begin
  {$IFDEF WINDOWS}
  // the one configured (portable), except in the MSIX package and in an
  // install: always in its user folder (the settings may have the one of an
  // old install, in the read-only program folder)
  if not UserFilesOutsideApp then
    ShowDownloadDialog(URL_YTDLP, YTDLPFileName)
  else
  {$ENDIF}
  begin
    ForceDirectories(YTDLPFolder);
    ShowDownloadDialog(URL_YTDLP, ConcatPaths([YTDLPFolder, YTDLP_EXE]));
  end;
  if FileExists(ConcatPaths([YTDLPFolder, YTDLP_EXE])) then
  begin
    MakeFileExecutable(ConcatPaths([YTDLPFolder, YTDLP_EXE]));
    Tools.YTDLP := ConcatPaths([YTDLPFolder, YTDLP_EXE]);
    // yt-dlp needs a JavaScript runtime for YouTube
    if not FileExists(DenoFileName) then
      DownloadDeno;
    CheckState_ytdlp;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnDownloadFFMPEGClick(Sender: TObject);
begin
//  {$IFDEF DARWIN}
//  ShowDownloadDialog(StringReplace(URL_FFMPEG, '%cpu', GetCPUArchitectureString, []), ConcatPaths([ffmpegFolder, 'ffmpeg.zip']));
//  {$ELSE}
//  ShowDownloadDialog(URL_FFMPEG, ConcatPaths([ffmpegFolder, 'ffmpeg.zip']));
//  {$ENDIF}
  ForceDirectories(ffmpegFolder);
  ShowDownloadDialog(URL_FFMPEG, ConcatPaths([ffmpegFolder, 'ffmpeg.zip']));
  if FileExists(ConcatPaths([ffmpegFolder, FFMPEG_EXE])) then
  begin
    Tools.FFmpeg := ConcatPaths([ffmpegFolder, FFMPEG_EXE]);
    CheckState_ffmpeg;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnDownloadWhisperClick(Sender: TObject);
begin
  // the same download as Settings > Tools > Update (procConfig)
  if DownloadWhisperCPP then
    CheckState_whispercpp;
end;

// -----------------------------------------------------------------------------

procedure TfrmWizard.btnDownloadFasterWhisperClick(Sender: TObject);
begin
  if DownloadFasterWhisper then
    CheckState_fasterwhisper;
end;

// -----------------------------------------------------------------------------

function TfrmWizard.CheckState_libMPV: Boolean;
begin
  // libMPV
  if FileExists(libMPVFileName) then
  begin
    btnDownload.Enabled := False;
    lblLibMPVStatus.Caption := lngSuccess;
    lblLibMPVStatus.Tag := 1;
  end
  else
  begin
    btnDownload.Enabled := True;
    lblLibMPVStatus.Caption := lngNotLocated;
    lblLibMPVStatus.Tag := -1;
  end;
  Result := not btnDownload.Enabled;
end;

// -----------------------------------------------------------------------------

function TfrmWizard.CheckState_ytdlp: Boolean;
begin
  // yt-dlp, and Deno for YouTube (a yt-dlp of before is offered again to get it)
  if FileExists(YTDLPFileName) and FileExists(DenoFileName) then
  begin
    btnDownloadYTDLP.Enabled := False;
    lblYTDLPStatus.Caption := lngSuccess;
    lblYTDLPStatus.Tag := 1;
  end
  else
  begin
    btnDownloadYTDLP.Enabled := True;
    lblYTDLPStatus.Caption := lngNotLocated;
    lblYTDLPStatus.Tag := -1;
  end;
  Result := not btnDownloadYTDLP.Enabled;
end;

// -----------------------------------------------------------------------------

function TfrmWizard.CheckState_ffmpeg: Boolean;
begin
  // ffmpeg
  if FileExists(ffmpegFileName) then
  begin
    btnDownloadFFMPEG.Enabled := False;
    lblFFMPEGStatus.Caption := lngSuccess;
    lblFFMPEGStatus.Tag := 1;
  end
  else
  begin
    btnDownloadFFMPEG.Enabled := True;
    lblFFMPEGStatus.Caption := lngNotLocated;
    lblFFMPEGStatus.Tag := -1;
  end;
  Result := not btnDownloadFFMPEG.Enabled;
end;

// -----------------------------------------------------------------------------

function TfrmWizard.CheckState_whispercpp: Boolean;
begin
  // whisper.cpp
  if FileExists(WhisperFileName) then
  begin
    btnDownloadWhisper.Enabled := False;
    lblWhisperStatus.Caption := lngSuccess;
    lblWhisperStatus.Tag := 1;
  end
  else
  begin
    btnDownloadWhisper.Enabled := True;
    lblWhisperStatus.Caption := lngNotLocated;
    lblWhisperStatus.Tag := -1;
  end;
  Result := not btnDownloadWhisper.Enabled;
end;

// -----------------------------------------------------------------------------

function TfrmWizard.CheckState_fasterwhisper: Boolean;
begin
  // faster-whisper
  if FileExists(Tools.FasterWhisper) then
  begin
    btnDownloadFasterWhisper.Enabled := False;
    lblFasterWhisperStatus.Caption := lngSuccess;
    lblFasterWhisperStatus.Tag := 1;
  end
  else
  begin
    btnDownloadFasterWhisper.Enabled := True;
    lblFasterWhisperStatus.Caption := lngNotLocated;
    lblFasterWhisperStatus.Tag := -1;
  end;
  Result := not btnDownloadFasterWhisper.Enabled;
end;

// -----------------------------------------------------------------------------

end.

