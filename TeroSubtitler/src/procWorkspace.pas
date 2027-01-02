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

unit procWorkspace;

{$mode ObjFPC}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}

interface

uses
  Classes, StdCtrls, Controls, ComCtrls, SysUtils, Menus, Forms, procTypes,
  UWTimeEdit, UWMemo, UWSubtitleAPI, procColorTheme, ActnList, procConventions,
  procLocalize, UWSystem.TimeUtils, Dialogs, Types;

procedure CheckColorTheme(const AForm: TForm); overload;
procedure CheckColorTheme; overload;
procedure UpdateToolBarIconSize(const AReapply: Boolean = False);

procedure AddFPSToCombo(const FPS: Single; const Combo: TComboBox);
procedure FillComboWithLanguages(const Combo: TComboBox; const aLngList: TStrings);
procedure FillComboWithFPS(const Combo: TComboBox; const ADefault: TFPSInfo);
procedure FillComboWithEncodings(const Combo: TComboBox);
procedure FillComboWithFormats(const Combo: TComboBox);
procedure FillComboWithOCRScripts(const ACombo: TComboBox; const AIndex: Integer = 0);
procedure FillComboWithGoogleLanguages(const Combo: TCombobox; const Index: Integer = 0);
procedure FillItemsWithConventions(const AItems: TStrings; AProfiles: TProfiles = NIL);
procedure FillComboWithShortCutsPreset(const ACombo: TComboBox);
procedure FillComboWithWhisperEngines(const ACombo: TComboBox; const AIndex: Integer = 0);
procedure FillComboWithModels(const Combo: TComboBox);
procedure FillComboWithFasterModels(const Combo: TComboBox);
procedure FillComboWithCustomFormat(const Combo: TComboBox; const AExtension: String = '*.cft');
procedure FillWithDictionaries(const AParent: TComponent; const ACombo: TComboBox);
procedure FillMenuWithPlayRate(const AParent: TComponent);
procedure FillMenuWithLoopCount(const AParent: TComponent);
procedure FillMenuWithAudioStreams(const AParent: TComponent);
procedure FillComboWithAudioStreams(const ACombo: TComboBox);
procedure FillMenuWithUnicodeChars(const AParent: TComponent);
procedure FillMenuWithSilentZone(const AParent: TComponent);
procedure CheckMenuItemOnly(const AItem: TMenuItem);

function IsWorkAreaEnabled: Boolean;
procedure UpdateMediaAudioControls;
procedure EnableWorkArea(const AValue: Boolean = True);
procedure EnableActionsByTag(const ATags: array of Integer; const AValue: Boolean);
// a long task in a dialog (Audio to text, shot change detection): the menus
// of the main window are greyed and its actions (also by shortcut) don't run
// until it ends. The dialog is modal, but the main menu could still be used
// (e.g. Media > Close while transcribing)
procedure SetMainMenuBusy(const ABusy: Boolean);
procedure EnableTimerAutoBackup(const AValue: Boolean = True);
procedure SetViewMode(const AViewMode: TViewMode);
procedure SetTranslatorMode(const AValue: Boolean);
procedure SetWorkspaceLayout(const AIndex: Byte = 0);
procedure SetVideoPreview(const AValue: Boolean);
procedure SetWaveformPreview(const AValue: Boolean);
procedure SetDockVideoWindow(const AValue: Boolean);
procedure SetDockWaveformWindow(const AValue: Boolean);
function GetTimeEditMode: TUWTimeEditMode;
procedure SetTimeFPStoTimeEditCtrls;
procedure SetWorkMode(const Mode: TWorkMode; const AUpdate: Boolean = True);
procedure SetSMPTEMode(const AValue: Boolean);

procedure FocusMemo(const SelectText: Boolean = True);
function GetMemoFocused: TUWMemo;
function GetMemoWordUnderCaret(const Memo: TUWMemo; const SelectWord: Boolean = False): String;
function GetMemoFocusedCaretLineY: Integer;
function GetFPSFromString(const AValue: String; const ADefault: Double): Double;
function GetInputFPS: Single;
function GetInputFPSInfo: TFPSInfo;
function GetFPS(const FPS: TFPSInfo): Double; overload;
function GetFPS: Double; overload;
function GetFPSInfo: TFPSInfo;
function GetDefPause: Integer;

function FPSInfoToIndex(const FPSInfo: TFPSInfo): Integer;

function GetTimeEditFocused: TUWTimeEdit;
procedure SetFocusTimeEdit(const ATag: Byte);
procedure SetActor;

procedure UpdateVideoLengthString;
procedure UpdateMuteIcon;

procedure GetTranslationMemoryAtIndex(const Index: Integer);
procedure CheckForTranslationMemory(const AIndex: Integer);
procedure CheckForTerminology(const AIndex: Integer);
procedure CloseTranslationMemory;
procedure CloseTerminology;

procedure RefreshAppTitle;

procedure SetStatusBarText(const AText: String; const APanelIndex: Integer = 0; const AUseTimer: Boolean = True);

procedure DoAutoCheckErrors(const AAll: Boolean = True; const ARefresh: Boolean = False);

procedure UpdateStatusBar(const AUpdateDictionary: Boolean = False);
procedure UpdateCPSAndTexts(const AIndex: Integer);
procedure UpdateValuesForSubtitle(const AIndex: Integer);
procedure UpdateTimeValuesForSelection;
procedure DoBeep;
procedure UpdateValues(const AInvalidate: Boolean = False);

var
  CoolBarsFirstStart: Boolean = False; // no settings file, autosize the bands

procedure SetCoolBarMinWidth(const ACoolbar: TCoolbar; const AAutosize: Boolean = False);
procedure FitCoolBars;
procedure UpdateCoolBar(const ACoolbar: TCoolbar; const ABandFromControl: TControl; const AVisible: Boolean);

procedure ShowCustomHint(const Text: String);

{$IFNDEF WINDOWS}
procedure PrepareCustomControls(const AForm: TForm);
{$ENDIF}

// -----------------------------------------------------------------------------

implementation

uses
  procVST, procConfig, procDialogs, formMain, procIcons, formVideo, formWaveform,
  procSubtitle, procUnDockVideoControls, UWSystem.Globalization, FileUtil,
  UWSystem.SysUtils, UWSystem.StrUtils, UWSystem.Encoding,
  UWSubtitleAPI.Formats, MPVPlayer, MPVPlayer.Core, character, LazUTF8, formTranslationMemory,
  UWSubtitleAPI.Tags, UWTranslateAPI.Google, procTranscription,
  formCustomQuestionDlg, formTBX, procVST_Loops, procMPV, procFiles, procArrowKeys
  {$IFNDEF WINDOWS}, UWCheckBox, UWRadioButton, UWLayout{$ENDIF}
  {$IFDEF DARWIN}, CocoaAll{$ENDIF};

// -----------------------------------------------------------------------------

procedure CheckColorTheme(const AForm: TForm);
begin
  with frmMain do
    ColorThemeInstance.Apply(AForm, ColorThemeInstance.ColorMode, ImageList_Dark, ImageList_Default);
  // [macOS] the arrow keys in its lists without the beep (the main window
  // has its own, TfrmMain.VSTWindowProc), see procArrowKeys
  if AForm <> frmMain then
    FixArrowKeysBeep(AForm);
end;

// -----------------------------------------------------------------------------

procedure CheckColorTheme;
begin
  with frmMain do
    ColorThemeInstance.Apply(ColorThemeInstance.ColorMode, ImageList_Dark, ImageList_Default);
end;

// -----------------------------------------------------------------------------

// the toolbar icons with the size of the settings (see procIcons); with
// AReapply the theme is applied again and the bands of the coolbars fitted
procedure UpdateToolBarIconSize(const AReapply: Boolean = False);
begin
  if AReapply and (AppOptions.ToolBarIconSize = ToolBarIconSize) then Exit;

  with frmMain do
    SetToolBarIconSize(frmMain, ImageList_Default, ImageList_Dark,
      AppOptions.ToolBarIconSize, IncludeTrailingPathDelimiter(IconsFolder) + 'svg');

  if AReapply then
  begin
    CheckColorTheme;
    // the bands autosized for the new buttons, with the layout done
    CoolBarsFirstStart := True;
    Application.QueueAsyncCall(@frmMain.DoFitCoolBars, 0);
  end;
end;

// -----------------------------------------------------------------------------

procedure AddFPSToCombo(const FPS: Single; const Combo: TComboBox);
var
  FPSStr : String;
  Index  : Integer;
begin
  if FPS > 0 then
  begin
    FPSStr := SingleToStr(FPS, FormatSettings);
    Index := Combo.Items.IndexOf(FPSStr);
    if (Index = -1) and (FPSStr <> '') then
      Combo.ItemIndex := Combo.Items.Add(FPSStr);
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithLanguages(const Combo: TComboBox; const aLngList: TStrings);
var
  SearchRec: TSearchRec;
  Index: Integer = 0;
  x: Integer;
  FileName: String;
  poLangID: String;
  poLangName: String;
begin
  if SysUtils.FindFirst(LanguageFolder + AppNameD + '*.po', faAnyFile, SearchRec) = 0 then
  try
    Combo.Items.BeginUpdate;
    repeat
      FileName := LanguageFolder + SearchRec.Name;
      poLangID := GetPOLanguage(FileName);
      // without "Language:" in the header, use the one of the file name
      if poLangID.IsEmpty then
        poLangID := LanguageIDFromFileName(FileName);
      poLangName := GetPOLanguageNameFromID(poLangID);
      // unknown culture (e.g. only "sl"): show the id instead of nothing
      if poLangName.IsEmpty then
        poLangName := poLangID;
      aLngList.Add(poLangID + ';' + poLangName);
      x := Combo.Items.Add(poLangName);
      if poLangID = AppOptions.GUILanguage then
        Index := x;
    until FindNext(SearchRec) <> 0;
    Combo.ItemIndex := Index;
    Combo.Items.EndUpdate;
  finally
    FindClose(SearchRec);
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithFPS(const Combo: TComboBox; const ADefault: TFPSInfo);
var
  i: Byte;
  s: String;
begin
  with Combo, AppOptions do
  begin
    Items.BeginUpdate;
    Clear;
    for i := 0 to Length(DefFPSList)-1 do
    begin
      s := SingleToStr(DefFPSList[i].FPS, FormatSettings);
      if DefFPSList[i].Mode = tcDF then s += ' ' + lngDropFrame;
      Items.Add(s);
    end;

    ItemIndex := FPSInfoToIndex(ADefault); //ADefault; Items.IndexOf(SingleToStr(ADefault, FormatSettings));

    Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithEncodings(const Combo: TComboBox);
var
  i: Byte;
begin
  with Combo do
  begin
    Items.BeginUpdate;
    Clear;
    for i := 0 to MaxEncodings-1 do
      Items.Add(Format('%d: %s', [Encodings[i].CPID, Encodings[i].CPName]));

    ItemIndex := Items.Count-1;
    Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithFormats(const Combo: TComboBox);
var
  Formats: TStrings;
begin
  with Combo do
  begin
    Items.BeginUpdate;
    Clear;
    Formats := NIL;
    AddFormatsToStrings(Formats);
    try
      Items.Assign(Formats);
    finally
      Formats.Free;
    end;
    ItemIndex := Integer(Workspace.DefFormat)-1;
    Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithOCRScripts(const ACombo: TComboBox; const AIndex: Integer = 0);
var
  SearchRec : TSearchRec;
begin
  ACombo.Items.BeginUpdate;
  try
    if FindFirst(OCRFolder + '*.ocr', faAnyFile, SearchRec) = 0 then
    try
      repeat
          ACombo.Items.Add(ChangeFileExt(SearchRec.Name, ''));
      until FindNext(SearchRec) <> 0;
    finally
      FindClose(SearchRec);
    end;
  finally
    if ACombo.Items.Count > 0 then ACombo.ItemIndex := AIndex;
    ACombo.Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithGoogleLanguages(const Combo: TCombobox; const Index: Integer = 0);
var
  i: Integer;
begin
  with Combo do
  begin
    Items.BeginUpdate;
    Clear;
    for i := 0 to MaxGoogleCultureCount-1 do
      Items.Add(GoogleCultureInfo[i].DisplayName);
    ItemIndex := Index;
    Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillItemsWithConventions(const AItems: TStrings; AProfiles: TProfiles = NIL);
var
  AFreeOnExit: Boolean;
begin
  if AProfiles = NIL then
  begin
    AProfiles   := TProfiles.Create(ConventionsFileName);
    AFreeOnExit := True;
  end
  else
    AFreeOnExit := False;

  try
    AProfiles.FillTStrings(AItems);
  finally
    if AFreeOnExit then
      AProfiles.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithShortCutsPreset(const ACombo: TComboBox);
var
  SearchRec : TSearchRec;
  i, x, f : Integer;
  d : String;
begin
  ACombo.Items.BeginUpdate;
  try
    i := -1;
    // the presets of the app and the ones of the user (macOS), once
    for f := 0 to 1 do
    begin
      if f = 0 then
        d := ShortCutFolder
      else if ShortCutUserFolder <> ShortCutFolder then
        d := ShortCutUserFolder
      else
        Break;
      if FindFirst(IncludeTrailingPathDelimiter(d) + '*.key', faAnyFile, SearchRec) = 0 then
      try
        repeat
          if ACombo.Items.IndexOf(ChangeFileExt(SearchRec.Name, '')) < 0 then
          begin
            x := ACombo.Items.Add(ChangeFileExt(SearchRec.Name, ''));
            if SearchRec.Name = AppOptions.ShortCutPreset then
              i := x;
          end;
        until FindNext(SearchRec) <> 0;
      finally
        FindClose(SearchRec);
      end;
    end;
  finally
    if i > -1 then ACombo.ItemIndex := i;
    ACombo.Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithWhisperEngines(const ACombo: TComboBox; const AIndex: Integer = 0);
begin
  ACombo.Items.BeginUpdate;
  try
    ACombo.Items.Add('Whisper.CPP');
    ACombo.Items.Add('Faster-Whisper');
    ACombo.Items.Add(lngCustomEngine); // TWhisperEngine.CustomEngine
  finally
    ACombo.ItemIndex := AIndex;
    ACombo.Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithModels(const Combo: TComboBox);
var
  SearchRec: TSearchRec;
begin
  Combo.Items.Clear;
  if SysUtils.FindFirst(WhisperModelsFolder + '*.bin', faAnyFile, SearchRec) = 0 then
  try
    Combo.Items.BeginUpdate;
    repeat
      Combo.Items.Add(ChangeFileExt(SearchRec.Name, ''));
    until FindNext(SearchRec) <> 0;
  finally
    if Combo.Items.Count > 0 then
      Combo.ItemIndex := 0;
    Combo.Items.EndUpdate;
    FindClose(SearchRec);
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithFasterModels(const Combo: TComboBox);
var
  dir: TStrings;
  i, x: Integer;
begin
  dir := TStringList.Create;
  try
    with dir do
    begin
      FindAllDirectories(dir, WhisperModelsFolder, False);
      Combo.Items.Clear;

      if dir.Count > 0 then
      begin
        Combo.Items.BeginUpdate;

        for i := 0 to dir.Count-1 do
        begin
          x := Pos('faster-whisper-', dir[i]);
          if x > 0 then
            Combo.Items.Add(Copy(dir[i], x+15));
        end;

        Combo.ItemIndex := 0;
        Combo.Items.EndUpdate;
      end;
    end;
  finally
    dir.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithCustomFormat(const Combo: TComboBox; const AExtension: String = '*.cft');
var
  SearchRec: TSearchRec;
begin
  if SysUtils.FindFirst(CustomFormatFolder + AExtension, faAnyFile, SearchRec) = 0 then
  try
    Combo.Items.BeginUpdate;
    Combo.Items.Clear;
    repeat
      Combo.Items.Add(ChangeFileExt(SearchRec.Name, ''));
    until FindNext(SearchRec) <> 0;
  finally
    if Combo.Items.Count > 0 then
      Combo.ItemIndex := 0;
    Combo.Items.EndUpdate;
    FindClose(SearchRec);
  end;
end;

// -----------------------------------------------------------------------------

procedure FillWithDictionaries(const AParent: TComponent; const ACombo: TComboBox);
var
  SearchRec : TSearchRec;
  List      : TStringList;
  mnu       : TMenuItem;
  x, i, l   : Integer;
  s, s1     : String;
  Dir       : String;
  Names     : TStringList;
begin
  // the menu is filled again after adding a dictionary
  if AParent is TPopupMenu then
    (AParent as TPopupMenu).Items.Clear
  else if AParent is TMenuItem then
    (AParent as TMenuItem).Clear;
  if ACombo <> NIL then ACombo.Items.Clear;

  // collect captions first, FindFirst order depends on the file system
  List  := TStringList.Create;
  Names := TStringList.Create;
  try
    Names.Sorted := True;
    // the folders of the user and of the app, each dictionary once
    for Dir in DictionaryFolders do
      if FindFirst(Dir + '*.dic', faAnyFile, SearchRec) = 0 then
      try
        repeat
          s := ChangeFileExt(SearchRec.Name, '');
          if (Names.IndexOf(s) >= 0) or not FileExists(Dir + s + '.aff') then Continue;
          Names.Add(s);
          // use only the culture part (e.g. "pt_PT (pre-AO 1990)" -> "pt_PT")
          l := Pos(' ', s);
          if l > 0 then
            s1 := Copy(s, 1, l-1)
          else
            s1 := s;
          List.Add(Trim(GetCultureDisplayName(s1) + ' [' + s + ']'));
        until FindNext(SearchRec) <> 0;
      finally
        FindClose(SearchRec);
      end;

    List.Sort;

    for x := 0 to List.Count-1 do
    begin
      s1 := List[x];
      s  := GetDictionaryNameFromCaption(s1);

      if AParent <> NIL then
      begin
        mnu         := TMenuItem.Create(AParent);
        mnu.Name    := 'dic_' + IntToStr(x);
        mnu.Caption := s1;
        mnu.OnClick := @frmMain.DoDictionaryItemClick;
        mnu.Checked := (s = AppOptions.HunspellLanguage);

        if AParent is TPopupMenu then
          with AParent as TPopupMenu do
            Items.Add(mnu)
        else if AParent is TMenuItem then
          with AParent as TMenuItem do
            Add(mnu);
      end
      else if ACombo <> NIL then
      begin
        i := ACombo.Items.Add(s1);
        if s = AppOptions.HunspellLanguage then ACombo.ItemIndex := i;
      end;
    end;

    // Add dictionary... (any system: a .dic/.aff, or a LibreOffice .oxt)
    if AParent <> NIL then
    begin
      if List.Count > 0 then
      begin
        mnu         := TMenuItem.Create(AParent);
        mnu.Caption := '-';
        if AParent is TPopupMenu then
          (AParent as TPopupMenu).Items.Add(mnu)
        else if AParent is TMenuItem then
          (AParent as TMenuItem).Add(mnu);
      end;
      mnu         := TMenuItem.Create(AParent);
      mnu.Name    := 'dic_add';
      mnu.Caption := lngAddDictionary;
      mnu.OnClick := @frmMain.DoAddDictionaryClick;
      if AParent is TPopupMenu then
        (AParent as TPopupMenu).Items.Add(mnu)
      else if AParent is TMenuItem then
        (AParent as TMenuItem).Add(mnu);
    end;
  finally
    Names.Free;
    List.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillMenuWithPlayRate(const AParent: TComponent);
var
  i: Integer;
  Item: TMenuItem;
begin
  if AParent = NIL then Exit;
  i := 30;
  while i < 260 do
  begin
    Item := TMenuItem.Create(AParent);
    Item.Caption := IntToStr(i) + '%';
    Item.OnClick := @frmMain.PlayRateClick;
    // the current one with a check mark (#506)
    Item.Checked    := (i = AppOptions.DefChangePlayRate);
    if AParent is TPopupMenu then
      with AParent as TPopupMenu do
        Items.Add(Item)
    else if AParent is TMenuItem then
      with AParent as TMenuItem do
        Add(Item);

    Inc(i, 10);
  end;
end;

// -----------------------------------------------------------------------------

// a check mark on this item and not on the others of its menu (a radio
// item shows a bullet, not a check mark)
procedure CheckMenuItemOnly(const AItem: TMenuItem);
var
  i: Integer;
begin
  if (AItem = NIL) or (AItem.Parent = NIL) then Exit;
  for i := 0 to AItem.Parent.Count-1 do
    AItem.Parent.Items[i].Checked := (AItem.Parent.Items[i] = AItem);
end;

// -----------------------------------------------------------------------------

procedure FillMenuWithLoopCount(const AParent: TComponent);
var
  i: Integer;
  Item: TMenuItem;
begin
  if AParent = NIL then Exit;
  i := 1;
  while i < 11 do
  begin
    Item := TMenuItem.Create(AParent);
    Item.Caption := IntToStr(i);
    Item.OnClick := @frmMain.LoopCountClick;
    // the current one with a check mark (#506)
    Item.Checked    := (i = WAVEOptions.LoopCount);
    if AParent is TPopupMenu then
      with AParent as TPopupMenu do
        Items.Add(Item)
    else if AParent is TMenuItem then
      with AParent as TMenuItem do
        Add(Item);

    Inc(i);
  end;
end;

// -----------------------------------------------------------------------------

procedure FillMenuWithAudioStreams(const AParent: TComponent);
var
  i, tl: Integer;
  Item: TMenuItem;
  s: String;
begin
  if AParent = NIL then Exit;

  (AParent as TMenuItem).Clear;

  tl := Length(frmMain.MPV.Core.TrackList);
  if tl > 0 then
  begin
    for i := 0 to tl-1 do
    begin
      if frmMain.MPV.Core.TrackList[i].Kind = ttAudio then
      begin
        Item := TMenuItem.Create(AParent);

        s := IntToStr(frmMain.MPV.Core.TrackList[i].ID) + ': ';
        if frmMain.MPV.Core.TrackList[i].Title <> '' then s := s + frmMain.MPV.Core.TrackList[i].Title + ', ';
        if frmMain.MPV.Core.TrackList[i].Lang <> '' then s := s + frmMain.MPV.Core.TrackList[i].Lang + ', ';
        if frmMain.MPV.Core.TrackList[i].Decoder <> '' then s := s + frmMain.MPV.Core.TrackList[i].Decoder;
        //if frmMain.MPV.Core.TrackList[i].Codec <> '' then s := s + ' [' + frmMain.MPV.Core.TrackList[i].Codec + ']';
        if frmMain.MPV.Core.TrackList[i].Channels <> '' then s := s + ' [' + frmMain.MPV.Core.TrackList[i].Channels + ']';

        Item.Caption := s;
        Item.Tag := frmMain.MPV.Core.TrackList[i].ID;
        Item.Checked := frmMain.MPV.Core.TrackList[i].Selected;
        Item.OnClick := @frmMain.DoAudioTrackSet;
        if AParent is TPopupMenu then
          with AParent as TPopupMenu do
            Items.Add(Item)
        else if AParent is TMenuItem then
          with AParent as TMenuItem do
            Add(Item);
      end;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillComboWithAudioStreams(const ACombo: TComboBox);
var
  i, tl: Integer;
  s: String;
begin
  with ACombo do
  begin
    Items.BeginUpdate;
    Clear;
    // up to date: the cached list may not be filled yet right after loading
    if frmMain.MPV.Core.IsMediaLoaded then frmMain.MPV.Core.GetTracks;
    tl := Length(frmMain.MPV.Core.TrackList);
    if tl > 0 then
    begin
      for i := 0 to tl-1 do
      begin
        if frmMain.MPV.Core.TrackList[i].Kind = ttAudio then
        begin
          s := IntToStr(frmMain.MPV.Core.TrackList[i].ID) + ': ';
          if frmMain.MPV.Core.TrackList[i].Title <> '' then s := s + frmMain.MPV.Core.TrackList[i].Title + ', ';
          if frmMain.MPV.Core.TrackList[i].Lang <> '' then s := s + frmMain.MPV.Core.TrackList[i].Lang + ', ';
          if frmMain.MPV.Core.TrackList[i].Decoder <> '' then s := s + frmMain.MPV.Core.TrackList[i].Decoder;
          if frmMain.MPV.Core.TrackList[i].Channels <> '' then s := s + ' [' + frmMain.MPV.Core.TrackList[i].Channels + ']';
          Items.Add(s);
        end;
      end;
    end;
    if Items.Count > 0 then ItemIndex := 0;
    Items.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure FillMenuWithUnicodeChars(const AParent: TComponent);
var
  i: Integer;
  Item: TMenuItem;
begin
  if AParent = NIL then Exit;

  for i := TMenuItem(AParent).Count-1 downto 0 do
    if TMenuItem(AParent).Items[i].Tag = 1 then
      TMenuItem(AParent).Delete(i);

  with AppOptions do
    for i := Length(UnicodeChars)-1 downto 0 do
    begin
      Item := TMenuItem.Create(AParent);
      Item.Caption := UnicodeChars[i];
      Item.OnClick := @frmMain.DoUnicodeSymbolClick;
      Item.Tag := 1;
      if AParent is TPopupMenu then
        with AParent as TPopupMenu do
          Items.Insert(0, Item)
      else if AParent is TMenuItem then
        with AParent as TMenuItem do
          Insert(0, Item);
    end;
end;

// -----------------------------------------------------------------------------

procedure FillMenuWithSilentZone(const AParent: TComponent);
var
  i: Integer;
  Item: TMenuItem;
begin
  if AParent = NIL then Exit;
  with frmMain do
    if WAVE.DetectSilentZone then
    begin
      for i := 0 to Length(WAVE.SilentZones)-1 do
      begin
        Item := TMenuItem.Create(AParent);
        with WAVE.SilentZones[i]^ do
          Item.Caption := Format('%s-%s', [GetTimeStr(Start), GetTimeStr(Stop)]);
          //Item.Caption := Format('%s -> %s (%.1f)', [GetTimeStr(Start),
          //  GetTimeStr(Stop), (RmsSum / RmsCount)]);

        Item.Tag := i;
        Item.OnClick := @frmMain.DoSilentZoneClick;
        if AParent is TPopupMenu then
          with AParent as TPopupMenu do
            Items.Add(Item)
        else if AParent is TMenuItem then
          with AParent as TMenuItem do
            Add(Item);
      end;
    end;
end;

// -----------------------------------------------------------------------------

function IsWorkAreaEnabled: Boolean;
begin
  with frmMain do
    Result := VST.Enabled; // and LayoutVST.Visible;
end;

// -----------------------------------------------------------------------------

procedure UpdateMediaAudioControls;
var
  HasAudio, MediaAudioEnabled, HasPicture, MediaVideoEnabled: Boolean;
  i: Integer;
  n: String;
begin
  with frmMain do
  begin
    // the volume only with media loaded, as the rest of the media controls
    // (the slider was the only one active without media; the volume set
    // last is kept and used with the next media). The submenus of the Media
    // menu were enabled without media, their items were not
    HasAudio := not MPV.Core.Initialized or MPVHasAudioTrack;
    MediaAudioEnabled := actMediaPlay.Enabled and HasAudio;
    sbrVolume.Enabled := MediaAudioEnabled;
    mnuVideoVolume.Enabled := MediaAudioEnabled;
    actMediaVolumeUp.Enabled := MediaAudioEnabled;
    actMediaVolumeDown.Enabled := MediaAudioEnabled;
    actMediaVolumeMute.Enabled := MediaAudioEnabled;

    mnuVideoPlayback.Enabled := actMediaPlay.Enabled;
    mnuVideoSubtitles.Enabled := actMediaPlay.Enabled;

    // what needs a picture: not with an audio file (with or without cover)
    HasPicture := not MPV.Core.Initialized or MPVHasPicture;
    MediaVideoEnabled := actMediaPlay.Enabled and HasPicture;
    mnuVideoAspectRatio.Enabled := MediaVideoEnabled;
    mnuVideoSafeArea.Enabled := MediaVideoEnabled;
    mnuVideoVideoFilters.Enabled := MediaVideoEnabled;
    // the name in a String first: TComponentName isn't one in every FPC
    // (FPC main for Windows on ARM: "Illegal qualifier" with Name.StartsWith)
    for i := 0 to ActionList.ActionCount-1 do
    begin
      n := ActionList[i].Name;
      if (Pos('actVAR', n) = 1) or (Pos('actVideoFilter', n) = 1) or (Pos('actSafeArea', n) = 1) then
        TAction(ActionList[i]).Enabled := MediaVideoEnabled;
    end;
    actPanAndScan.Enabled := MediaVideoEnabled;
    actScreenshotToFile.Enabled := MediaVideoEnabled;
    actVideoDubbing.Enabled := MediaVideoEnabled;

    mnuVideoAudioStream.Enabled := MediaAudioEnabled;
    mnuVideoAudioChannel.Enabled := MediaAudioEnabled;
    mnuVideoAudioFilters.Enabled := MediaAudioEnabled;
    actAudioFilterDialoguEnhance.Enabled := MediaAudioEnabled;
    actAudioFilterSpeechNormalizer.Enabled := MediaAudioEnabled;
    actAudioFilterSurround.Enabled := MediaAudioEnabled;
    actAudioChannelBoth.Enabled := MediaAudioEnabled;
    actAudioChannelLeft.Enabled := MediaAudioEnabled;
    actAudioChannelRight.Enabled := MediaAudioEnabled;
    // not for media opened from a URL: it needs a local file (#517)
    actAudioToText.Enabled := MediaAudioEnabled and not MPV.Core.FileName.ToLower.StartsWith('http');
    actWaveExtract.Enabled := MediaAudioEnabled;
  end;
end;

// -----------------------------------------------------------------------------

procedure EnableWorkArea(const AValue: Boolean = True);
var
  i: Integer;
begin
  with frmMain do
  begin
    // Components
    VST.Enabled            := AValue;
    mmoSourceView.Enabled  := AValue;
    mmoText.Enabled        := AValue;
    mmoTranslation.Enabled := AValue;
    {$IFDEF DARWIN}
    mmoText.ReadOnly        := not AValue;
    mmoTranslation.ReadOnly := not AValue;
    {$ENDIF}
    btnInitialTime.Enabled := AValue;
    btnFinalTime.Enabled   := AValue;
    btnDuration.Enabled    := AValue;
    btnPause.Enabled       := AValue;
    tedInitial.Enabled     := AValue;
    tedFinal.Enabled       := AValue;
    tedDuration.Enabled    := AValue;
    tedPause.Enabled       := AValue;
    sbrSeek.Enabled        := AValue;
    cboActor.Enabled       := AValue;

    if frmMain.Visible and LayoutVST.Visible and VST.Enabled then
    begin
      //VSTSelectNode(VST, 0, True, True);
      if mmoText.Enabled then mmoText.SetFocus;
    end;
    UpdateCPSAndTexts(VSTFocusedNode(VST));
    UpdateStatusBar;

    // Enable/Disable actions by tag
    for i := 0 to ActionList.ActionCount-1 do
       with (ActionList[i] as TAction) do
       begin
         if (Tag and TAG_ACTION_BYVAL) = TAG_ACTION_BYVAL then
           Enabled := AValue
         else if Tag <> TAG_ACTION_ALWAYSENABLED then
         begin
           Enabled := False;

           // a media already loaded too (not only with Keep video open):
           // importing with the OCR, plain text or an entry from the timeline
           // enable the work area when the video is already playing, and its
           // actions (Play...) were left disabled (tester list of 31/12)
           if AValue and (MPVOptions.KeepVideoOpen or (MPV.Core.GetMediaLenInMs > 0)) then
           begin
             if ((Tag and TAG_ACTION_VIDEO) = TAG_ACTION_VIDEO) and MPV.Core.Initialized then
               Enabled := True;

             if ((Tag and TAG_ACTION_AUDIO) = TAG_ACTION_AUDIO) and WAVE.IsTimeLineEnabled then
               Enabled := True;
           end;
         end;
       end;
    UpdateMediaAudioControls;
    // Actions
    actUndo.Enabled := False;
    actRedo.Enabled := False;
    actCloseMedia.Enabled := MPV.Core.GetMediaLenInMs > 0;

    // Find
    if AValue then
    begin
      actFindNext.Enabled     := not AppOptions.TextToFind.IsEmpty;
      actFindPrevious.Enabled := actFindNext.Enabled;
    end;

    tlbValidate.Visible := TMX.Ready;
    mnuEditInsertChar.Enabled := AValue;

    // Backup Timer
    EnableTimerAutoBackup(AValue);
  end;
end;

// -----------------------------------------------------------------------------

procedure EnableActionsByTag(const ATags: array of Integer; const AValue: Boolean);
var
  i, c: Integer;
begin
  with frmMain do
    for i := 0 to ActionList.ActionCount-1 do
       with (ActionList[i] as TAction) do
         for c := 0 to Length(ATags)-1 do
           if (Tag and ATags[c]) = ATags[c] then
             Enabled := AValue;

  for c := 0 to High(ATags) do
    if ATags[c] = TAG_ACTION_VIDEO then
    begin
      UpdateMediaAudioControls;
      Break;
    end;
end;

// -----------------------------------------------------------------------------

var
  BusyMenuStates: array of Boolean = NIL;

procedure SetMainMenuBusy(const ABusy: Boolean);
var
  i: Integer;
  b: Boolean;
begin
  with frmMain do
    if ABusy then
    begin
      if ActionList.State = asSuspended then Exit;
      // suspended: TCustomAction.Execute does nothing (menu, toolbar, shortcut)
      ActionList.State := asSuspended;
      SetLength(BusyMenuStates, MainMenu.Items.Count);
      for i := 0 to MainMenu.Items.Count-1 do
      begin
        BusyMenuStates[i] := MainMenu.Items[i].Enabled;
        // not the application menu of macOS (About, Settings...)
        if MainMenu.Items[i].Caption <> #$EF#$A3#$BF then
          MainMenu.Items[i].Enabled := False;
      end;
    end
    else
    begin
      if ActionList.State <> asSuspended then Exit;
      for i := 0 to High(BusyMenuStates) do
        if i < MainMenu.Items.Count then
          MainMenu.Items[i].Enabled := BusyMenuStates[i];
      BusyMenuStates := NIL;
      ActionList.State := asNormal;
      // while suspended, Enabled of an action changes without its menu items
      // and buttons (e.g. EnableWorkArea with the entries added while
      // transcribing): they are given its value again
      for i := 0 to ActionList.ActionCount-1 do
        if ActionList[i] is TCustomAction then
          with TCustomAction(ActionList[i]) do
          begin
            b := Enabled;
            Enabled := not b;
            Enabled := b;
          end;
    end;
end;

// -----------------------------------------------------------------------------

procedure EnableTimerAutoBackup(const AValue: Boolean = True);
begin
  with frmMain.TimerAutoBackup do
  begin
    Interval := 1000 * AppOptions.AutoBackupSeconds;
    Enabled  := AValue;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetViewMode(const AViewMode: TViewMode);
var
  r: Integer;
begin
  // show requested layout (like a pagecontrol)
  if Workspace.ViewMode = AViewMode then Exit;

  // the transcription is kept (hidden) when going to List or Source, it's
  // there again when coming back. Before, it was freed: the text was lost
  // (after a warning if it was modified, without one if it was saved). It's
  // freed when Tero is closed (asking if it was modified)
  if (Workspace.ViewMode = vmList) and (AViewMode = vmSource) then
  begin
    with frmMain do
      if Workspace.TranslatorMode and (TUWSubtitleFormats(cboFormat.ItemIndex+1) <> sfTeroSubtitler) then
      begin
        r := CustomQuestionDialog(lngSourceModeWarning, lngContinueAnyway, [dbYes, dbNo, dbCancel]);
        case r of
          mrCancel : begin
                       frmMain.actListMode.Checked := True;
                       Exit;
                     end;
          mrYes    : cboFormat.ItemIndex := Integer(sfTeroSubtitler)-1;
        end;
      end;
  end;

  Workspace.ViewMode := AViewMode;
  with frmMain do
    case AViewMode of
      vmList:
      begin
        LayoutVST.Align   := alClient;
        LayoutVST.Visible := True;
        LayoutSource.Hide;
        LayoutTranscription.Hide;

        if (Subtitles.Count > 0) and not VST.Enabled then
          EnableWorkArea(True);

        if VST.Enabled and (mmoSourceView.Text <> '') then
        begin
          Subtitles.LoadFromString(mmoSourceView.Text, NIL, GetFPSInfo, TUWSubtitleFormats(cboFormat.ItemIndex+1));
          VST.RootNodeCount := Subtitles.Count;
        end;

        actListMode.Checked := True;
        EnableActionsByTag([TAG_ACTION_TRANSCRIPTION], False);
        EnableActionsByTag([TAG_ACTION_BYVAL], True);
      end;

      vmSource:
      begin
        LayoutSource.Align   := alClient;
        LayoutSource.Visible := True;
        LayoutVST.Hide;
        LayoutTranscription.Hide;

        if VST.Enabled and (Subtitles.Count > 0) then
        begin
          mmoSourceView.Tag := TAG_CONTROL_UPDATE;
          mmoSourceView.Text := Subtitles.SaveToString(GetFPS, NIL, TUWSubtitleFormats(cboFormat.ItemIndex+1), smText);
          mmoSourceView.Tag := TAG_CONTROL_NORMAL;
        end;

        actSourceMode.Checked := True;
        EnableActionsByTag([TAG_ACTION_TRANSCRIPTION], False);
        EnableActionsByTag([TAG_ACTION_BYVAL], True);
      end;

      vmTranscription:
      begin
        TranscriptionInitializeControls;
        LayoutTranscription.Align   := alClient;
        LayoutTranscription.Visible := True;
        LayoutVST.Hide;
        LayoutSource.Hide;

        actTranscriptionMode.Checked := True;
        EnableActionsByTag([TAG_ACTION_BYVAL], False);
        EnableActionsByTag([TAG_ACTION_TRANSCRIPTION], True);
      end;
    end;
end;

// -----------------------------------------------------------------------------

procedure SetTranslatorMode(const AValue: Boolean);
begin
  if Workspace.TranslatorMode <> AValue then
    Workspace.TranslatorMode := AValue;

  with frmMain do
  begin
    if actTranslatorMode.Checked <> AValue then actTranslatorMode.Checked := AValue;
    VSTShowColumn(VST, 5, AValue);
    mmoTranslation.Visible := AValue;
    if AValue then
      MPVOptions.SubtitleToShow := smTranslation
    else
      MPVOptions.SubtitleToShow := smText;

    if MPVSaveSubtitleTempTrack then
      MPVReloadSubtitleTempTrack;

    DoAutoCheckErrors;
    if AValue then UpdateCPSAndTexts(VSTFocusedNode(VST));
    LayoutVSTResize(LayoutVST);
    VSTResize(VST);
  end;
  RefreshAppTitle;
end;

// -----------------------------------------------------------------------------

procedure SetWorkspaceLayout(const AIndex: Byte = 0);
begin
  with frmMain do
    if LayoutVideo.Parent = frmMain then
    begin
      case AIndex of
        1: begin
             LayoutVideo.Align   := alLeft;
             SplitterVideo.Align := alLeft;
             LayoutVideo.Left    := 0;
             actSetGUILayout0.Checked := False;
             actSetGUILayout1.Checked := True;
             actSetGUILayout2.Checked := False;
             LayoutVideo.Width := Width div 2;
           end;
        2: begin
             LayoutVideo.Align   := alTop;
             SplitterVideo.Align := alTop;
             LayoutVideo.Left    := 0;
             actSetGUILayout0.Checked := False;
             actSetGUILayout1.Checked := False;
             actSetGUILayout2.Checked := True;
             LayoutVideo.Height := Height div iff((LayoutWaveform.Parent = frmMain) and actTimeline.Checked, 3, 2);
           end;
      else
        LayoutVideo.Align   := alRight;
        SplitterVideo.Align := alRight;
        SplitterVideo.Left  := 0;
        actSetGUILayout0.Checked := True;
        actSetGUILayout1.Checked := False;
        actSetGUILayout2.Checked := False;
        LayoutVideo.Width := Width div 2;
      end;
      Workspace.Layout := AIndex;
      {LayoutWaveform.Parent    := frmMain;
      LayoutWaveform.Align     := alBottom;
      LayoutWaveform.Visible   := actWaveformPreview.Checked;
      SplitterWaveform.Visible := actWaveformPreview.Checked;
      SplitterWaveform.Top     := 0;}
    end;
end;

// -----------------------------------------------------------------------------

procedure SetVideoPreview(const AValue: Boolean);
begin
  with frmMain do
    if not Assigned(frmVideo) then
    begin
      actVideoPreview.Checked := AValue;
      LayoutVideo.Visible     := AValue;
      SplitterVideo.Visible   := AValue;
    end
    else
    begin
      actVideoPreview.Checked := AValue;
      LayoutVideo.Visible     := AValue;
      frmVideo.Visible        := AValue;
    end;
end;

// -----------------------------------------------------------------------------

procedure SetWaveformPreview(const AValue: Boolean);
begin
  with frmMain do
    if not Assigned(frmWaveform) then
    begin
      LayoutWaveform.Top       := 0;
      SplitterWaveform.Top     := 0;
      actTimeline.Checked      := AValue;
      LayoutWaveform.Visible   := AValue;
      SplitterWaveform.Visible := AValue;
    end
    else
    begin
      actTimeline.Checked    := AValue;
      LayoutWaveform.Visible := AValue;
      frmWaveform.Visible    := AValue;
    end;
end;

// -----------------------------------------------------------------------------

procedure SetDockVideoWindow(const AValue: Boolean);
begin
  if not AValue then
    UnDockVideoControls
  else
    DockVideoControls;
end;

// -----------------------------------------------------------------------------

procedure SetDockWaveformWindow(const AValue: Boolean);
begin
  if not AValue then
    UnDockWaveformControls
  else
    DockWaveformControls;
end;

// -----------------------------------------------------------------------------

function GetTimeEditMode: TUWTimeEditMode;
begin
  if Workspace.WorkMode = wmTime then
    Result := temTime
  else
    Result := temFrames;
end;

// -----------------------------------------------------------------------------

procedure SetTimeFPStoTimeEditCtrls;
var
  i: Integer;
begin
  with frmMain do
  begin
    for i := 0 to ComponentCount-1 do
      if Components[i] is TUWTimeEdit then
        with (Components[i] as TUWTimeEdit) do
        begin
          SetFPSValueOnly(Workspace.FPS.OutputFPS.FPS);
          SMPTE := (Subtitles.TimeBase = stbSMPTE);
          TimecodeMode := Workspace.FPS.OutputFPS.Mode;
        end;

    // the frame steps of an audio file (no frame rate of its own) at the
    // rate of the project, not 23.976 (tester list of 29/12)
    if Assigned(MPV) and Assigned(MPV.Core) then
      MPV.Core.DefaultFPS := Workspace.FPS.OutputFPS.FPS;

    with WAVE do
    begin
      FPS := Workspace.FPS.OutputFPS.FPS;
      SMPTE := (Subtitles.TimeBase = stbSMPTE);
      TimecodeMode := Workspace.FPS.OutputFPS.Mode;
      // the minimum pause in frames depends on the FPS: without this the
      // timeline kept the one of the previous FPS (or its default, 30 ms, on
      // the first start) and dragged entries went inside the pause
      MinimumBlank := GetDefPause;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetWorkMode(const Mode: TWorkMode; const AUpdate: Boolean = True);
var
  i: Integer;
begin
  with frmMain do
  begin
    VSTBeginUpdate(VST);

    // only the mode: the times are real in both modes (the timecode is
    // only how they are shown, see TimecodeLabelToMS). Before, in drop frame
    // they were divided by 1.001 in frames mode (and multiplied again in time
    // mode), 3.6 s per hour earlier than the video and the shot changes
    // Same rule as the fps change (cboFPSSelect) and the load of a file in
    // frames/SMPTE (iTT...): frames mode with 23.976, 29.97... is SMPTE, DF
    // or NDF. Before, only in drop frame: a new project at 23.976 NDF stayed
    // without SMPTE ("23.976 FPS") and the same file reopened had it
    // ("23.976 FPS/SMPTE"), with other TimeBase to save and for mpv
    if not IsInteger(GetFPS) then
      SetSMPTEMode(Mode = wmFrames);

    try
      for i := 0 to ComponentCount-1 do
        if Components[i] is TUWTimeEdit then
          with (Components[i] as TUWTimeEdit) do
          begin
            FPS      := Workspace.FPS.OutputFPS.FPS;
            TimeMode := TUWTimeEditMode(Mode);
            SMPTE    := (Subtitles.TimeBase = stbSMPTE);
          end;

      WAVE.FPS := Workspace.FPS.OutputFPS.FPS;
      WAVE.FPSTimeMode := (Mode = wmFrames);
      WAVE.SMPTE := (Subtitles.TimeBase = stbSMPTE);

      if Mode = wmTime then
      begin
        Workspace.WorkMode    := wmTime;
        actTimeMode.Checked   := True;
        actFramesMode.Checked := False;
      end
      else
      begin
        Workspace.WorkMode    := wmFrames;
        actFramesMode.Checked := True;
        actTimeMode.Checked   := False;
      end;

      if MPV.Core.IsMediaLoaded and MPV.Core.IsPaused then
        lblMediaTime.Caption := GetTimeStr(MPV.Core.GetMediaPosInMs + Workspace.VideoOffset);

      UpdateVideoLengthString;

      if AUpdate then UpdateValues(True); // update times
    finally
      VSTEndUpdate(VST);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetSMPTEMode(const AValue: Boolean);
begin
  with Workspace, frmMain do
    //if SMPTE <> AValue then
    begin
      // the shot changes are not converted (before, x1.001 or /1.001 here):
      // they are positions of the video, in its time like the cursor and the
      // player (Next shot change seeks the video to them as they are), and
      // the SMPTE mode doesn't change the video. This is also called again
      // with the same mode (every subtitle loaded, every change of fps in
      // frames mode...) and each call moved all of them 0.1% more, seconds
      // at the end of a movie
      SMPTE := AValue;
      //MPV.Core.SMPTEMode := SMPTE;
      if MPVOptions.SubtitleHandleByMPV then
      begin
        if SMPTE then
          Subtitles.TimeBase := stbSMPTE
        else
          Subtitles.TimeBase := stbMedia;

        if MPV.Core.Initialized then MPVSaveSubtitleTempTrack;
      end;
      UpdateVideoLengthString;
    end;
end;

// -----------------------------------------------------------------------------

procedure FocusMemo(const SelectText: Boolean = True);
var
  Memo: TUWMemo;
begin
  with frmMain do
  begin
    if Workspace.TranslatorMode then
      Memo := mmoTranslation
    else
      Memo := mmoText;

    if Memo.Enabled and LayoutVST.Visible then
    begin
      if SelectText then Memo.SelectAll;
      Memo.SetFocus;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function GetMemoFocused: TUWMemo;
begin
  with frmMain do
    if mmoText.Focused then
      Result := mmoText
    else if mmoTranslation.Focused then
      Result := mmoTranslation
    else
      Result := NIL;
end;

// -----------------------------------------------------------------------------

function GetMemoWordUnderCaret(const Memo: TUWMemo; const SelectWord: Boolean = False): String;
var
   Line     : Integer;
   Pos, i   : Integer;
   LineText : String;
   InitPos  : Integer;
   EndPos   : Integer;
begin
  if Memo.SelText <> '' then
    Result := Memo.SelText
  else
  begin
     //Get the caret position
     Line := Memo.CaretPos.y;
     Pos  := Memo.CaretPos.x;
     //Validate the line number
     if Memo.Lines.Count-1 < Line then Exit;
     //Get the text of the line
     LineText := Memo.Lines[Line];
     //Inc(Pos);
     InitPos := Pos;
     //search the initial position using the space symbol as separator
     while (InitPos > 0) and TCharacter.IsLetter(LineText, InitPos) do Dec(InitPos);
     Inc(Pos);
     EndPos := Pos;
     //search the final position using the space symbol as separator
     while (EndPos <= UTF8Length(LineText)) and TCharacter.IsLetter(LineText, EndPos) do Inc(EndPos);
     //Get the text
     Inc(InitPos);
     Result := UTF8Copy(LineText, InitPos, EndPos - InitPos);
     Dec(InitPos);
     //Finally select the text in the Memo if needed
     if SelectWord then
     begin
       if Line > 0 then
         for i := 0 to Line-1 do InitPos := InitPos + UTF8Length(Memo.Lines[i]) + UTF8Length(sLineBreak);

       Memo.SelStart  := InitPos;
       Memo.SelLength := UTF8Length(Result);
     end;
  end;
end;

// -----------------------------------------------------------------------------

function GetMemoFocusedCaretLineY: Integer;
var
  Memo : TUWMemo;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then
    Exit(-1)
  else
    Result := Memo.CaretPos.y;
end;

// -----------------------------------------------------------------------------

function GetFPSFromString(const AValue: String; const ADefault: Double): Double;
begin
  with AppOptions do
    Result := StrToFloatDef(AValue, ADefault, FormatSettings);
end;

// -----------------------------------------------------------------------------

function GetInputFPS: Single;
begin
  Result := GetFPSFromString(frmMain.cboInputFPS.Text, Workspace.FPS.InputFPS.FPS);
end;

// -----------------------------------------------------------------------------

function GetInputFPSInfo: TFPSInfo;
begin
  with frmMain do
    Result := DefFPSList[cboInputFPS.ItemIndex];
end;

// -----------------------------------------------------------------------------

function GetFPS(const FPS: TFPSInfo): Double;
begin
  if FPS.Mode = tcDF then
    Result := Round(FPS.FPS) * (1000 / 1001)
  else
    Result := FPS.FPS;
end;

// -----------------------------------------------------------------------------

function GetFPS: Double;
begin
  //Result := GetFPSFromString(frmMain.cboFPS.Text, Workspace.FPS.OutputFPS.FPS);
  Result := GetFPS(DefFPSList[frmMain.cboFPS.ItemIndex]);
end;

// -----------------------------------------------------------------------------

function GetFPSInfo: TFPSInfo;
begin
  with frmMain do
    Result := DefFPSList[cboFPS.ItemIndex];
end;

// -----------------------------------------------------------------------------

function GetDefPause: Integer;
begin
  with AppOptions.Conventions do
    if not PauseInFrames then
      Result := MinPause
    else
      Result := FramesToTime(MinPause, Workspace.FPS.OutputFPS.FPS);
end;

// -----------------------------------------------------------------------------

function FPSInfoToIndex(const FPSInfo: TFPSInfo): Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to High(DefFPSList) do
    if (FPSInfo.FPS = DefFPSList[i].FPS) and (FPSInfo.Mode = DefFPSList[i].Mode) then
      Exit(i);
end;

// -----------------------------------------------------------------------------

function GetTimeEditFocused: TUWTimeEdit;
begin
  with frmMain do
    if tedInitial.Focused then
      Result := tedInitial
    else if tedFinal.Focused then
      Result := tedFinal
    else if tedDuration.Focused then
      Result := tedDuration
    else if tedPause.Focused then
      Result := tedPause
    else
      Result := NIL;
end;

// -----------------------------------------------------------------------------

procedure SetFocusTimeEdit(const ATag: Byte);
begin
  if (Workspace.ViewMode = vmList) then
  begin
    if (ATag = TAG_CONTROL_INITIALTIME) and frmMain.tedInitial.Enabled then
      frmMain.tedInitial.SetFocus
    else if (ATag = TAG_CONTROL_FINALTIME) and frmMain.tedFinal.Enabled then
      frmMain.tedFinal.SetFocus;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetActor;
var
  p: PUWSubtitleItem;
begin
  with frmMain do
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyActor, dlSelected, True, True)
    else
    begin
      p := Subtitles.ItemPointer[VSTFocusedNode(VST)];
      if Assigned(p) then
      begin
        p^.Actor := cboActor.Text;
        SubtitleChanged(True, True);
        UpdateValues(True);
      end;
    end;
end;

// -----------------------------------------------------------------------------

procedure UpdateVideoLengthString;
var
  s: String;
  l: Integer;
begin
  with frmMain, AppOptions do
    if MPV.Core.Initialized then
    begin
      l := MPV.Core.GetMediaLenInMs + Workspace.VideoOffset;

      if l > 0 then
      begin
        if not Workspace.SMPTE then
          s := lngasVideoLen
        else
          s := lngasVideoLenSMPTE;

        lblMediaLength.Caption := Format(s, [GetTimeStr(l), SingleToStr(MPV.Core.GetVideoFPS, FormatSettings)]);
      end
      else
        lblMediaLength.Caption := '';

      {$IFDEF DARWIN}
      //lblMediaTime.AdjustSize;
      if lblMediaTime.Tag = TAG_CONTROL_NORMAL then
        lblMediaTime.Caption := GetTimeStr(MPV.Core.GetMediaPosInMs + Workspace.VideoOffset);

      lblMediaTime.AutoSize := True;
      lblMediaTime.AutoSize := False;
      lblMediaTime.Width := lblMediaTime.Width + 3;
      {$ENDIF}
    end
    else
      lblMediaLength.Caption := '';
end;

// -----------------------------------------------------------------------------

procedure UpdateMuteIcon;
begin
  if MPVOptions.Volume.Mute then
    frmMain.actMediaVolumeMute.ImageIndex := 103
  else
    frmMain.actMediaVolumeMute.ImageIndex := 62;
end;

// -----------------------------------------------------------------------------

procedure GetTranslationMemoryAtIndex(const Index: Integer);
var
  s: String;
begin
  if (frmTranslationMemory = NIL) or (frmMain.VST.SelectedCount <> 1) or (not Workspace.TranslatorMode) then Exit;
  s := frmTranslationMemory.GetItemAtIndex(Index);
  if not s.IsEmpty then frmMain.mmoTranslation.Text := s;
end;

// -----------------------------------------------------------------------------

procedure CheckForTranslationMemory(const AIndex: Integer);
begin
  with frmMain do
  begin
    if not Workspace.TranslatorMode and (TMX.Items.Count = 0) or
      (frmTranslationMemory = NIL) or (VST.SelectedCount <> 1) then Exit;

    if Subtitles[AIndex].Data > 0 then
      frmTranslationMemory.ShowSimilary(Subtitles[AIndex].Data-1)
    else
      frmTranslationMemory.FindSimilary(RemoveTSTags(Subtitles[AIndex].Text));
  end;
end;

// -----------------------------------------------------------------------------

procedure CheckForTerminology(const AIndex: Integer);
begin
  if (frmTBX <> NIL) then
    TBX.FindAllTerms(Subtitles[AIndex].Text);
end;

// -----------------------------------------------------------------------------

procedure CloseTranslationMemory;
begin
  if (frmTranslationMemory <> NIL) then frmTranslationMemory.Close;
  TMX.Close;
end;

// -----------------------------------------------------------------------------

procedure CloseTerminology;
begin
  if (frmTBX <> NIL) then frmTBX.Close;
  TBX.Close;
end;

// -----------------------------------------------------------------------------

procedure RefreshAppTitle;
var
  s: String;
begin
  s := ExtractFileName(SubtitleInfo.Text.FileName);
  // a project open (.tero1): its name, not the one of its subtitle
  if not CurrentProjectFile.IsEmpty and not s.IsEmpty then
    s := ChangeFileExt(ExtractFileName(CurrentProjectFile), '') + ' - ' + ProgramName
  else if not s.IsEmpty then
  begin
    if Workspace.TranslatorMode then
      s := s + ' / ' + iff(SubtitleInfo.Translation.FileName.IsEmpty, '?', ExtractFileName(SubtitleInfo.Translation.FileName));

    s := s + ' - ' + ProgramTitle;
  end
  else if not frmMain.MPV.Core.FileName.IsEmpty then
    s := MPVMediaName + ' - ' + ProgramTitle
  else
    s := ProgramTitle;

  {$IFDEF DARWIN}
  frmMain.Caption := StringReplace(s, '&', '&&', [rfReplaceAll]);
  // Path shown when right-clicking (or Cmd+clicking) the window title.
  // Without it macOS shows the application path.
  if frmMain.HandleAllocated and Assigned(NSView(frmMain.Handle).window) then
  begin
    if not CurrentProjectFile.IsEmpty and FileExists(CurrentProjectFile) then
      s := CurrentProjectFile
    else if FileExists(SubtitleInfo.Text.FileName) then
      s := SubtitleInfo.Text.FileName
    else if FileExists(frmMain.MPV.Core.FileName) then
      s := frmMain.MPV.Core.FileName
    else
      s := '';
    NSView(frmMain.Handle).window.setRepresentedFilename(NSString.stringWithUTF8String(PChar(s)));
  end;
  {$ELSE}
  frmMain.Caption := s;
  {$ENDIF}
  {$IFDEF WINDOWS}
  Application.Title := s;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure SetStatusBarText(const AText: String; const APanelIndex: Integer = 0; const AUseTimer: Boolean = True);
var
  i, LTotalFixed, LPanelWidth: Integer;
begin
  with frmMain do
  begin
    if (StatusBar = NIL) or (not StatusBar.HandleAllocated) then Exit;
    if (APanelIndex < 0) or (APanelIndex >= StatusBar.Panels.Count) then Exit;

    TimerStatus.Enabled := False;
    StatusBar.Panels[APanelIndex].Text := AText;

    StatusBar.BeginUpdate;
    try
      LTotalFixed := 0;

      for i := 1 to StatusBar.Panels.Count - 1 do
      begin
        if StatusBar.Panels[i].Text <> '' then
          LPanelWidth := StatusBar.Canvas.TextWidth(StatusBar.Panels[i].Text) + Scale96ToForm(40)
        else
          LPanelWidth := Scale96ToForm(40);

        StatusBar.Panels[i].Width := LPanelWidth;
        LTotalFixed := LTotalFixed + LPanelWidth;
      end;

      LPanelWidth := StatusBar.ClientWidth - LTotalFixed;

      if LPanelWidth < 0 then LPanelWidth := 0;

      StatusBar.Panels[0].Width := LPanelWidth;

    finally
      StatusBar.EndUpdate;
    end;

    if not AText.IsEmpty and AUseTimer then
      TimerStatus.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure DoAutoCheckErrors(const AAll: Boolean = True; const ARefresh: Boolean = False);
begin
  if AppOptions.AutoCheckErrors then
  begin
    if AAll then
      VSTDoLoop(frmMain.VST, @ApplyCheckErrors, dlAll, ARefresh)
    else
      VSTDoLoop(frmMain.VST, @ApplyCheckErrorsTimesOnly, dlAll, ARefresh);
  end;
end;

// -----------------------------------------------------------------------------

procedure UpdateStatusBar(const AUpdateDictionary: Boolean = False);
var
  s: String;
begin
  s := '';
  with frmMain do
    if not AUpdateDictionary then
    begin
      if VST.Enabled then
      begin
        if VST.SelectedCount > 1 then
          s := Format(lngasLineSelected, [VST.SelectedCount, VST.TotalCount])
        else if (VST.SelectedCount = 1) and (VSTFocusedNode(VST) >= 0) then
          s := Format('%d / %d', [VSTFocusedNode(VST)+1, VST.TotalCount])
        else
          s := IntToStr(VST.TotalCount);
      end;
      SetStatusBarText(s + '     ', 2);
    end
    else
    begin
      s := AppOptions.HunspellLanguage;
      if Pos(' ', s) > 0 then
        s := Copy(s, 1, Pos(' ', s)-1);

      SetStatusBarText(GetCultureDisplayName(s), 1, False);
    end;
end;

// -----------------------------------------------------------------------------

procedure UpdateCPSAndTexts(const AIndex: Integer);
var
  sCPS, tCPS: Double;
begin
  with frmMain, AppOptions do
    if (AIndex > -1) and (VST.SelectedCount = 1) then
    begin
      sCPS := Subtitles.TextCPS[AIndex, Conventions.CPSLineLenStrategy];
      mmoText.LabelMemo.Caption := Format(lngasTextChars, [GetLengthForEachLine(Subtitles[AIndex].Text, '/', '='), sCPS], FormatSettings);
      mmoText.CPSBar.SetCPS(sCPS);

      if Workspace.TranslatorMode then
      begin
        tCPS := Subtitles.TranslationCPS[AIndex, Conventions.CPSLineLenStrategy];
        mmoTranslation.LabelMemo.Caption := Format(lngasTranslationChars, [GetLengthForEachLine(Subtitles[AIndex].Translation, '/', '='), tCPS], FormatSettings);
        mmoTranslation.CPSBar.SetCPS(tCPS);
      end;
    end
    else
    begin
      mmoText.LabelMemo.Caption := lngasText;
      mmoText.CPSBar.SetCPS(0);

      if Workspace.TranslatorMode then
      begin
        mmoTranslation.LabelMemo.Caption := lngasTranslation;
        mmoTranslation.CPSBar.SetCPS(0);
      end;
    end;
end;

// -----------------------------------------------------------------------------

// system alert sound (e.g. a time edit that can't go further). On macOS
// SysUtils.Beep only writes a BEL to the console, so NSBeep is used
procedure DoBeep;
begin
  {$IFDEF DARWIN}
  NSBeep;
  {$ELSE}
  SysUtils.Beep;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure UpdateValuesForSubtitle(const AIndex: Integer);
begin
  if not Subtitles.ValidIndex(AIndex) then Exit;

  with frmMain do
  begin
    tedInitial.SetValueOnly(Subtitles[AIndex].InitialTime);
    tedFinal.SetValueOnly(Subtitles[AIndex].FinalTime);
    tedDuration.SetValueOnly(GetSignedDuration(AIndex));
    tedPause.SetValueOnly(Subtitles.Pause[AIndex]);
  end;
  //UpdateCPSAndTexts(AIndex);
end;

// -----------------------------------------------------------------------------

// the time edits as UpdateValues shows them: with several entries selected,
// the start of the first one, the end of the last one and the span between
// them (duration and gap are disabled then); with one, its own times
procedure UpdateTimeValuesForSelection;
var
  First, Last: Integer;
begin
  with frmMain do
    if (VST.SelectedCount > 1) and Assigned(VST.GetFirstSelected) then
    begin
      First := VST.GetFirstSelected^.Index;
      Last  := VSTLastSelectedNodeIndex(VST);
      if not Subtitles.ValidIndex(Last) then Last := First;

      tedInitial.SetValueOnly(Subtitles[First].InitialTime);
      tedFinal.SetValueOnly(Subtitles[Last].FinalTime);
      tedDuration.SetValueOnly(Range(tedFinal.Value - tedInitial.Value, 0, tedFinal.Value));
      tedPause.SetValueOnly(0);
    end
    else
      UpdateValuesForSubtitle(VSTFocusedNode(VST));
end;

// -----------------------------------------------------------------------------

procedure UpdateValues(const AInvalidate: Boolean = False);
var
  NodeIndex: Integer;
  LastIndex: Integer;
begin
  with frmMain do
  begin
    VSTBeginUpdate(VST);
    try
      mmoText.Enabled        := VST.SelectedCount > 0;
      mmoTranslation.Enabled := mmoText.Enabled;
      tedInitial.Enabled     := mmoText.Enabled;
      tedFinal.Enabled       := mmoText.Enabled;
      tedPause.Enabled       := mmoText.Enabled;
      tedDuration.Enabled    := mmoText.Enabled;
      actExtendLengthToPrevious.Enabled  := mmoText.Enabled;
      actExtendLengthToNext.Enabled      := mmoText.Enabled;
      actSetAutomaticDuration.Enabled    := mmoText.Enabled;
      actSetDefaultGap.Enabled           := mmoText.Enabled;
      actMergeWithNext.Enabled           := False;
      actMergeWithPrevious.Enabled       := False;
      actDistributeEntriesEvenly.Enabled := False;

      if VST.SelectedCount = 0 then // zero selected
      begin
        tedInitial.SetValueOnly(0);
        tedFinal.SetValueOnly(0);
        tedPause.SetValueOnly(0);
        tedDuration.SetValueOnly(0);
        mmoText.Text        := '';
        mmoTranslation.Text := '';
        cboActor.Tag  := 1;
        cboActor.Text := '';
        cboActor.Tag  := 0;
      end
      else if Assigned(VST.GetFirstSelected) then // one or more selected
      begin
        LastIndex := -1;
        NodeIndex := VST.GetFirstSelected^.Index;
        if VST.SelectedCount > 1 then LastIndex := VSTLastSelectedNodeIndex(VST);
        if not Subtitles.ValidIndex(LastIndex) then LastIndex := NodeIndex;

        tedInitial.SetValueOnly(Subtitles[NodeIndex].InitialTime);
        tedFinal.SetValueOnly(Subtitles[LastIndex].FinalTime);
        if VST.SelectedCount = 1 then
        begin
          if VST.FocusedNode <> NIL then
            NodeIndex := VST.FocusedNode^.Index;

          tedDuration.SetValueOnly(GetSignedDuration(NodeIndex));
          tedPause.SetValueOnly(Subtitles.Pause[NodeIndex]);
          mmoText.Text        := Subtitles[NodeIndex].Text;
          mmoTranslation.Text := Subtitles[NodeIndex].Translation;
          case Subtitles[NodeIndex].Align of
            shaNone   : actAlignToNone.Checked   := True;
            shaLeft   : actAlignToLeft.Checked   := True;
            shaCenter : actAlignToCenter.Checked := True;
            shaRight  : actAlignToRight.Checked  := True;
          end;
          case Subtitles[NodeIndex].VAlign of
            svaBottom : actVAlignToBottom.Checked := True;
            svaCenter : actVAlignToMiddle.Checked := True;
            svaTop    : actVAlignToTop.Checked    := True;
          end;

          actExtendLengthToPrevious.Enabled := (NodeIndex > 0);
          actExtendLengthToNext.Enabled     := NodeIndex < Subtitles.Count-1;
          actSetDefaultGap.Enabled          := actExtendLengthToNext.Enabled;
          tedPause.Enabled                  := actSetDefaultGap.Enabled;

          actPushFirstLineToPreviousEntry.Enabled  := actExtendLengthToPrevious.Enabled;
          actPullLastLineFromPreviousEntry.Enabled := actPushFirstLineToPreviousEntry.Enabled;
          actPushLastLineToNextEntry.Enabled       := actExtendLengthToNext.Enabled;
          actPullFirstLineFromNextEntry.Enabled    := actPushLastLineToNextEntry.Enabled;

          actMergeWithNext.Enabled     := actExtendLengthToNext.Enabled;
          actMergeWithPrevious.Enabled := actExtendLengthToPrevious.Enabled;

          cboActor.Tag  := 1;
          cboActor.Text := Subtitles[NodeIndex].Actor;
          cboActor.Tag  := 0;

          CheckForTranslationMemory(NodeIndex);
          CheckForTerminology(NodeIndex);
        end
        else
        begin
          tedDuration.SetValueOnly(Range(tedFinal.Value - tedInitial.Value, 0, tedFinal.Value));
          tedPause.SetValueOnly(0);
          //mmoText.Text              := ''; //moved to VSTFocusChanged
          //mmoTranslation.Text       := '';
          actAlignToNone.Checked    := False;
          actAlignToLeft.Checked    := False;
          actAlignToCenter.Checked  := False;
          actAlignToRight.Checked   := False;
          actVAlignToBottom.Checked := False;
          actVAlignToMiddle.Checked := False;
          actVAlignToTop.Checked    := False;

          actExtendLengthToPrevious.Enabled  := True;
          actExtendLengthToNext.Enabled      := True;
          actSetDefaultGap.Enabled           := NodeIndex < Subtitles.Count-1;
          // one duration or gap for several entries makes their times messy
          // (and going back doesn't restore them): only start/end shift them
          tedDuration.Enabled                := False;
          tedPause.Enabled                   := False;
          actDistributeEntriesEvenly.Enabled := True;
        end;
        actAutomaticDuration.Enabled := True;
      end;
      UpdateCPSAndTexts(NodeIndex);

      if AInvalidate then
      begin
        VST.Invalidate;
        WAVE.DoUpdate;
      end;

      UpdateStatusBar;
    finally
      VSTEndUpdate(VST);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetCoolBarMinWidth(const ACoolbar: TCoolbar; const AAutosize: Boolean = False);
var
  i, w : Integer;
begin
  // the width the band needs for its control, in pixels: the design time
  // width of the controls (another dpi, the form is designed at 120) left a
  // space between the bands on the first start
  ACoolbar.BeginUpdate;
  try
    for i := 0 to ACoolbar.Bands.Count-1 do
      if ACoolbar.Bands[i].Control <> NIL then
        with ACoolbar.Bands[i] do
        begin
          w := Width;
          Control.InvalidatePreferredSize;
          MinWidth := 0;
          AutosizeWidth;
          MinWidth := Width;
          if not AAutosize then
            if w > MinWidth then Width := w;
        end;
  finally
    ACoolbar.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

// once the main form is shown, with the controls already scaled and sized
procedure FitCoolBars;
begin
  with frmMain do
  begin
    SetCoolBarMinWidth(CoolBarMain, CoolBarsFirstStart);
    SetCoolBarMinWidth(CoolBarEditor, CoolBarsFirstStart);
    SetCoolBarMinWidth(CoolBarWaveform, CoolBarsFirstStart);
    SetCoolBarMinWidth(CoolBarVideo, CoolBarsFirstStart);
  end;
  CoolBarsFirstStart := False;
end;

// -----------------------------------------------------------------------------

procedure UpdateCoolBar(const ACoolbar: TCoolbar; const ABandFromControl: TControl; const AVisible: Boolean);
var
  i, x : Integer;
  Band : TCoolBand;
begin
  with frmMain do
  begin
    if ABandFromControl <> NIL then
    begin
      Band := ACoolbar.Bands.FindBand(ABandFromControl);
      if Band <> NIL then
        Band.Visible := AVisible;
    end;

    x := 0;
    for i := 0 to ACoolbar.Bands.Count-1 do
      if ACoolbar.Bands[i].Visible then
        Inc(x);

    ACoolbar.Visible := x > 0;
  end;
end;

// -----------------------------------------------------------------------------

procedure ShowCustomHint(const Text: String);
var
  R: TRect;
  P: TPoint;
begin
  with Workspace do
  begin
    // 1. Limpieza si no hay texto
    if Text = '' then
    begin
      if (HintWindow <> NIL) and HintWindow.Visible then
      begin
        HintWindow.ReleaseHandle;
        FreeAndNil(HintWindow);
      end;
      HintText := '';
      Exit;
    end;

    // 2. Si el texto es idéntico salir
    if (HintWindow <> NIL) and (HintText = Text) then Exit;

    HintText := Text;

    // 3. Crear instancia si no existe
    if HintWindow = nil then
    begin
      HintWindow := THintWindow.Create(Application);
      HintWindow.Color := Application.HintColor;
    end;

    // 4. Calcular el nuevo rectángulo
    R := HintWindow.CalcHintRect(Screen.DesktopWidth, HintText, NIL);
    P := Mouse.CursorPos;
    OffsetRect(R, P.X + 16, P.Y + 16);

    // Ajuste por si se sale de la pantalla a la derecha
    if R.Right > Screen.DesktopWidth then
      OffsetRect(R, -(R.Width + 20), 0);

    if HintWindow.Visible then
    begin
      // Si ya es visible, solo actualizamos el texto interno,
      // movemos la ventana y pedimos un repintado.
      HintWindow.Caption := HintText;
      HintWindow.BoundsRect := R;
      HintWindow.Invalidate;
      HintWindow.Update;
    end
    else
    begin
      // Solo usamos ActivateHint si la ventana estaba oculta.
      HintWindow.ActivateHint(R, HintText);
    end;
  end;
end;

// -----------------------------------------------------------------------------

{$IFNDEF WINDOWS}
procedure PrepareCustomControls(const AForm: TForm);

  procedure CheckControl(const C: TComponent);
  var
    i: Integer;
  begin
    for i := 0 to C.ComponentCount-1 do
      // the child, not the layout (it raised EInvalidCast)
      if (C.Components[i] is TUWCheckBox) then
        TUWCheckBox(C.Components[i]).AutoSize := True
      else if (C.Components[i] is TUWRadioButton) then
        TUWRadioButton(C.Components[i]).AutoSize := True
      else if (C.Components[i] is TUWLayout) then
        CheckControl(C.Components[i]);
  end;

var
  C: TComponent;
begin
  for C in AForm do
    if (C is TUWCheckBox) then
      (C as TUWCheckBox).AutoSize := True
    else if (C is TUWRadioButton) then
      (C as TUWRadioButton).AutoSize := True
    else if (C is TUWLayout) then
      CheckControl(C);
end;
{$ENDIF}

// -----------------------------------------------------------------------------

end.

