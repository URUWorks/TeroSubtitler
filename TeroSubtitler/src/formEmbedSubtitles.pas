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

unit formEmbedSubtitles;

// Video with subtitle tracks: the subtitles are added to a copy of the video
// as tracks (soft subtitles) with FFmpeg, without re-encoding the video or
// the audio (-c copy). Matroska keeps ASS styles and image subtitles (PGS,
// VobSub), MP4 and MOV only hold text (mov_text)

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, LCLIntf,
  LCLType, laz.VirtualTrees, LCLTranslator, ComCtrls, procLocalize, FGL;

type

  { TEmbedTrack }

  TEmbedTrackSource = (etsVideo, etsSubtitle, etsTranslation, etsFile);

  PEmbedTrack = ^TEmbedTrack;
  TEmbedTrack = record
    Checked  : Boolean;
    Source   : TEmbedTrackSource;
    StreamId : Integer;  // etsVideo: the stream in the video
    FileName : String;   // etsFile
    Codec    : String;   // etsVideo: the FFmpeg codec, otherwise the format name
    Image    : Boolean;  // PGS, VobSub, DVB...: Matroska only
    ASS      : Boolean;  // ASS/SSA: kept as ASS in Matroska
    Language : String;   // ISO 639-2
    Title    : String;
    Default  : Boolean;
    Forced   : Boolean;
    TempFile : String;   // the file given to FFmpeg (see PrepareTrackFiles)
  end;

  TEmbedTrackList = specialize TFPGList<PEmbedTrack>;

  { TfrmEmbedSubtitles }

  TfrmEmbedSubtitles = class(TForm)
    btnAdd: TButton;
    btnClose: TButton;
    btnCreate: TButton;
    btnRemove: TButton;
    btnVideo: TButton;
    cboFormat: TComboBox;
    cboLanguage: TComboBox;
    chkDefault: TCheckBox;
    chkForced: TCheckBox;
    edtTitle: TEdit;
    edtVideo: TEdit;
    lblFormat: TLabel;
    lblLanguage: TLabel;
    lblState: TLabel;
    lblTitle: TLabel;
    lblVideo: TLabel;
    prbProgress: TProgressBar;
    VST: TLazVirtualStringTree;
    procedure btnAddClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure btnCreateClick(Sender: TObject);
    procedure btnRemoveClick(Sender: TObject);
    procedure btnVideoClick(Sender: TObject);
    procedure cboFormatChange(Sender: TObject);
    procedure cboLanguageChange(Sender: TObject);
    procedure chkDefaultChange(Sender: TObject);
    procedure chkForcedChange(Sender: TObject);
    procedure edtTitleChange(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure VSTAdvancedHeaderDraw(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
    procedure VSTChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure VSTFocusChanged(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex);
    procedure VSTGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure VSTHeaderDrawQueryElements(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
    procedure VSTInitNode(Sender: TBaseVirtualTree; ParentNode,
      Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
    procedure VSTPaintText(Sender: TBaseVirtualTree;
      const TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
      TextType: TVSTTextType);
    procedure VSTResize(Sender: TObject);
  private
    FList: TEmbedTrackList;
    FUpdating: Boolean;
    FRunning: Boolean;
    FOutputFileName: String;
    FTempDir: String;
    function IsMatroska: Boolean;
    function FocusedTrack: PEmbedTrack;
    function AddTrack(const ASource: TEmbedTrackSource): PEmbedTrack;
    function AddFileTrack(const AFileName: String): Boolean;
    function OutputExtension: String;
    function SubtitleCodec(const ATrack: PEmbedTrack): String;
    function FormatText(const ATrack: PEmbedTrack): String;
    function PrepareTrackFiles: Boolean;
    function BuildParams(const AOutput: String): TStringArray;
    procedure AddTeroTracks;
    procedure ScanVideo(const AFileName: String);
    procedure FreeTrackList;
    procedure RefreshList;
    procedure ShowFocusedTrack;
    procedure UncheckImageTracks;
    procedure UpdateControls;
    procedure SetControlsEnabled(const AValue: Boolean);
    procedure DeleteTempFiles;
    procedure OpenFolderClick(Sender: TObject);
  end;

var
  frmEmbedSubtitles: TfrmEmbedSubtitles;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procVST, procColorTheme, procDialogs, procFiles,
  procImportFromVideo, FileUtil, StrUtils, UWSubtitleAPI, UWSubtitleAPI.Formats,
  UWSystem.ThreadProcess, UWSystem.Process, UWSystem.TimeUtils,
  UWSystem.Globalization, formMain;

{$R *.lfm}

const
  // cboFormat
  efMatroska = 0;
  efMP4      = 1;
  efMOV      = 2;

  CheckMark = #$E2#$9C#$93; // U+2713
  Arrow     = ' '#$E2#$86#$92' '; // U+2192

var
  CancelEmbed  : Boolean = False;
  FFmpegErrors : String = ''; // what FFmpeg wrote besides the progress
  // the languages chosen for the subtitle and the translation, for the next time
  LastTextLanguage        : String = 'und';
  LastTranslationLanguage : String = 'und';

// -----------------------------------------------------------------------------

// "Spanish (spa)" -> "spa"
function LanguageFromItem(const AItem: String): String;
var
  a, b: Integer;
begin
  Result := '';
  a := RPos('(', AItem);
  b := RPos(')', AItem);
  if (a > 0) and (b > a) then
    Result := Copy(AItem, a+1, b-a-1);
end;

// -----------------------------------------------------------------------------

function LanguageItem(const ACode: String): String;
var
  s: String;
begin
  s := ISO_639_2CodeToName(ACode);
  if s = '' then s := ACode;
  Result := Format('%s (%s)', [s, ACode]);
end;

// -----------------------------------------------------------------------------

// the language and "forced" in a file name: movie.spa.forced.srt
procedure LanguageFromFileName(const AFileName: String; out ALanguage: String; out AForced: Boolean);
var
  Parts: TStringArray;
  s: String;
  i: Integer;
begin
  ALanguage := 'und';
  AForced   := False;
  s := ChangeFileExt(ExtractFileName(AFileName), '');
  Parts := s.Split('.');
  for i := 1 to High(Parts) do
    if SameText(Parts[i], 'forced') then
      AForced := True
    else if (Length(Parts[i]) = 3) and (ISO_639_2CodeToName(Parts[i]) <> '') then
      ALanguage := LowerCase(Parts[i]);
end;

// -----------------------------------------------------------------------------

{ TfrmEmbedSubtitles }

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.FormCreate(Sender: TObject);
var
  i: Integer;
  s: String;
begin
  VSTAddColumn(VST, lngesTrack, 200, taLeftJustify);
  VSTAddColumn(VST, lngseCodec, 100, taLeftJustify);
  VSTAddColumn(VST, lngseLanguage, 100);
  VSTAddColumn(VST, lngesTitle, 100, taLeftJustify);
  VSTAddColumn(VST, lngesDefault, 80, taCenter);
  VSTAddColumn(VST, lngesForced, 80, taCenter);

  cboFormat.Items.Add('Matroska (.mkv)');
  cboFormat.Items.Add('MP4 (.mp4)');
  cboFormat.Items.Add('QuickTime (.mov)');
  cboFormat.ItemIndex := efMatroska;

  cboLanguage.Items.BeginUpdate;
  try
    cboLanguage.Sorted := True;
    i := 0;
    s := ISO_639_2CodeFromIndex(i);
    while s <> '' do
    begin
      if ISO_639_2CodeToName(s) <> '' then
        cboLanguage.Items.Add(LanguageItem(s));
      Inc(i);
      s := ISO_639_2CodeFromIndex(i);
    end;
  finally
    cboLanguage.Items.EndUpdate;
  end;

  FList     := TEmbedTrackList.Create;
  FUpdating := False;
  FRunning  := False;
  FTempDir  := ConcatPaths([GetTempDir, 'tsembedtmp']);
  CancelEmbed := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  DeleteTempFiles;
  FreeTrackList;
  FreeAndNil(FList);
  CloseAction := caFree;
  frmEmbedSubtitles := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.FormCloseQuery(Sender: TObject;
  var CanClose: Boolean);
begin
  CanClose := not FRunning;
  if FRunning then CancelEmbed := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.FormShow(Sender: TObject);
var
  ext: String;
begin
  CheckColorTheme(Self);
  VSTResize(NIL);

  // the video open in Tero
  if frmMain.MPV.Core.IsMediaLoaded and FileExists(frmMain.MPV.Core.FileName) then
  begin
    edtVideo.Text := frmMain.MPV.Core.FileName;
    ext := LowerCase(ExtractFileExt(edtVideo.Text));
    if (ext = '.mp4') or (ext = '.m4v') then
      cboFormat.ItemIndex := efMP4
    else if ext = '.mov' then
      cboFormat.ItemIndex := efMOV;

    Application.ProcessMessages;
    ScanVideo(edtVideo.Text);
  end;

  AddTeroTracks;
  if not IsMatroska then UncheckImageTracks;
  RefreshList;
end;

// -----------------------------------------------------------------------------

function TfrmEmbedSubtitles.IsMatroska: Boolean;
begin
  Result := cboFormat.ItemIndex = efMatroska;
end;

// -----------------------------------------------------------------------------

function TfrmEmbedSubtitles.OutputExtension: String;
begin
  case cboFormat.ItemIndex of
    efMP4 : Result := '.mp4';
    efMOV : Result := '.mov';
  else
    Result := '.mkv';
  end;
end;

// -----------------------------------------------------------------------------

function TfrmEmbedSubtitles.FocusedTrack: PEmbedTrack;
begin
  Result := NIL;
  if Assigned(VST.FocusedNode) and (VST.FocusedNode^.Index < Cardinal(FList.Count)) then
    Result := FList[VST.FocusedNode^.Index];
end;

// -----------------------------------------------------------------------------

function TfrmEmbedSubtitles.AddTrack(const ASource: TEmbedTrackSource): PEmbedTrack;
begin
  New(Result);
  Result^.Checked  := True;
  Result^.Source   := ASource;
  Result^.StreamId := -1;
  Result^.FileName := '';
  Result^.Codec    := '';
  Result^.Image    := False;
  Result^.ASS      := False;
  Result^.Language := 'und';
  Result^.Title    := '';
  Result^.Default  := False;
  Result^.Forced   := False;
  Result^.TempFile := '';
  FList.Add(Result);
end;

// -----------------------------------------------------------------------------

// the subtitle (and the translation) open in Tero, after the video tracks
procedure TfrmEmbedSubtitles.AddTeroTracks;
var
  Track: PEmbedTrack;
  i: Integer;
  AnyDefault: Boolean;
begin
  if Subtitles.Count = 0 then Exit;

  AnyDefault := False;
  for i := 0 to FList.Count-1 do
    if FList[i]^.Default then AnyDefault := True;

  Track := AddTrack(etsSubtitle);
  Track^.ASS      := Subtitles.Format = sfAdvancedSubStationAlpha;
  Track^.Language := LastTextLanguage;
  Track^.Default  := not AnyDefault;

  if Workspace.TranslatorMode then
  begin
    Track := AddTrack(etsTranslation);
    Track^.ASS      := Subtitles.Format = sfAdvancedSubStationAlpha;
    Track^.Language := LastTranslationLanguage;
  end;
end;

// -----------------------------------------------------------------------------

function TfrmEmbedSubtitles.AddFileTrack(const AFileName: String): Boolean;
var
  Track: PEmbedTrack;
  ext, lang, fn: String;
  forced: Boolean;
  Subs: TUWSubtitles;
begin
  Result := False;
  fn  := AFileName;
  ext := LowerCase(ExtractFileExt(fn));

  // VobSub: FFmpeg reads the .idx, with the .sub next to it
  if ext = '.sub' then
  begin
    if FileExists(ChangeFileExt(fn, '.idx')) then
    begin
      fn  := ChangeFileExt(fn, '.idx');
      ext := '.idx';
    end
    else if FileExists(ChangeFileExt(fn, '.IDX')) then
    begin
      fn  := ChangeFileExt(fn, '.IDX');
      ext := '.idx';
    end;
  end;

  if ext = '.idx' then
  begin
    if not FileExists(ChangeFileExt(fn, '.sub')) and not FileExists(ChangeFileExt(fn, '.SUB')) then
    begin
      ShowErrorMessageDialog(Format(lngesVobSubFiles, [ExtractFileName(fn)]));
      Exit;
    end;
    Track := AddTrack(etsFile);
    Track^.Codec := 'VobSub';
    Track^.Image := True;
  end
  else if ext = '.sup' then
  begin
    Track := AddTrack(etsFile);
    Track^.Codec := 'Blu-ray (PGS)';
    Track^.Image := True;
  end
  else
  begin
    // read with Tero: any format it opens, any encoding
    Subs := TUWSubtitles.Create;
    try
      if not Subs.LoadFromFile(fn, NIL, GetFPSInfo) or (Subs.Count = 0) then
      begin
        ShowErrorMessageDialog(Format(lngesCantReadFile, [ExtractFileName(fn)]));
        Exit;
      end;
      Track := AddTrack(etsFile);
      Track^.Codec := FormatToName(Subs.Format);
      Track^.ASS   := Subs.Format = sfAdvancedSubStationAlpha;
    finally
      Subs.Free;
    end;
  end;

  Track^.FileName := fn;
  LanguageFromFileName(fn, lang, forced);
  Track^.Language := lang;
  Track^.Forced   := forced;

  if Track^.Image and not IsMatroska then
    Track^.Checked := False;

  Result := True;
end;

// -----------------------------------------------------------------------------

// the subtitle tracks the video already has, they are kept unless unchecked
procedure TfrmEmbedSubtitles.ScanVideo(const AFileName: String);
var
  i, x : Integer;
  Params : TStringArray;
  Output : TStringList = NIL;
  s, line, dur : String;
  Track : PEmbedTrack = NIL;
  Kind : TVideoSubtitleKind;
begin
  FreeTrackList;
  prbProgress.Max := 0;
  if AFileName.IsEmpty or not FileExists(AFileName) then Exit;

  if not FileExists(Tools.FFmpeg) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  lblState.Caption := lngseAnalyzingFile;
  Application.ProcessMessages;
  try
    ExecuteAppLoop(Tools.FFmpeg, ['-hide_banner', '-i', AFileName], Output);
    if Output = NIL then Exit;

    dur := '';
    for i := 0 to Output.Count-1 do
    begin
      line := Trim(Output[i]);

      if line.StartsWith('Duration: ') and dur.IsEmpty then
        dur := Trim(Copy(line, 11, Pos(',', line)-11))
      else if line.StartsWith('Stream #') then
      begin
        Track := NIL;
        // Stream #0:2(spa): Subtitle: subrip (srt) (default) (forced)
        // Stream #0:3[0x4](eng): Subtitle: mov_text (tx3g / 0x67337874)
        Params := line.Split(' ');
        if (Length(Params) >= 4) and SameText(Params[2], 'Subtitle:') then
        begin
          s := Params[1];
          x := Pos(':', s);
          Delete(s, 1, x);
          x := 1;
          while (x <= Length(s)) and (s[x] in ['0'..'9']) do Inc(x);
          x := StrToIntDef(Copy(s, 1, x-1), -1);
          if x < 0 then Continue;

          Track := AddTrack(etsVideo);
          Track^.StreamId := x;
          Track^.Codec    := Params[3].TrimRight([',']);
          Kind := VideoSubtitleKind(Track^.Codec);
          Track^.Image    := not (Kind in [vskText, vskASS]);
          Track^.ASS      := Kind = vskASS;

          s := Params[1];
          if (Pos('(', s) > 0) and (Pos(')', s) > Pos('(', s)) then
            Track^.Language := Copy(s, Pos('(', s)+1, Pos(')', s)-Pos('(', s)-1);

          Track^.Default := Pos('(default)', line) > 0;
          Track^.Forced  := Pos('(forced)', line) > 0;
        end;
      end
      // the metadata of the last stream: "title           : Signs"
      else if Assigned(Track) and line.StartsWith('title') and (Pos(':', line) > 0) and
        (Trim(Copy(line, 1, Pos(':', line)-1)) = 'title') then
        Track^.Title := Trim(Copy(line, Pos(':', line)+1, Length(line)));
    end;

    if not dur.IsEmpty then
      prbProgress.Max := StringToTime(dur);
  finally
    Output.Free;
    lblState.Caption := '';
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.FreeTrackList;
var
  i: Integer;
begin
  if FList = NIL then Exit;
  for i := 0 to FList.Count-1 do
    Dispose(PEmbedTrack(FList[i]));

  FList.Clear;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.RefreshList;
begin
  VST.RootNodeCount := 0;
  VST.RootNodeCount := FList.Count;
  if (FList.Count > 0) then
  begin
    VST.FocusedNode := VST.GetFirst;
    VST.Selected[VST.FocusedNode] := True;
  end;
  ShowFocusedTrack;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.ShowFocusedTrack;
var
  Track: PEmbedTrack;
  s: String;
begin
  Track := FocusedTrack;
  FUpdating := True;
  try
    if Assigned(Track) then
    begin
      s := LanguageItem(Track^.Language);
      if cboLanguage.Items.IndexOf(s) < 0 then
        cboLanguage.Items.Add(s);
      cboLanguage.ItemIndex := cboLanguage.Items.IndexOf(s);
      edtTitle.Text      := Track^.Title;
      chkDefault.Checked := Track^.Default;
      chkForced.Checked  := Track^.Forced;
    end
    else
    begin
      cboLanguage.ItemIndex := -1;
      edtTitle.Text      := '';
      chkDefault.Checked := False;
      chkForced.Checked  := False;
    end;
  finally
    FUpdating := False;
  end;
  UpdateControls;
end;

// -----------------------------------------------------------------------------

// MP4 and MOV only hold text subtitles
procedure TfrmEmbedSubtitles.UncheckImageTracks;
var
  i: Integer;
  Node: PVirtualNode;
  Any: Boolean;
begin
  Any := False;
  for i := 0 to FList.Count-1 do
    if FList[i]^.Image and FList[i]^.Checked then
    begin
      FList[i]^.Checked := False;
      Any := True;
    end;

  Node := VST.GetFirst;
  while Assigned(Node) do
  begin
    if Node^.Index < Cardinal(FList.Count) then
      if FList[Node^.Index]^.Checked then
        Node^.CheckState := csCheckedNormal
      else
        Node^.CheckState := csUncheckedNormal;
    Node := VST.GetNext(Node);
  end;
  VST.Invalidate;

  if Any then
    lblState.Caption := lngesImageTracksUnchecked
  else
    lblState.Caption := '';
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.UpdateControls;
var
  Track: PEmbedTrack;
  OK: Boolean;
begin
  if FRunning then Exit;
  Track := FocusedTrack;
  OK := Assigned(Track);

  cboLanguage.Enabled := OK;
  edtTitle.Enabled    := OK;
  chkDefault.Enabled  := OK;
  chkForced.Enabled   := OK;
  btnRemove.Enabled   := OK and (Track^.Source = etsFile);
  btnCreate.Enabled   := FileExists(edtVideo.Text) and (FList.Count > 0);
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.SetControlsEnabled(const AValue: Boolean);
begin
  edtVideo.Enabled    := AValue;
  btnVideo.Enabled    := AValue;
  VST.Enabled         := AValue;
  btnAdd.Enabled      := AValue;
  btnRemove.Enabled   := AValue;
  cboLanguage.Enabled := AValue;
  edtTitle.Enabled    := AValue;
  chkDefault.Enabled  := AValue;
  chkForced.Enabled   := AValue;
  cboFormat.Enabled   := AValue;
  btnCreate.Enabled   := AValue;

  prbProgress.Visible := not AValue;
  lblState.Visible    := AValue;

  if AValue then
    btnClose.Caption := lngbtnClose
  else
    btnClose.Caption := lngbtnCancel;

  if AValue then UpdateControls;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTAdvancedHeaderDraw(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
begin
  if (hpeBackground in Elements) then
  begin
    PaintInfo.TargetCanvas.Brush.Color := ColorThemeInstance.Colors.Window;

    if Assigned(PaintInfo.Column) then
      DrawFrameControl(PaintInfo.TargetCanvas.Handle, PaintInfo.PaintRectangle, DFC_BUTTON, DFCS_FLAT or DFCS_ADJUSTRECT);

    PaintInfo.TargetCanvas.FillRect(PaintInfo.PaintRectangle);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTHeaderDrawQueryElements(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
begin
  if ColorThemeInstance.GetRealColorMode = cmDark then
    Elements := [hpeBackground];
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTInitNode(Sender: TBaseVirtualTree; ParentNode,
  Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
begin
  Node^.CheckType := ctCheckBox;
  if FList[Node^.Index]^.Checked then
    Node^.CheckState := csCheckedNormal
  else
    Node^.CheckState := csUncheckedNormal;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTChecked(Sender: TBaseVirtualTree;
  Node: PVirtualNode);
begin
  if Assigned(Node) and (Node^.Index < Cardinal(FList.Count)) then
  begin
    FList[Node^.Index]^.Checked := Node^.CheckState = csCheckedNormal;
    // an image track can't go in MP4/MOV
    if FList[Node^.Index]^.Checked and FList[Node^.Index]^.Image and not IsMatroska then
    begin
      FList[Node^.Index]^.Checked := False;
      Node^.CheckState := csUncheckedNormal;
      lblState.Caption := lngesImageNotInMP4;
    end;
  end;
  UpdateControls;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTFocusChanged(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex);
begin
  ShowFocusedTrack;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTGetText(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType;
  var CellText: String);
var
  Track: PEmbedTrack;
begin
  CellText := '';
  if Node^.Index >= Cardinal(FList.Count) then Exit;
  Track := FList[Node^.Index];

  case Column of
    0: case Track^.Source of
         etsVideo       : CellText := Format(lngesVideoTrack, [Track^.StreamId]);
         etsSubtitle    : CellText := lngesTeroSubtitle;
         etsTranslation : CellText := lngesTeroTranslation;
         etsFile        : CellText := ExtractFileName(Track^.FileName);
       end;
    1: CellText := FormatText(Track);
    2: CellText := Track^.Language;
    3: CellText := Track^.Title;
    4: if Track^.Default then CellText := CheckMark;
    5: if Track^.Forced then CellText := CheckMark;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTPaintText(Sender: TBaseVirtualTree;
  const TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  TextType: TVSTTextType);
begin
  // the image tracks that can't go in MP4/MOV, grayed
  if (Node^.Index < Cardinal(FList.Count)) and FList[Node^.Index]^.Image and
    not IsMatroska and not VST.Selected[Node] then
    TargetCanvas.Font.Color := clGrayText;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.VSTResize(Sender: TObject);
var
  c, wCols: Integer;
begin
  // Track, Format, Language, Title: the rest; Default and Forced: fixed
  wCols := VST.Width - VST.Header.Columns[4].Width - VST.Header.Columns[5].Width -
    GetSystemMetrics(SM_CXVSCROLL) - 4;
  VST.Header.Columns[0].Width := wCols * 34 div 100;
  VST.Header.Columns[1].Width := wCols * 26 div 100;
  VST.Header.Columns[2].Width := wCols * 12 div 100;
  c := wCols - VST.Header.Columns[0].Width - VST.Header.Columns[1].Width - VST.Header.Columns[2].Width;
  VST.Header.Columns[3].Width := c;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.cboLanguageChange(Sender: TObject);
var
  Track: PEmbedTrack;
  s: String;
begin
  if FUpdating then Exit;
  Track := FocusedTrack;
  if not Assigned(Track) then Exit;

  s := LanguageFromItem(cboLanguage.Text);
  if s = '' then Exit;
  Track^.Language := s;

  case Track^.Source of
    etsSubtitle    : LastTextLanguage := s;
    etsTranslation : LastTranslationLanguage := s;
  end;
  VST.InvalidateNode(VST.FocusedNode);
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.edtTitleChange(Sender: TObject);
var
  Track: PEmbedTrack;
begin
  if FUpdating then Exit;
  Track := FocusedTrack;
  if not Assigned(Track) then Exit;

  Track^.Title := edtTitle.Text;
  VST.InvalidateNode(VST.FocusedNode);
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.chkDefaultChange(Sender: TObject);
var
  Track: PEmbedTrack;
  i: Integer;
begin
  if FUpdating then Exit;
  Track := FocusedTrack;
  if not Assigned(Track) then Exit;

  // only one default track: the one the players show
  if chkDefault.Checked then
    for i := 0 to FList.Count-1 do
      FList[i]^.Default := False;

  Track^.Default := chkDefault.Checked;
  VST.Invalidate;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.chkForcedChange(Sender: TObject);
var
  Track: PEmbedTrack;
begin
  if FUpdating then Exit;
  Track := FocusedTrack;
  if not Assigned(Track) then Exit;

  Track^.Forced := chkForced.Checked;
  VST.InvalidateNode(VST.FocusedNode);
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.cboFormatChange(Sender: TObject);
begin
  if not IsMatroska then
    UncheckImageTracks
  else
    lblState.Caption := '';

  VST.Invalidate;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.btnVideoClick(Sender: TObject);
var
  s: String;
begin
  s := GetFileFromOpenDialog(edtVideo.Text);
  if (s = '') or SameText(s, edtVideo.Text) then Exit;

  edtVideo.Text := s;
  ScanVideo(s);
  AddTeroTracks;
  if not IsMatroska then UncheckImageTracks;
  RefreshList;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.btnAddClick(Sender: TObject);
var
  i: Integer;
  Added: Boolean;
begin
  with TOpenDialog.Create(Self) do
  try
    Title   := lngOpenFile;
    Filter  := Subtitles.FillDialogFilter('');
    Filter  := lngAllSupportedFiles + ' (*.*)|*.*|Blu-ray (*.sup)|*.sup|VobSub (*.idx)|*.idx|' + Filter;
    Options := Options + [ofFileMustExist, ofAllowMultiSelect];

    if Execute then
    begin
      Added := False;
      for i := 0 to Files.Count-1 do
        if AddFileTrack(Files[i]) then
          Added := True;

      if Added then
      begin
        VST.RootNodeCount := 0;
        VST.RootNodeCount := FList.Count;
        VST.FocusedNode := VST.GetLast;
        VST.Selected[VST.FocusedNode] := True;
        ShowFocusedTrack;
      end;
    end;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.btnRemoveClick(Sender: TObject);
var
  Track: PEmbedTrack;
  i: Integer;
begin
  Track := FocusedTrack;
  if not Assigned(Track) or (Track^.Source <> etsFile) then Exit;

  i := FList.IndexOf(Track);
  Dispose(Track);
  FList.Delete(i);

  VST.RootNodeCount := 0;
  VST.RootNodeCount := FList.Count;
  if FList.Count > 0 then
  begin
    if i >= FList.Count then i := FList.Count-1;
    VST.FocusedNode := VST.GetFirst;
    while Assigned(VST.FocusedNode) and (VST.FocusedNode^.Index < Cardinal(i)) do
      VST.FocusedNode := VST.GetNext(VST.FocusedNode);
    VST.Selected[VST.FocusedNode] := True;
  end;
  ShowFocusedTrack;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.btnCloseClick(Sender: TObject);
begin
  if FRunning then
    CancelEmbed := True
  else
    Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.OpenFolderClick(Sender: TObject);
begin
  OpenDocument(ExtractFileDir(FOutputFileName));
end;

// -----------------------------------------------------------------------------

// the codec of a track in the video
function TfrmEmbedSubtitles.SubtitleCodec(const ATrack: PEmbedTrack): String;
var
  c: String;
begin
  c := LowerCase(ATrack^.Codec);
  if not IsMatroska then
  begin
    if (ATrack^.Source = etsVideo) and (c = 'mov_text') then
      Result := 'copy'
    else
      Result := 'mov_text';
  end
  else if (ATrack^.Source = etsVideo) and
    ((c = 'mov_text') or (c = 'eia_608') or (c = 'ttml') or (c = 'text')) then
    // text that Matroska can't hold as it is
    Result := 'srt'
  else
    Result := 'copy'; // the .srt/.ass written by Tero, PGS, VobSub...
end;

// -----------------------------------------------------------------------------

// what the track is and what is written to the video: "ass -> mov_text"
function TfrmEmbedSubtitles.FormatText(const ATrack: PEmbedTrack): String;
var
  Target: String;
begin
  if ATrack^.Image then
    Exit(ATrack^.Codec)
  else if not IsMatroska then
    Target := 'mov_text'
  else if ATrack^.Source = etsVideo then
  begin
    if SubtitleCodec(ATrack) = 'srt' then
      Target := FormatToName(sfSubRip)
    else
      Target := ATrack^.Codec;
  end
  else if ATrack^.ASS then
    Target := FormatToName(sfAdvancedSubStationAlpha)
  else
    Target := FormatToName(sfSubRip);

  if (ATrack^.Codec = '') or SameText(ATrack^.Codec, Target) then
    Result := Target
  else
    Result := ATrack^.Codec + Arrow + Target;
end;

// -----------------------------------------------------------------------------

// the texts are written as UTF-8 .srt, or .ass in Matroska (with the styles)
function TfrmEmbedSubtitles.PrepareTrackFiles: Boolean;

  function TempName(const AIndex: Integer; const AASS: Boolean): String;
  begin
    if AASS and IsMatroska then
      Result := ConcatPaths([FTempDir, Format('%d.ass', [AIndex])])
    else
      Result := ConcatPaths([FTempDir, Format('%d.srt', [AIndex])]);
  end;

  function FormatOf(const AFileName: String): TUWSubtitleFormats;
  begin
    if LowerCase(ExtractFileExt(AFileName)) = '.ass' then
      Result := sfAdvancedSubStationAlpha
    else
      Result := sfSubRip;
  end;

var
  i: Integer;
  Track: PEmbedTrack;
  Subs: TUWSubtitles;
  Mode: TSubtitleMode;
begin
  Result := False;
  if not DirectoryExists(FTempDir) and not ForceDirectories(FTempDir) then Exit;

  for i := 0 to FList.Count-1 do
  begin
    Track := FList[i];
    Track^.TempFile := '';
    if not Track^.Checked or (Track^.Source = etsVideo) then Continue;

    case Track^.Source of
      etsSubtitle, etsTranslation:
        begin
          Track^.TempFile := TempName(i, Track^.ASS);
          if Track^.Source = etsSubtitle then
            Mode := smText
          else
            Mode := smTranslation;

          if not Subtitles.SaveToFile(Track^.TempFile, Workspace.FPS.OutputFPS, TEncoding.UTF8,
            FormatOf(Track^.TempFile), Mode) then
          begin
            ShowErrorMessageDialog(lngesFailed);
            Exit;
          end;
        end;
      etsFile:
        if Track^.Image then
          Track^.TempFile := Track^.FileName
        else
        begin
          Subs := TUWSubtitles.Create;
          try
            Subs.WriteBOM := False;
            Track^.TempFile := TempName(i, Track^.ASS);
            if not Subs.LoadFromFile(Track^.FileName, NIL, GetFPSInfo) or
              not Subs.SaveToFile(Track^.TempFile, GetFPSInfo, TEncoding.UTF8, FormatOf(Track^.TempFile), smText) then
            begin
              ShowErrorMessageDialog(Format(lngesCantReadFile, [ExtractFileName(Track^.FileName)]));
              Exit;
            end;
          finally
            Subs.Free;
          end;
        end;
    end;
  end;

  Result := True;
end;

// -----------------------------------------------------------------------------

function TfrmEmbedSubtitles.BuildParams(const AOutput: String): TStringArray;
var
  Args: TStringList;
  i, n, inp, Offset: Integer;
  Inputs: array of Integer;
  disp: String;
  fs: TFormatSettings;
begin
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';

  // the subtitle of Tero has the times of the entries: video time + offset
  if SameText(edtVideo.Text, frmMain.MPV.Core.FileName) then
    Offset := Workspace.VideoOffset
  else
    Offset := 0;

  Args := TStringList.Create;
  try
    Args.AddStrings(['-nostdin', '-hide_banner', '-loglevel', 'error', '-stats', '-i', edtVideo.Text]);

    // one input for each new track
    SetLength(Inputs, FList.Count);
    inp := 0;
    for i := 0 to FList.Count-1 do
    begin
      Inputs[i] := 0;
      if FList[i]^.Checked and (FList[i]^.Source <> etsVideo) then
      begin
        if (FList[i]^.Source in [etsSubtitle, etsTranslation]) and (Offset <> 0) then
          Args.AddStrings(['-itsoffset', FormatFloat('0.000', -Offset / 1000, fs)]);
        Args.AddStrings(['-i', FList[i]^.TempFile]);
        Inc(inp);
        Inputs[i] := inp;
      end;
    end;

    // the video and the audio as they are, then the subtitles in the order of the list
    Args.AddStrings(['-map', '0:v?', '-map', '0:a?']);
    for i := 0 to FList.Count-1 do
      if FList[i]^.Checked then
      begin
        if FList[i]^.Source = etsVideo then
          Args.AddStrings(['-map', '0:' + IntToStr(FList[i]^.StreamId)])
        else
          Args.AddStrings(['-map', IntToStr(Inputs[i]) + ':0']);
      end;

    // the fonts and other attachments of a Matroska
    if IsMatroska then
      Args.AddStrings(['-map', '0:t?']);

    Args.AddStrings(['-map_metadata', '0', '-map_chapters', '0', '-c', 'copy']);

    n := 0;
    for i := 0 to FList.Count-1 do
      if FList[i]^.Checked then
      begin
        if SubtitleCodec(FList[i]) <> 'copy' then
          Args.AddStrings(['-c:s:' + IntToStr(n), SubtitleCodec(FList[i])]);

        Args.AddStrings(['-metadata:s:s:' + IntToStr(n), 'language=' + FList[i]^.Language]);
        if IsMatroska then
          Args.AddStrings(['-metadata:s:s:' + IntToStr(n), 'title=' + FList[i]^.Title])
        else if FList[i]^.Title <> '' then
          // the name of a track in MP4/MOV
          Args.AddStrings(['-metadata:s:s:' + IntToStr(n), 'handler_name=' + FList[i]^.Title]);

        disp := '';
        if FList[i]^.Default then disp := 'default';
        if FList[i]^.Forced then
        begin
          if disp <> '' then disp += '+';
          disp += 'forced';
        end;
        if disp = '' then disp := '0';
        Args.AddStrings(['-disposition:s:' + IntToStr(n), disp]);

        Inc(n);
      end;

    Args.AddStrings(['-y', AOutput]);
    Result := Args.ToStringArray;
  finally
    Args.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure EmbedProcessCB(Output: String; var ATerminate: Boolean);
var
  sl: TStringList;
  i, x: Integer;
  s: String;
begin
  ATerminate := CancelEmbed;
  if Output = '' then Exit;

  sl := TStringList.Create;
  try
    sl.Text := StringReplace(Output, #13, #10, [rfReplaceAll]);
    for i := 0 to sl.Count-1 do
    begin
      s := Trim(sl[i]);
      if s = '' then Continue;

      x := Pos('time=', s);
      if x > 0 then
      begin
        s := Trim(Copy(s, x+5, PosEx(' ', s + ' ', x)-x-5));
        if not s.StartsWith('-') and (s <> 'N/A') and Assigned(frmEmbedSubtitles) then
          frmEmbedSubtitles.prbProgress.Position := StringToTime(s);
      end
      else if Length(FFmpegErrors) < 2000 then
        FFmpegErrors += s + LineEnding;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.btnCreateClick(Sender: TObject);
var
  i: Integer;
  ext, fn: String;
  R: TUWThreadProcessResult;
begin
  if not FileExists(edtVideo.Text) then Exit;

  if not FileExists(Tools.FFmpeg) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  if not IsMatroska then
    for i := 0 to FList.Count-1 do
      if FList[i]^.Checked and FList[i]^.Image then
      begin
        ShowErrorMessageDialog(lngesImageNotInMP4);
        Exit;
      end;

  ext := OutputExtension;
  with TSaveDialog.Create(NIL) do
  try
    Title    := lngSaveFile;
    Filter   := Format('%s (*%s)|*%s', [cboFormat.Text, ext, ext]);
    Options  := [ofOverwritePrompt, ofEnableSizing];
    FileName := SaveDialogFileName(ChangeFileExt(ExtractFileName(edtVideo.Text), '') + '_subs' + ext, ext);
    InitialDir := ExtractFileDir(edtVideo.Text);

    if not Execute then Exit;

    fn := FileName;
    if LowerCase(ExtractFileExt(fn)) <> ext then
      fn := ChangeFileExt(fn, ext);
  finally
    Free;
  end;

  // FFmpeg can't write the file it reads
  if SameFileName(ExpandFileName(fn), ExpandFileName(edtVideo.Text)) then
  begin
    ShowErrorMessageDialog(lngesSameFile);
    Exit;
  end;

  FOutputFileName := fn;
  FRunning := True;
  CancelEmbed := False;
  FFmpegErrors := '';
  prbProgress.Position := 0;
  SetControlsEnabled(False);
  try
    if not PrepareTrackFiles then Exit;

    if FileExists(FOutputFileName) then
      DeleteFile(FOutputFileName);

    R := ExecuteThreadProcessEx(Tools.FFmpeg, BuildParams(FOutputFileName), NIL, @EmbedProcessCB);

    if R.Started and not R.Cancelled and (R.ExitCode = 0) and
      FileExists(FOutputFileName) and (FileSize(FOutputFileName) > 0) then
    begin
      prbProgress.Position := prbProgress.Max;
      FRunning := False;
      ShowMessageDialog(lngFileSavedSuccessfully, '', lngOpenContainingFolder, @OpenFolderClick);
    end
    else
    begin
      if FileExists(FOutputFileName) then
        DeleteFile(FOutputFileName);

      FRunning := False;
      if not R.Cancelled then
      begin
        if not R.Started then
          ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(Tools.FFmpeg)]))
        else
          ShowErrorMessageDialog(lngesFailed + LineEnding + LineEnding + Trim(FFmpegErrors), '', False, False);
      end;
    end;
  finally
    FRunning := False;
    DeleteTempFiles;
    SetControlsEnabled(True);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmEmbedSubtitles.DeleteTempFiles;
begin
  if DirectoryExists(FTempDir) then
    DeleteDirectory(FTempDir, False);
end;

// -----------------------------------------------------------------------------

end.
