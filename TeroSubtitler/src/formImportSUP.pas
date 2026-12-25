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

unit formImportSUP;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, LCLIntf,
  LCLType, laz.VirtualTrees, LCLTranslator, ExtCtrls, ComCtrls, procLocalize,
  BlurayPGSParser, BlurayPGSParser.Types, VobSubParser, BGRABitmap;

type

  { TfrmImportSUP }

  TfrmImportSUP = class(TForm)
    btnOCR: TButton;
    btnLanguage: TButton;
    btnImport: TButton;
    btnClose: TButton;
    cboLanguage: TComboBox;
    imgSUP: TImage;
    lblLanguage: TLabel;
    pnlSUP: TPanel;
    prbProgress: TProgressBar;
    VST: TLazVirtualStringTree;
    procedure btnCloseClick(Sender: TObject);
    procedure btnImportClick(Sender: TObject);
    procedure btnLanguageClick(Sender: TObject);
    procedure btnOCRClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure VSTAdvancedHeaderDraw(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
    procedure VSTDrawText(Sender: TBaseVirtualTree; TargetCanvas: TCanvas;
      Node: PVirtualNode; Column: TColumnIndex; const CellText: String;
      const CellRect: TRect; var DefaultDraw: Boolean);
    procedure VSTFocusChanged(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex);
    procedure VSTGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure VSTHeaderDrawQueryElements(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
    procedure VSTResize(Sender: TObject);
  private
    FList: TBlurayPGSParser;
    FVobSub: TVobSubParser;   // DVD subtitles (.idx + .sub)
    FSets: TDisplaySetList;   // the display sets of whichever one is open
    FPreview: TBGRABitmap;    // the image shown, imgSUP uses its memory on Windows
    FTempFile: String;        // a track extracted from a video, deleted on close
    function GetBitmap(const AIndex: Integer): TBGRABitmap;
    procedure OpenVobSub(const AFileName: String);
    procedure CheckButtons;
    procedure SetControlsEnabled(const AValue: Boolean);
  public
    CurrentJob: Integer;
  end;

var
  frmImportSUP: TfrmImportSUP;
  CancelProcess: Boolean;
  // set by ShowImportSUP: the file to open without asking (a track extracted
  // from a video), the OCR language (Tesseract name) and if it's temporary
  ImportSUPFileName: String = '';
  ImportSUPLanguage: String = '';
  ImportSUPDeleteOnClose: Boolean = False;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procVST, procColorTheme, FileUtil, procSubtitle,
  UWSubtitleAPI.Formats, UWSubtitles.Utils, BGRABitmapTypes, procTesseract,
  procConfig, procForms, UWSystem.Process, StrUtils, procDialogs, formCustomQuestionDlg,
  formCustomSelectDlg, formMain;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmImportSUP }

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.FormCreate(Sender: TObject);
var
  lng: String;
  i: Integer;
begin
  VSTAddColumn(VST, lngIndex, 50);
  VSTAddColumn(VST, lnghTimes, 90);
  VSTAddColumn(VST, lnghDuration, 70);
  VSTAddColumn(VST, lnghText, 100, taLeftJustify);

  VST.DefaultNodeHeight := VST.Canvas.Font.GetTextHeight('W')*3;
  VST.UpdateRanges;

  FList := TBlurayPGSParser.Create;
  FVobSub := NIL;
  FPreview := NIL;
  FSets := FList.DisplaySets;
  FillComboWithAvailableLanguages(TessDataFolder, cboLanguage);

  FTempFile := '';
  if ImportSUPFileName <> '' then
  begin
    // Stream extractor > Open in Tero: the .sup (or .sub + .idx) of the track
    if ImportSUPDeleteOnClose then FTempFile := ImportSUPFileName;
    if IsVobSubFile(ImportSUPFileName) then
      OpenVobSub(ImportSUPFileName)
    else
      FList.Parse(ImportSUPFileName);

    lng := CultureNameToDisplayName(ImportSUPLanguage);
    if lng <> '' then
    begin
      i := cboLanguage.Items.IndexOf(lng);
      if i >= 0 then cboLanguage.ItemIndex := i;
    end;

    ImportSUPFileName := '';
    ImportSUPLanguage := '';
    ImportSUPDeleteOnClose := False;
  end
  else
  with TOpenDialog.Create(Self) do
  try
    Title   := lngOpenFile;
    Filter  := lngAllSupportedFiles + ' (*.sup;*.idx;*.sub;*.ifo;*.vob)|*.sup;*.idx;*.sub;*.ifo;*.vob|' +
      'Blu-ray SUP (*.sup)|*.sup|' +
      'DVD VobSub (*.idx;*.sub)|*.idx;*.sub|' +
      'DVD (*.ifo;*.vob)|*.ifo;*.vob';
    Options := [ofPathMustExist, ofFileMustExist];

    if Execute then
    begin
      if IsVobSubFile(FileName) then
        OpenVobSub(FileName)
      else
        FList.Parse(FileName);
    end;
  finally
    Free;
  end;

  VST.RootNodeCount := FSets.Count;
  prbProgress.Max   := VST.RootNodeCount;

  CheckButtons;

  if btnImport.Enabled then
    VSTSelectNode(VST, 0, True, True);

  CancelProcess := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  FList.Free; // it closes the file
  if Assigned(FVobSub) then FVobSub.Free;
  if FTempFile <> '' then
  begin
    DeleteFile(FTempFile);
    if IsVobSubFile(FTempFile) then DeleteFile(ChangeFileExt(FTempFile, '.idx'));
  end;
  imgSUP.Picture.Clear;
  if Assigned(FPreview) then FPreview.Free;
  CloseAction := caFree;
  frmImportSUP := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

// two letter codes in the .idx to the tesseract language names
function IdxLanguageToTesseract(const ALang: String): String;
const
  Codes: array[0..33] of array[0..1] of String = (
    ('en', 'eng'), ('es', 'spa'), ('fr', 'fra'), ('de', 'deu'), ('it', 'ita'),
    ('pt', 'por'), ('nl', 'nld'), ('ja', 'jpn'), ('zh', 'chi_sim'), ('ko', 'kor'),
    ('ru', 'rus'), ('pl', 'pol'), ('sv', 'swe'), ('da', 'dan'), ('fi', 'fin'),
    ('no', 'nor'), ('cs', 'ces'), ('hu', 'hun'), ('el', 'ell'), ('tr', 'tur'),
    ('he', 'heb'), ('ar', 'ara'), ('ro', 'ron'), ('bg', 'bul'), ('hr', 'hrv'),
    ('sk', 'slk'), ('sl', 'slv'), ('sr', 'srp'), ('uk', 'ukr'), ('ca', 'cat'),
    ('th', 'tha'), ('hi', 'hin'), ('id', 'ind'), ('is', 'isl'));
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(Codes) do
    if SameText(Codes[i][0], ALang) then
      Exit(Codes[i][1]);
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.OpenVobSub(const AFileName: String);
var
  sl: TStringList;
  i, n, x: Integer;
  lang: String;
begin
  FVobSub := TVobSubParser.Create;
  if not FVobSub.Parse(AFileName) then
  begin
    if FVobSub.LastError <> '' then
      ShowErrorMessageDialog(FVobSub.LastError);
    Exit;
  end;

  // a .idx or a DVD can have several languages, each one is a track
  if FVobSub.TrackCount > 1 then
  begin
    sl := TStringList.Create;
    try
      for i := 0 to FVobSub.TrackCount-1 do
      begin
        FVobSub.SelectTrack(i);
        lang := FVobSub.Tracks[i].Language;
        if lang = '' then lang := '#' + IntToStr(FVobSub.Tracks[i].StreamID);
        if FVobSub.Tracks[i].Description <> '' then
          lang := lang + ' - ' + FVobSub.Tracks[i].Description;
        sl.Add(Format('%s (%d)', [lang, FVobSub.DisplaySets.Count]));
      end;
      x := formCustomSelectDlg.ExecuteDialog(lngMultipleTracksDetected, lngSelectTrackToUse, sl, FVobSub.DefaultTrack);
      if (x < 0) or (x >= FVobSub.TrackCount) then x := FVobSub.DefaultTrack;
    finally
      sl.Free;
    end;
    FVobSub.SelectTrack(x);
  end;

  FSets := FVobSub.DisplaySets;

  // the OCR language from the one of the track, when it's installed
  lang := CultureNameToDisplayName(IdxLanguageToTesseract(FVobSub.Tracks[FVobSub.SelectedTrack].Language));
  if lang <> '' then
  begin
    n := cboLanguage.Items.IndexOf(lang);
    if n >= 0 then cboLanguage.ItemIndex := n;
  end;
end;

// -----------------------------------------------------------------------------

function TfrmImportSUP.GetBitmap(const AIndex: Integer): TBGRABitmap;
begin
  if Assigned(FVobSub) then
    Result := FVobSub.GetBitmap(AIndex)
  else
    Result := FList.GetBitmap(AIndex, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.btnCloseClick(Sender: TObject);
begin
  if btnClose.Tag = 0 then
    Close
  else
    CancelProcess := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.btnImportClick(Sender: TObject);
var
  i: Integer;
begin
  if (VST.RootNodeCount > 0) then
  begin
    // with no subtitle open the work area (main list included) is disabled;
    // like the other importers (plain text, audio to text) it has to be
    // enabled, otherwise nothing in the main list can be clicked
    if not frmMain.VST.Enabled then EnableWorkArea;

    ClearSubtitles(False);
    for i := FSets.Count-1 downto 0 do
      InsertSubtitle(0, FSets[i]^.InCue, FSets[i]^.OutCue, FSets[i]^.Text, '', i = 0, i = 0);

    Close;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.btnLanguageClick(Sender: TObject);
begin
  ShowImportSUPLanguages;
  FillComboWithAvailableLanguages(TessDataFolder, cboLanguage);
  CheckButtons;
end;

// -----------------------------------------------------------------------------

var
  TessOutput: String;

procedure TessCB(Output: String; var Cancel: Boolean);
begin
  //writeln(Output);
  Cancel := CancelProcess;
  // stderr comes mixed with the text (poStderrToOutPut), it's checked at the end
  TessOutput := TessOutput + Output;
end;

// -----------------------------------------------------------------------------

function FirstLine(const AText: String): String;
var
  sl: TStringList;
  i: Integer;
begin
  Result := '';
  sl := TStringList.Create;
  try
    sl.Text := AText;
    for i := 0 to sl.Count-1 do
      if Trim(sl[i]) <> '' then
        Exit(Trim(sl[i]));
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function IsTesseractLangError(const AOutput: String): Boolean;
begin
  Result := (Pos('Could not initialize tesseract', AOutput) > 0) or
            (Pos('Failed loading language', AOutput) > 0) or
            (Pos('Error opening data file', AOutput) > 0);
end;

// -----------------------------------------------------------------------------

function IsTesseractRunError(const AOutput: String): Boolean;
begin
  // a binary built for a newer macOS or another CPU, or missing libraries:
  // the output is the loader's message and not the text of the image
  Result := (Pos('dyld', AOutput) > 0) or
            (Pos('Library not loaded', AOutput) > 0) or
            (Pos('Symbol not found', AOutput) > 0) or
            (Pos('Bad CPU type', AOutput) > 0) or
            (Pos('error while loading shared libraries', AOutput) > 0);
end;

// -----------------------------------------------------------------------------

function FixOCRText(const AText: String): String;
var
  sl: TStringList;
  i: Integer;
begin
  // tesseract often reads a lone capital I as "|", which never appears in subtitles
  sl := TStringList.Create;
  try
    sl.Text := AText;
    for i := 0 to sl.Count-1 do
    begin
      sl[i] := StringReplace(sl[i], ' | ', ' I ', [rfReplaceAll]);
      sl[i] := StringReplace(sl[i], ' |''', ' I''', [rfReplaceAll]);
      if sl[i].StartsWith('| ') or sl[i].StartsWith('|''') or (sl[i] = '|') then
        sl[i] := 'I' + Copy(sl[i], 2, MaxInt);
      if sl[i].EndsWith(' |') then
        sl[i] := Copy(sl[i], 1, Length(sl[i])-1) + 'I';
    end;
    Result := TrimRight(sl.Text);
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function SaveImageForOCR(const ASource: TBGRABitmap; const AFileName: String; out AItalic: Boolean): Boolean;
const
  PAD = 20; // tesseract misses text touching the border of the image
var
  dst: TBGRABitmap;
  ink: array of array of Boolean;
  x, y, n, opaque, lum, k: Integer;
  p: PBGRAPixel;
  lightText: Boolean;
  sc0, sc, best: Double;

  // sum of squares of the column projection after shearing the rows: vertical
  // strokes pile up in fewer columns, so italic text scores higher once it's
  // straightened (Tesseract 4/5 doesn't report italics)
  function ShearScore(const AShear: Double): Double;
  var
    cols: array of Integer;
    xx, yy, off, w: Integer;
  begin
    w := ASource.Width + Round(AShear * ASource.Height) + 1;
    SetLength(cols, w);
    for yy := 0 to ASource.Height-1 do
    begin
      off := Round(AShear * yy); // the top row moves the most to the left
      for xx := 0 to ASource.Width-1 do
        if ink[yy][xx] then
          Inc(cols[xx + off]);
    end;
    Result := 0;
    for xx := 0 to w-1 do
      Result := Result + Sqr(Double(cols[xx]));
  end;

begin
  Result := False;
  AItalic := False;
  if (ASource = NIL) or (ASource.Width = 0) or (ASource.Height = 0) then Exit;

  // subtitles are a light fill with a dark outline over a transparent
  // background; the fill is the text. If almost nothing is light, it's
  // dark text with a light outline instead
  SetLength(ink, ASource.Height, ASource.Width);
  for k := 0 to 1 do
  begin
    lightText := k = 0;
    n := 0;
    opaque := 0;
    for y := 0 to ASource.Height-1 do
    begin
      p := ASource.ScanLine[y];
      for x := 0 to ASource.Width-1 do
      begin
        lum := (p^.red * 299 + p^.green * 587 + p^.blue * 114) div 1000;
        ink[y][x] := (p^.alpha >= 128) and ((lum >= 110) = lightText);
        if p^.alpha >= 128 then Inc(opaque);
        if ink[y][x] then Inc(n);
        Inc(p);
      end;
    end;
    if (n * 100 >= opaque) then Break;
  end;
  if n = 0 then Exit;

  // black text on white, which is what tesseract reads best
  dst := TBGRABitmap.Create(ASource.Width + PAD*2, ASource.Height + PAD*2, BGRAWhite);
  try
    for y := 0 to ASource.Height-1 do
    begin
      p := dst.ScanLine[y + PAD];
      Inc(p, PAD);
      for x := 0 to ASource.Width-1 do
      begin
        if ink[y][x] then p^ := BGRABlack;
        Inc(p);
      end;
    end;
    dst.InvalidateBitmap;
    dst.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    dst.Free;
  end;

  // italic fonts lean about 10-15 degrees
  sc0 := ShearScore(0);
  best := 0;
  for k := 2 to 5 do
  begin
    sc := ShearScore(k * 0.05);
    if sc > best then best := sc;
  end;
  AItalic := (sc0 > 0) and (best / sc0 > 0.98);
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.btnOCRClick(Sender: TObject);
var
  i, c: Integer;
  params: TStringArray;
  s, lang: String;
  ok, italic: Boolean;
  bmp: TBGRABitmap;
begin
  CancelProcess := False;
  if not FileExists(Tools.Tesseract) then
  begin
    // our UW_Tesseract build, it works on old systems too; if the download
    // fails the download dialog already says why
    if (CustomQuestionDialog(lngAskDownloadTesseract, '', [dbYes, dbNo]) <> mrYes) or
      not DownloadTesseract then
      Exit;
    FillComboWithAvailableLanguages(TessDataFolder, cboLanguage);
    if cboLanguage.Items.Count = 0 then
    begin
      CheckButtons;
      Exit;
    end;
  end;

  if FSets.Count > 0 then
  begin
    SetControlsEnabled(False);
    try
      lang := DisplayNameToCultureName(cboLanguage.Text);
      if lang.IsEmpty then lang := 'eng';

      // check once that tesseract runs here, instead of finding out entry
      // by entry in the middle of the process
      TessOutput := '';
      if not ExecuteAppEx(Tools.Tesseract, ['--version'], NIL, @TessCB) or
        IsTesseractRunError(TessOutput) or (Pos('tesseract', LowerCase(TessOutput)) = 0) then
      begin
        if FirstLine(TessOutput) <> '' then
          ShowErrorMessageDialog(Format(lngTesseractRunError, [FirstLine(TessOutput)]))
        else
          ShowErrorMessageDialog(Format(lngTesseractRunError, [Tools.Tesseract]));
        Exit;
      end;

      for c := 0 to FSets.Count-1 do
      begin
        CurrentJob := c;

        prbProgress.Position := c;
        if CancelProcess then Exit;

        if FSets[c]^.Text <> '' then Continue;

        Application.ProcessMessages;

        s := ChangeFileExt(GetTempFileName, '.png');
        bmp := GetBitmap(c);
        try
          if not SaveImageForOCR(bmp, s, italic) then
            Continue;
        finally
          bmp.Free;
        end;

        params := Tesseract_Params.Split(' ');
        for i := 0 to High(params) do
          params[i] := StringsReplace(params[i], ['%input', '%lang'], [s, lang], []);

        // without it tesseract looks in the folder it was built with
        // (/usr/local/share/tessdata, /opt/homebrew/share/tessdata...) and
        // doesn't see the languages downloaded by Tero
        // --psm 6: a single block of text. With the automatic page layout
        // short entries ("OK.", "Go!") often came back empty
        SetLength(params, Length(params)+4);
        params[High(params)-3] := '--tessdata-dir';
        params[High(params)-2] := TessDataFolder;
        params[High(params)-1] := '--psm';
        params[High(params)]   := '6';

        TessOutput := '';
        ok := ExecuteAppEx(Tools.Tesseract, params, NIL, @TessCB);

        if FileExists(s) then
          DeleteFile(s);

        if not ok then
        begin
          ShowErrorMessageDialog(Format(lngTesseractRunError, [Tools.Tesseract]));
          Exit;
        end
        else if IsTesseractRunError(TessOutput) then
        begin
          ShowErrorMessageDialog(Format(lngTesseractRunError, [FirstLine(TessOutput)]));
          Exit;
        end
        else if IsTesseractLangError(TessOutput) then
        begin
          ShowErrorMessageDialog(Format(lngTesseractLangError, [cboLanguage.Text]));
          Exit;
        end;

        if CancelProcess then Exit;

        s := FixOCRText(Trim(TessOutput));
        if italic and (s <> '') then
          s := '{\i1}' + s + '{\i0}';
        FSets[c]^.Text := s;
        VSTSelectNode(VST, c, True);
      end;
    finally
      SetControlsEnabled(True);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.VSTAdvancedHeaderDraw(Sender: TVTHeader;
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

procedure TfrmImportSUP.VSTHeaderDrawQueryElements(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
begin
  if ColorThemeInstance.GetRealColorMode = cmDark then
    Elements := [hpeBackground];
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.VSTDrawText(Sender: TBaseVirtualTree;
  TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  const CellText: String; const CellRect: TRect; var DefaultDraw: Boolean);
var
  TS : TTextStyle;
  it, ft: Integer;
begin
  DefaultDraw := False;
  TargetCanvas.Brush.Style := bsClear;

  if vsSelected in Node^.States then
    TargetCanvas.Font.Color := ColorThemeInstance.Colors.HighlightText
  else
    TargetCanvas.Font.Color := ColorThemeInstance.Colors.Text;

  FillByte(TS, SizeOf(TTextStyle), 0);
  TS.EndEllipsis := True;
  TS.RightToLeft := Application.IsRightToLeft or Subtitles.IsRightToLeft; // is correct?
  TS.Layout := tlTop;

  if FSets.Count > 0 then
  begin
    case Column of
      0: begin
           TS.Alignment := taCenter;
           TargetCanvas.TextRect(CellRect, CellRect.Left, CellRect.Top, '#' + (Node^.Index+1).ToString, TS);
         end;
      1: begin
           TS.Alignment := taCenter;
           TargetCanvas.TextRect(CellRect, CellRect.Left, CellRect.Top, GetTimeStr(FSets[Node^.Index]^.InCue) + sLineBreak + GetTimeStr(FSets[Node^.Index]^.OutCue), TS);
         end;
      2: begin
           TS.Alignment := taCenter;
           RoundFramesValue(FSets[Node^.Index]^.InCue, FSets[Node^.Index]^.OutCue, Workspace.FPS.OutputFPS.FPS, it, ft);
           TargetCanvas.TextRect(CellRect, CellRect.Left, CellRect.Top, GetTimeStr(ft-it, True), TS);
         end;
      3: begin
           TS.Alignment := taLeftJustify;
           TargetCanvas.TextRect(CellRect, CellRect.Left, CellRect.Top, FSets[Node^.Index]^.Text, TS);
         end;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.VSTFocusChanged(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex);
var
  bmp: TBGRABitmap;
begin
  if VST.FocusedNode = NIL then Exit;

  bmp := GetBitmap(VSTFocusedNode(VST));
  if bmp = NIL then
    Exit;

  //Label2.Caption := inttostr(bmp.Width) + 'x' + inttostr(bmp.Height);
  imgSUP.Picture.Assign(bmp.Bitmap);
  // on Windows the picture shares the DIB section of the TBGRABitmap, it
  // has to live while it's shown (freed right away the image is black)
  if Assigned(FPreview) then FPreview.Free;
  FPreview := bmp;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.VSTGetText(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType;
  var CellText: String);
begin
  CellText := ' ';
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.VSTResize(Sender: TObject);
var
  i, NewWidth: Integer;
begin
  if VST.Header.Columns.Count > 0 then
  begin
    NewWidth := 0;
    for i := 0 to 2 do
      NewWidth := NewWidth + VST.Header.Columns[i].Width;

    NewWidth := (VST.Width-NewWidth) - (GetSystemMetrics(SM_CXVSCROLL)+5);
    VST.Header.Columns[3].Width := NewWidth;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.CheckButtons;
begin
  btnImport.Enabled := VST.RootNodeCount > 0;
  // enabled without Tesseract too, so clicking it explains what's missing
  btnOCR.Enabled := (VST.RootNodeCount > 0) and (cboLanguage.Items.Count > 0);
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.SetControlsEnabled(const AValue: Boolean);
begin
  prbProgress.Position := 0;

  // the list isn't disabled during OCR anymore: on older macOS versions it
  // didn't respond to clicks again after VST.Enabled := True (Mac Pro). OCR
  // works by index, so clicking an entry meanwhile only shows its image
  btnOCR.Enabled      := False;
  btnImport.Enabled   := False;
  cboLanguage.Enabled := AValue;
  btnLanguage.Enabled := AValue;
  prbProgress.Visible := not AValue;

  if AValue then
  begin
    btnClose.Caption := lngbtnClose;
    btnClose.Tag := 0;
    CheckButtons;
    if VST.CanFocus then VST.SetFocus;
  end
  else
  begin
    btnClose.Caption := lngbtnCancel;
    btnClose.Tag := 1;
  end;
end;

// -----------------------------------------------------------------------------

end.

