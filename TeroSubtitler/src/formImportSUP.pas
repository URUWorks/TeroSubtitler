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
  BlurayPGSParser, BlurayPGSParser.Types, VobSubParser, BGRABitmap,
  procVideoOCR;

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
    FVideoItems: TVideoOCRItems;    // subtitles burned into the video (Media > Hardcoded subtitles)
    FVideoGeometry: TVideoOCRGeometry;
    FVideoSets: TDisplaySetList;    // their times and places, owned here
    procedure OpenVideoItems;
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
  // set by ShowImportSUPFromVideo: the subtitles found in the video, to read
  ImportSUPVideoItems: TVideoOCRItems = NIL;
  ImportSUPVideoGeometry: TVideoOCRGeometry;

// the image of a subtitle found in the video: the text white with a black
// outline over transparent, like the ones of a Blu-ray
function VideoOCRItemBitmap(const AItem: TVideoOCRItem; const AGeometry: TVideoOCRGeometry): TBGRABitmap;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procVST, procColorTheme, FileUtil, procSubtitle,
  UWSubtitleAPI, UWSubtitleAPI.Formats, UWSubtitles.Utils, BGRABitmapTypes, procTesseract,
  procConfig, procForms, UWSystem.Process, StrUtils, procDialogs, formCustomQuestionDlg, Math, Types,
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
  FVideoSets := NIL;
  FVideoItems := NIL;
  FillComboWithAvailableLanguages(TessDataFolder, cboLanguage);

  FTempFile := '';
  if Length(ImportSUPVideoItems) > 0 then
  begin
    // Media > Hardcoded subtitles (OCR)
    FVideoItems := ImportSUPVideoItems;
    FVideoGeometry := ImportSUPVideoGeometry;
    ImportSUPVideoItems := NIL;
    OpenVideoItems;
    Caption := lngVideoOCRTitle;
  end
  else if ImportSUPFileName <> '' then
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
var
  i: Integer;
begin
  FList.Free; // it closes the file
  if Assigned(FVobSub) then FVobSub.Free;
  if Assigned(FVideoSets) then
  begin
    for i := 0 to FVideoSets.Count-1 do
      Dispose(FVideoSets[i]);
    FVideoSets.Free;
  end;
  FVideoItems := NIL;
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

function VideoOCRItemBitmap(const AItem: TVideoOCRItem; const AGeometry: TVideoOCRGeometry): TBGRABitmap;
const
  OUTLINE = 2;
var
  scale, w, h, x, y, dx, dy, sx, sy: Integer;
  p: PBGRAPixel;
  text: array of Boolean;
begin
  // small text (an SD video) is read better twice as big
  if AGeometry.Width < 960 then scale := 2 else scale := 1;
  w := AItem.Width * scale + OUTLINE * 2;
  h := AItem.Height * scale + OUTLINE * 2;
  Result := TBGRABitmap.Create(w, h, BGRAPixelTransparent);

  SetLength(text, w * h);
  for y := 0 to h-1 do
    for x := 0 to w-1 do
    begin
      sx := (x - OUTLINE);
      sy := (y - OUTLINE);
      text[y * w + x] := (sx >= 0) and (sy >= 0) and (sx < AItem.Width * scale) and
        (sy < AItem.Height * scale) and VideoOCRItemPixel(AItem, sx div scale, sy div scale);
    end;

  for y := 0 to h-1 do
  begin
    p := Result.ScanLine[y];
    for x := 0 to w-1 do
    begin
      if text[y * w + x] then
        p^ := BGRAWhite
      else
        // the outline: a pixel of the text near
        for dy := -OUTLINE to OUTLINE do
        begin
          for dx := -OUTLINE to OUTLINE do
            if (x + dx >= 0) and (x + dx < w) and (y + dy >= 0) and (y + dy < h) and
              text[(y + dy) * w + x + dx] then
            begin
              p^ := BGRABlack;
              Break;
            end;
          if p^.alpha <> 0 then Break;
        end;
      Inc(p);
    end;
  end;
  Result.InvalidateBitmap;
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.OpenVideoItems;
var
  i: Integer;
  ds: PDisplaySet;
begin
  FVideoSets := TDisplaySetList.Create;
  for i := 0 to High(FVideoItems) do
  begin
    New(ds);
    FillChar(ds^, SizeOf(ds^), 0);
    // the times of the entries are video times + the offset of the video
    ds^.InCue  := FVideoItems[i].InCue + Workspace.VideoOffset;
    ds^.OutCue := FVideoItems[i].OutCue + Workspace.VideoOffset;
    // in the scaled frame, to know if it's at the top (see btnImportClick)
    ds^.X := FVideoItems[i].Left;
    ds^.Y := FVideoGeometry.Top + FVideoItems[i].Top;
    ds^.Width  := FVideoItems[i].Width;
    ds^.Height := FVideoItems[i].Height;
    ds^.ScreenHeight := FVideoGeometry.FrameHeight;
    ds^.Completed := True;
    ds^.Text := '';
    FVideoSets.Add(ds);
  end;
  FSets := FVideoSets;
end;

// -----------------------------------------------------------------------------

function TfrmImportSUP.GetBitmap(const AIndex: Integer): TBGRABitmap;
begin
  if Assigned(FVideoSets) then
    Result := VideoOCRItemBitmap(FVideoItems[AIndex], FVideoGeometry)
  else if Assigned(FVobSub) then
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
  Item: TUWSubtitleItem;

  // shown in the top half of the screen (signs, a speaker at the bottom...)
  function IsOnTop(const AIndex: Integer): Boolean;
  var
    bmp: TBGRABitmap;
  begin
    with FSets[AIndex]^ do
    begin
      // the size of a Blu-ray set is known once its image is composed
      if (Height = 0) and (ScreenHeight > 0) then
      begin
        bmp := GetBitmap(AIndex);
        bmp.Free;
      end;
      Result := (ScreenHeight > 0) and (Height > 0) and (Y + Height div 2 < ScreenHeight div 2);
    end;
  end;

begin
  if (VST.RootNodeCount > 0) then
  begin
    // with no subtitle open the work area (main list included) is disabled;
    // like the other importers (plain text, audio to text) it has to be
    // enabled, otherwise nothing in the main list can be clicked
    if not frmMain.VST.Enabled then EnableWorkArea;

    ClearSubtitles(False);
    for i := FSets.Count-1 downto 0 do
    begin
      ClearSubtitleItem(Item);
      Item.InitialTime := FSets[i]^.InCue;
      Item.FinalTime   := FSets[i]^.OutCue;
      Item.Text        := FSets[i]^.Text;
      Item.Forced      := FSets[i]^.IsForced;
      if IsOnTop(i) then Item.VAlign := svaTop;
      InsertSubtitle(0, Item, i = 0, i = 0);
    end;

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

{ OCR of the subtitle images }

// -----------------------------------------------------------------------------

type

  // the text of the image (fill), what tesseract reads and the italic and ♪
  // checks are done on, in the coordinates of the image
  TInkMask = array of array of Boolean;

  TOCRWord = record
    Line   : Integer; // index of the line it's in
    Left,
    Top,
    Width,
    Height : Integer; // in TInkMask coordinates
    Text   : String;
    Italic : Integer; // 1 italic, 0 not, -1 not sure (decided by its neighbours)
  end;

  TOCRWords = array of TOCRWord;

const
  OCR_PAD = 20; // tesseract misses text touching the border of the image
  OCR_SPACES_SCALE = 1.75; // the second reading, for the spaces (FixOCRSpaces)
  MUSIC_NOTE = #$E2#$99#$AA; // ♪

// -----------------------------------------------------------------------------

function MakeOCRInk(const ASource: TBGRABitmap; out AInk: TInkMask): Boolean;
var
  x, y, n, opaque, lum, k: Integer;
  p: PBGRAPixel;
  lightText: Boolean;
begin
  Result := False;
  AInk := NIL;
  if (ASource = NIL) or (ASource.Width = 0) or (ASource.Height = 0) then Exit;

  // subtitles are a light fill with a dark outline over a transparent
  // background; the fill is the text. If almost nothing is light, it's
  // dark text with a light outline instead
  SetLength(AInk, ASource.Height, ASource.Width);
  n := 0;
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
        AInk[y][x] := (p^.alpha >= 128) and ((lum >= 110) = lightText);
        if p^.alpha >= 128 then Inc(opaque);
        if AInk[y][x] then Inc(n);
        Inc(p);
      end;
    end;
    if (n * 100 >= opaque) then Break;
  end;
  Result := n > 0;
end;

// -----------------------------------------------------------------------------

function SaveInkForOCR(const AInk: TInkMask; const AFileName: String): Boolean;
var
  dst: TBGRABitmap;
  x, y, w, h: Integer;
  p: PBGRAPixel;
begin
  Result := False;
  h := Length(AInk);
  if h = 0 then Exit;
  w := Length(AInk[0]);

  // black text on white, which is what tesseract reads best
  dst := TBGRABitmap.Create(w + OCR_PAD*2, h + OCR_PAD*2, BGRAWhite);
  try
    for y := 0 to h-1 do
    begin
      p := dst.ScanLine[y + OCR_PAD];
      Inc(p, OCR_PAD);
      for x := 0 to w-1 do
      begin
        if AInk[y][x] then p^ := BGRABlack;
        Inc(p);
      end;
    end;
    dst.InvalidateBitmap;
    dst.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    dst.Free;
  end;
end;

// -----------------------------------------------------------------------------

// The same, larger (bilinear, then black or white): see FixOCRSpaces
function SaveInkForOCRScaled(const AInk: TInkMask; const AScale: Double; const AFileName: String): Boolean;
var
  dst: TBGRABitmap;
  x, y, w, h, dw, dh, x0, y0: Integer;
  fx, fy, ax, ay, v: Double;
  p: PBGRAPixel;

  function Px(const AX, AY: Integer): Double; inline;
  begin
    if (AY >= 0) and (AY < h) and (AX >= 0) and (AX < w) and AInk[AY][AX] then
      Result := 1
    else
      Result := 0;
  end;

begin
  Result := False;
  h := Length(AInk);
  if h = 0 then Exit;
  w := Length(AInk[0]);
  dw := Round((w + OCR_PAD*2) * AScale);
  dh := Round((h + OCR_PAD*2) * AScale);

  dst := TBGRABitmap.Create(dw, dh, BGRAWhite);
  try
    for y := 0 to dh-1 do
    begin
      p := dst.ScanLine[y];
      fy := (y + 0.5) / AScale - 0.5 - OCR_PAD;
      y0 := Floor(fy);
      ay := fy - y0;
      for x := 0 to dw-1 do
      begin
        fx := (x + 0.5) / AScale - 0.5 - OCR_PAD;
        x0 := Floor(fx);
        ax := fx - x0;
        v := (Px(x0, y0) * (1-ax) + Px(x0+1, y0) * ax) * (1-ay) +
             (Px(x0, y0+1) * (1-ax) + Px(x0+1, y0+1) * ax) * ay;
        if v >= 0.5 then p^ := BGRABlack;
        Inc(p);
      end;
    end;
    dst.InvalidateBitmap;
    dst.SaveToFile(AFileName);
    Result := FileExists(AFileName);
  finally
    dst.Free;
  end;
end;

// -----------------------------------------------------------------------------

// Tesseract 4/5 doesn't report italics. The strokes are straightened shearing
// the rows: the sum of squares of the column projection grows when vertical
// strokes pile up in fewer columns. Italic text gets better leaning it one
// way, upright text is best as it is (letters like A, V or W are symmetric),
// so the result is the best of one side over the best of the other side and
// no shear at all: > 1 is italic. Without the "no shear" upright text with
// N, U, J or F gave up to 1.11 and was taken as italic
function ItalicScore(const AInk: TInkMask; const ALeft, ATop, AWidth, AHeight: Integer): Double;
var
  x1, y1, x2, y2, k: Integer;
  pos, neg: Double;

  function ShearScore(const AShear: Double): Double;
  var
    cols: array of Integer;
    xx, yy, off, base, w: Integer;
  begin
    base := 0;
    if AShear < 0 then base := Round(-AShear * (y2 - y1 + 1));
    w := (x2 - x1 + 1) + Round(Abs(AShear) * (y2 - y1 + 1)) + 2;
    cols := NIL;
    SetLength(cols, w);
    for yy := y1 to y2 do
    begin
      off := Round(AShear * (yy - y1)) + base; // the top row moves the most to the left
      for xx := x1 to x2 do
        if AInk[yy][xx] then
          Inc(cols[xx - x1 + off]);
    end;
    Result := 0;
    for xx := 0 to w-1 do
      Result := Result + Sqr(Double(cols[xx]));
  end;

begin
  Result := 1;
  if Length(AInk) = 0 then Exit;
  x1 := Max(0, ALeft);
  y1 := Max(0, ATop);
  x2 := Min(Length(AInk[0])-1, ALeft + AWidth - 1);
  y2 := Min(Length(AInk)-1, ATop + AHeight - 1);
  if (x2 < x1) or (y2 < y1) then Exit;

  // italic fonts lean about 10-15 degrees
  pos := 0;
  neg := ShearScore(0);
  for k := 1 to 5 do
  begin
    pos := Max(pos, ShearScore(k * 0.05));
    neg := Max(neg, ShearScore(-k * 0.05));
  end;
  if neg > 0 then Result := pos / neg;
end;

// -----------------------------------------------------------------------------

// The words of the "tsv" output of tesseract (-c tessedit_create_tsv=1):
// level page block par line word left top width height conf text
function ParseTesseractTSV(const AOutput: String; out AWords: TOCRWords; const AScale: Double = 1): Boolean;
var
  sl: TStringList;
  f: TStringArray;
  i, n, key, lastKey, line: Integer;
begin
  Result := False;
  AWords := NIL;
  sl := TStringList.Create;
  try
    sl.Text := AOutput;
    // stderr comes mixed (poStderrToOutPut): only the lines of the table count
    line := -1;
    lastKey := -1;
    for i := 0 to sl.Count-1 do
    begin
      if sl[i].StartsWith('level'#9) then
      begin
        Result := True;
        Continue;
      end;
      f := sl[i].Split([#9]);
      if (Length(f) < 12) or (f[0] <> '5') or (Trim(f[11]) = '') then Continue;
      key := StrToIntDef(f[2], 0) * 1000000 + StrToIntDef(f[3], 0) * 1000 + StrToIntDef(f[4], 0);
      if key <> lastKey then
      begin
        Inc(line);
        lastKey := key;
      end;
      n := Length(AWords);
      SetLength(AWords, n+1);
      AWords[n].Line   := line;
      // the boxes of a larger image (SaveInkForOCRScaled) back to AInk
      AWords[n].Left   := Round(StrToIntDef(f[6], 0) / AScale) - OCR_PAD;
      AWords[n].Top    := Round(StrToIntDef(f[7], 0) / AScale) - OCR_PAD;
      AWords[n].Width  := Round(StrToIntDef(f[8], 0) / AScale);
      AWords[n].Height := Round(StrToIntDef(f[9], 0) / AScale);
      AWords[n].Text   := Trim(f[11]);
      AWords[n].Italic := -1;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

// Tesseract doesn't know ♪, it reads 7, I, J, T, f or joins it to the next
// letter. It's found by its shape at the start of each line (or after "("):
// a filled head at the bottom left, a thin stem on its right and a flag at
// the top that goes further right. The notes found are erased from AInk, so
// tesseract can read the rest of the line again; ANoteLines says which lines
// had one, ANoteEnds which ones had one at the end too ("♪ text ♪", or
// before a ")")
function FindMusicNotes(var AInk: TInkMask; const AWords: TOCRWords; out ANoteLines, ANoteEnds: TBooleanDynArray): Boolean;
var
  lab: array of array of Integer;
  w, h, i, j, k, x, y, ex, ey, line, first, comp, lineH: Integer;
  heights: array of Integer;
  stack: array of TPoint;
  cx1, cy1, cx2, cy2, cnt: Integer;

  // labels the component of (AX, AY), its bounds in cx1..cy2
  procedure Fill(const AX, AY, ALabel: Integer);
  var
    sp, x, y, dx, dy: Integer;
  begin
    SetLength(stack, 64);
    sp := 0;
    stack[0] := Point(AX, AY);
    lab[AY][AX] := ALabel;
    cx1 := AX; cx2 := AX; cy1 := AY; cy2 := AY; cnt := 0;
    while sp >= 0 do
    begin
      x := stack[sp].X;
      y := stack[sp].Y;
      Dec(sp);
      Inc(cnt);
      if x < cx1 then cx1 := x;
      if x > cx2 then cx2 := x;
      if y < cy1 then cy1 := y;
      if y > cy2 then cy2 := y;
      for dy := -1 to 1 do
        for dx := -1 to 1 do
          if InRange(y+dy, 0, h-1) and InRange(x+dx, 0, w-1) and
            AInk[y+dy][x+dx] and (lab[y+dy][x+dx] = 0) then
          begin
            lab[y+dy][x+dx] := ALabel;
            Inc(sp);
            if sp > High(stack) then SetLength(stack, Length(stack) * 2);
            stack[sp] := Point(x+dx, y+dy);
          end;
    end;
  end;

  // the runs of ink of the component in a row: count, start and length of the longest
  procedure Runs(const AY, ALabel: Integer; out ACount, AStart, ALength: Integer);
  var
    x, s: Integer;
  begin
    ACount := 0; AStart := -1; ALength := 0;
    x := cx1;
    while x <= cx2 do
      if lab[AY][x] = ALabel then
      begin
        s := x;
        // a gap of one pixel is the same run: where the stem meets the head
        // the antialiasing can leave one (a J or a U have a wider one)
        while (x <= cx2) and ((lab[AY][x] = ALabel) or
          ((x < cx2) and (lab[AY][x+1] = ALabel))) do Inc(x);
        Inc(ACount);
        if x - s > ALength then
        begin
          ALength := x - s;
          AStart := s;
        end;
      end
      else
        Inc(x);
  end;

  function IsNote(const ALabel, ALineH: Integer): Boolean;
  var
    cw, ch, y, n, s, l, head, headLeft, stem, stemX, topRight, x: Integer;
    stems, starts: array of Integer;
  begin
    Result := False;
    cw := cx2 - cx1 + 1;
    ch := cy2 - cy1 + 1;
    if (ch < 0.7 * ALineH) or (ch > 1.4 * ALineH) or (cw < 0.3 * ch) or (cw > ch) then Exit;

    // the head: the bottom rows, one run each (a J or a U have a gap)
    head := 0;
    headLeft := cx2;
    for y := cy1 + Trunc(ch * 0.68) to cy2 do
    begin
      Runs(y, ALabel, n, s, l);
      if n = 0 then Continue;
      if n <> 1 then Exit;
      if l > head then head := l;
      if s < headLeft then headLeft := s;
    end;
    // (a small head with a long flag, as in DejaVu Sans, is about 0.4)
    if head < 0.35 * cw then Exit;

    // the stem: thin, one run in each middle row
    stems := NIL;
    starts := NIL;
    for y := cy1 + Trunc(ch * 0.42) to cy1 + Trunc(ch * 0.66) - 1 do
    begin
      Runs(y, ALabel, n, s, l);
      if n <> 1 then Exit;
      SetLength(stems, Length(stems)+1);
      SetLength(starts, Length(starts)+1);
      stems[High(stems)] := l;
      starts[High(starts)] := s;
    end;
    if Length(stems) = 0 then Exit;
    // the medians
    for y := 0 to High(stems)-1 do
      for x := y+1 to High(stems) do
      begin
        if stems[x] < stems[y] then begin n := stems[x]; stems[x] := stems[y]; stems[y] := n; end;
        if starts[x] < starts[y] then begin n := starts[x]; starts[x] := starts[y]; starts[y] := n; end;
      end;
    stem := stems[Length(stems) div 2];
    stemX := starts[Length(starts) div 2];
    if stem > 0.3 * head then Exit;
    // the head is on the left of the stem, most of it: a "t" has its foot
    // at the bottom too, but it goes right from the stem
    if headLeft + head div 2 > stemX then Exit;

    // the flag: at the top, further right than the stem
    topRight := -1;
    for y := cy1 to cy1 + Max(0, Trunc(ch * 0.3) - 1) do
      for x := cx1 to cx2 do
        if (lab[y][x] = ALabel) and (x > topRight) then topRight := x;
    Result := topRight >= stemX + stem + 0.2 * cw;
  end;

begin
  Result := False;
  ANoteLines := NIL;
  ANoteEnds := NIL;
  h := Length(AInk);
  if (h = 0) or (Length(AWords) = 0) then Exit;
  w := Length(AInk[0]);
  SetLength(ANoteLines, AWords[High(AWords)].Line + 1);
  SetLength(ANoteEnds, Length(ANoteLines));
  SetLength(lab, h, w);
  comp := 0;

  i := 0;
  while i <= High(AWords) do
  begin
    line := AWords[i].Line;
    first := i;
    // the height of the words of the line, the median
    heights := NIL;
    while (i <= High(AWords)) and (AWords[i].Line = line) do
    begin
      SetLength(heights, Length(heights)+1);
      heights[High(heights)] := AWords[i].Height;
      Inc(i);
    end;
    for j := 0 to High(heights)-1 do
      for k := j+1 to High(heights) do
        if heights[k] < heights[j] then
        begin
          lineH := heights[k]; heights[k] := heights[j]; heights[j] := lineH;
        end;
    lineH := heights[Length(heights) div 2];

    // the first glyphs of the first word, from the left (two after a "(")
    with AWords[first] do
    begin
      k := 0;
      x := Max(0, Left - 1);
      while (x <= Min(w-1, Left + Width - 1)) and (k < 2) do
      begin
        for y := Max(0, Top) to Min(h-1, Top + Height - 1) do
          if AInk[y][x] and (lab[y][x] = 0) then
          begin
            Inc(comp);
            Fill(x, y, comp);
            if cnt <= 3 then Continue; // a speck
            Inc(k);
            if IsNote(comp, lineH) then
            begin
              // erased, tesseract reads the rest without it
              for ey := cy1 to cy2 do
                for ex := cx1 to cx2 do
                  if lab[ey][ex] = comp then AInk[ey][ex] := False;
              ANoteLines[Line] := True;
              Result := True;
              k := 2;
            end
            else if not Text.StartsWith('(') then
              k := 2; // only the first glyph
            Break;
          end;
        Inc(x);
      end;
    end;

    // and the last glyphs of the last word, from the right (two before a ")")
    with AWords[i-1] do
    begin
      k := 0;
      x := Min(w-1, Left + Width);
      while (x >= Max(0, Left)) and (k < 2) do
      begin
        for y := Max(0, Top) to Min(h-1, Top + Height - 1) do
          if AInk[y][x] and (lab[y][x] = 0) then
          begin
            Inc(comp);
            Fill(x, y, comp);
            if cnt <= 3 then Continue; // a speck
            Inc(k);
            if IsNote(comp, lineH) then
            begin
              for ey := cy1 to cy2 do
                for ex := cx1 to cx2 do
                  if lab[ey][ex] = comp then AInk[ey][ex] := False;
              ANoteEnds[Line] := True;
              Result := True;
              k := 2;
            end
            else if not Text.EndsWith(')') then
              k := 2;
            Break;
          end;
        Dec(x);
      end;
    end;
  end;
end;

// -----------------------------------------------------------------------------

// the usual misreadings of tesseract in the words of a line
procedure FixOCRWords(var AWords: TStringArray);
const
  // "1" read for "I": only before these, so numbers stay as they are
  IWords: array[0..39] of String = ('am', 'got', 'will', 'know', 'think',
    'have', 'had', 'can', 'can''t', 'don''t', 'didn''t', 'was', 'just', 'mean',
    'want', 'need', 'said', 'did', 'never', 'love', 'saw', 'told', 'guess',
    'swear', 'promise', 'wish', 'hope', 'should', 'would', 'could', 'must',
    'feel', 'like', 'thought', 'see', 'do', 'wasn''t', 'won''t', 'hate', 'really');
var
  i, k: Integer;
  s, nxt: String;
begin
  for i := 0 to High(AWords) do
  begin
    s := AWords[i];
    // tesseract often reads a lone capital I as "|", which never appears in subtitles
    if (s = '|') or ((Length(s) = 2) and (s[1] = '|') and (s[2] in [',', '.', '!', '?', ';', ':'])) or
      s.StartsWith('|''') or s.StartsWith('|’') then
      s := 'I' + Copy(s, 2, MaxInt)
    // 1'm, 1'll... (1’m with the curly one, see FixOCRQuotes)
    else if ((Length(s) > 2) and (s[1] = '1') and (s[2] in ['''']) and (s[3] in ['a'..'z'])) or
      ((Length(s) > 4) and s.StartsWith('1’') and (s[5] in ['a'..'z'])) then
      s := 'I' + Copy(s, 2, MaxInt)
    // "couldn't 1?", "am 1."
    else if (Length(s) = 2) and (s[1] = '1') and (s[2] in ['?', '.', '!', ',']) and (i > 0) and
      (LowerCase(AWords[i-1]).EndsWith('n''t') or LowerCase(AWords[i-1]).EndsWith('n’t') or MatchStr(LowerCase(AWords[i-1]),
      ['am', 'was', 'can', 'could', 'should', 'would', 'will', 'did', 'do', 'have', 'shall', 'may'])) then
      s := 'I' + s[2]
    else if s = '1' then
    begin
      nxt := '';
      if i < High(AWords) then nxt := StringReplace(LowerCase(AWords[i+1].TrimRight(['.', ',', '!', '?', ';', ':'])), '’', '''', [rfReplaceAll]);
      for k := 0 to High(IWords) do
        if nxt = IWords[k] then
        begin
          s := 'I';
          Break;
        end;
    end;
    AWords[i] := s;
  end;

  // the dash of a dialogue line without its space: "-Who" -> "- Who"
  if (Length(AWords) > 0) and (Length(AWords[0]) > 1) and (AWords[0][1] = '-') and
    (AWords[0][2] in ['A'..'Z', 'a'..'z', '(', '"', '''', '[', #$C2, #$C3, #$E2]) then
    AWords[0] := '- ' + Copy(AWords[0], 2, MaxInt);
end;

// -----------------------------------------------------------------------------

function FixOCRText(const AText: String): String;
var
  sl: TStringList;
  i: Integer;
  w: TStringArray;
begin
  sl := TStringList.Create;
  try
    sl.Text := AText;
    for i := 0 to sl.Count-1 do
    begin
      w := sl[i].Split([' ']);
      FixOCRWords(w);
      sl[i] := String.Join(' ', w);
    end;
    Result := TrimRight(sl.Text);
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

// Tesseract reads the curly quotes (’ ‘ ” “) of most subtitle fonts as
// straight ones. They are told by their shape: the small marks at the top of
// the word, one for each ' and two for each ", taken from left to right. A
// straight one is a bar or a wedge (the middle of its rows doesn't move), a
// closing one is a "9" (the tail goes down to the left) and an opening one a
// "6" (it goes up to the right). If the marks found aren't as many as the
// quotes of the text, or one isn't clear, the text stays as it is
procedure FixOCRQuotes(var AWord: TOCRWord; const AInk: TInkMask);
type
  TQuoteComp = record
    X1, Y1, X2, Y2: Integer;
    Kind: Integer; // 0 straight, 1 closing, 2 opening, -1 not sure
  end;
var
  u, res: UnicodeString;
  i, k, need, x, y, bx1, by1, bx2, by2, bh, sp, dx, dy, px, py, cnt: Integer;
  seen: array of array of Boolean;
  stack, pts: array of TPoint;
  comps: array of TQuoteComp;
  c: TQuoteComp;

  function IsSingle(const C: WideChar): Boolean; inline;
  begin
    Result := (C = '''') or (C = #$2019) or (C = #$2018) or (C = '`') or (C = #$B4);
  end;

  function IsDouble(const C: WideChar): Boolean; inline;
  begin
    Result := (C = '"') or (C = #$201C) or (C = #$201D);
  end;

  function Classify: Integer;
  var
    rows, j, n, imx, imn: Integer;
    sums, cnts: array of Integer;
    cen: array of Double;
    mx, mn: Double;
    closing, opening: Boolean;
  begin
    rows := c.Y2 - c.Y1 + 1;
    sums := NIL;
    cnts := NIL;
    SetLength(sums, rows);
    SetLength(cnts, rows);
    for j := 0 to cnt-1 do
    begin
      Inc(sums[pts[j].Y - c.Y1], pts[j].X);
      Inc(cnts[pts[j].Y - c.Y1]);
    end;
    cen := NIL;
    SetLength(cen, rows);
    for j := 0 to rows-1 do
      if cnts[j] > 0 then
        cen[j] := sums[j] / cnts[j]
      else if j > 0 then
        cen[j] := cen[j-1]
      else
        cen[j] := (c.X1 + c.X2) / 2;
    mx := cen[0]; mn := cen[0]; imx := 0; imn := 0;
    for j := 1 to rows-1 do
    begin
      if cen[j] > mx then begin mx := cen[j]; imx := j; end;
      if cen[j] <= mn then begin mn := cen[j]; imn := j; end;
    end;
    n := rows - 1;
    if mx - mn <= 0.5 then
      Exit(0);
    // a "9": the bottom left of the widest part, which isn't the top row
    closing := (cen[n] <= mx - 1) and (imx > 0);
    // a "6": the top right of the narrowest part, which isn't the bottom row
    opening := (cen[0] >= mn + 1) and (imn < n);
    if closing and not opening then
      Result := 1
    else if opening and not closing then
      Result := 2
    else
      Result := -1;
  end;

begin
  if Length(AInk) = 0 then Exit;
  u := UTF8Decode(AWord.Text);
  need := 0;
  for i := 1 to Length(u) do
    if IsSingle(u[i]) then
      Inc(need)
    else if IsDouble(u[i]) then
      Inc(need, 2);
  if need = 0 then Exit;

  bx1 := Max(0, AWord.Left);
  by1 := Max(0, AWord.Top);
  bx2 := Min(Length(AInk[0])-1, AWord.Left + AWord.Width - 1);
  by2 := Min(Length(AInk)-1, AWord.Top + AWord.Height - 1);
  if (bx2 < bx1) or (by2 < by1) then Exit;
  bh := by2 - by1 + 1;

  seen := NIL;
  SetLength(seen, bh, bx2 - bx1 + 1);
  stack := NIL;
  pts := NIL;
  comps := NIL;
  // column by column: the marks come from left to right
  for x := bx1 to bx2 do
    for y := by1 to by2 do
      if AInk[y][x] and not seen[y-by1][x-bx1] then
      begin
        SetLength(stack, 64);
        sp := 0;
        stack[0] := Point(x, y);
        seen[y-by1][x-bx1] := True;
        cnt := 0;
        c.X1 := x; c.X2 := x; c.Y1 := y; c.Y2 := y;
        while sp >= 0 do
        begin
          px := stack[sp].X;
          py := stack[sp].Y;
          Dec(sp);
          if cnt >= Length(pts) then SetLength(pts, cnt * 2 + 64);
          pts[cnt] := Point(px, py);
          Inc(cnt);
          if px < c.X1 then c.X1 := px;
          if px > c.X2 then c.X2 := px;
          if py < c.Y1 then c.Y1 := py;
          if py > c.Y2 then c.Y2 := py;
          for dy := -1 to 1 do
            for dx := -1 to 1 do
              if InRange(py+dy, by1, by2) and InRange(px+dx, bx1, bx2) and
                AInk[py+dy][px+dx] and not seen[py+dy-by1][px+dx-bx1] then
              begin
                seen[py+dy-by1][px+dx-bx1] := True;
                Inc(sp);
                if sp > High(stack) then SetLength(stack, Length(stack) * 2);
                stack[sp] := Point(px+dx, py+dy);
              end;
        end;
        // small, taller than wide (not the dot of an i) and in the top half
        if (c.Y2 - c.Y1 + 1 >= 3) and (c.Y2 - c.Y1 + 1 >= 1.5 * (c.X2 - c.X1 + 1)) and
          (c.Y2 - c.Y1 + 1 <= 0.6 * bh) and (c.Y2 < by1 + 0.55 * bh) then
        begin
          c.Kind := Classify;
          SetLength(comps, Length(comps)+1);
          comps[High(comps)] := c;
        end;
      end;
  if Length(comps) <> need then Exit;

  res := '';
  k := 0;
  for i := 1 to Length(u) do
    if IsSingle(u[i]) then
    begin
      case comps[k].Kind of
        0: res := res + '''';
        1: res := res + #$2019;
        2: res := res + #$2018;
      else
        res := res + u[i];
      end;
      Inc(k);
    end
    else if IsDouble(u[i]) then
    begin
      if comps[k].Kind <> comps[k+1].Kind then
        res := res + u[i]
      else
        case comps[k].Kind of
          0: res := res + '"';
          1: res := res + #$201D;
          2: res := res + #$201C;
        else
          res := res + u[i];
        end;
      Inc(k, 2);
    end
    else
      res := res + u[i];
  AWord.Text := UTF8Encode(res);
end;

// -----------------------------------------------------------------------------

// Tesseract joins words when the space between them is almost as narrow as
// the one between letters ("SUSARTES", "YA SU", "LAACTRIZ" in condensed
// fonts). Read again larger, it sees them better, but it loses accents of
// capitals: the spaces of the larger reading are taken where its letters are
// the same (accents apart) and it only splits words, the text stays the one
// of the first reading
function SameOCRLetters(const A, B: UnicodeString): Boolean;

  function IsLetter(const C: WideChar): Boolean; inline;
  begin
    Result := ((C >= 'A') and (C <= 'Z')) or ((C >= 'a') and (C <= 'z')) or (C >= #$C0);
  end;

var
  i: Integer;
begin
  Result := Length(A) = Length(B);
  if not Result then Exit;
  for i := 1 to Length(A) do
    if (A[i] <> B[i]) and not (((A[i] >= #$C0) or (B[i] >= #$C0)) and IsLetter(A[i]) and IsLetter(B[i])) then
      Exit(False);
end;

procedure FixOCRSpaces(var AWords: TOCRWords; const AWords2: TOCRWords);
var
  res: TOCRWords;
  i, i2, j, first, last, f2, l2, line, p, n: Integer;
  a, b: UnicodeString;
  cuts: array of Boolean;
  ok: Boolean;
  w: TOCRWord;
begin
  if (Length(AWords) = 0) or (Length(AWords2) = 0) or
    (AWords2[High(AWords2)].Line <> AWords[High(AWords)].Line) then Exit;

  res := NIL;
  i := 0;
  i2 := 0;
  while i <= High(AWords) do
  begin
    first := i;
    line := AWords[i].Line;
    while (i <= High(AWords)) and (AWords[i].Line = line) do Inc(i);
    last := i - 1;
    while (i2 <= High(AWords2)) and (AWords2[i2].Line < line) do Inc(i2);
    f2 := i2;
    while (i2 <= High(AWords2)) and (AWords2[i2].Line = line) do Inc(i2);
    l2 := i2 - 1;

    ok := (l2 - f2) > (last - first);
    if ok then
    begin
      a := '';
      for j := first to last do a := a + UTF8Decode(AWords[j].Text);
      b := '';
      for j := f2 to l2 do b := b + UTF8Decode(AWords2[j].Text);
      ok := SameOCRLetters(a, b);
    end;
    if ok then
    begin
      // the ends of the words of the first reading are ends in the second one too
      cuts := NIL;
      SetLength(cuts, Length(a) + 1);
      p := 0;
      for j := f2 to l2 do
      begin
        Inc(p, Length(UTF8Decode(AWords2[j].Text)));
        cuts[p] := True;
      end;
      p := 0;
      for j := first to last do
      begin
        Inc(p, Length(UTF8Decode(AWords[j].Text)));
        if not cuts[p] then ok := False;
      end;
    end;

    if ok then
    begin
      p := 1;
      for j := f2 to l2 do
      begin
        n := Length(UTF8Decode(AWords2[j].Text));
        w := AWords2[j];
        w.Text := UTF8Encode(Copy(a, p, n));
        w.Italic := -1;
        Inc(p, n);
        SetLength(res, Length(res)+1);
        res[High(res)] := w;
      end;
    end
    else
      for j := first to last do
      begin
        SetLength(res, Length(res)+1);
        res[High(res)] := AWords[j];
      end;
  end;
  AWords := res;
end;

// -----------------------------------------------------------------------------

// The text of the words, with italics where they are: a word is italic or not
// by its own score when it's clear, otherwise like the words next to it in
// its line. A line almost all italic is italic, and the whole entry too
function BuildOCRText(var AWords: TOCRWords; const AInk: TInkMask; const ANoteLines, ANoteEnds: TBooleanDynArray): String;
var
  i, j, k, a, b, first, last, line, letters, n, it: Integer;
  sc: Double;
  ws: TStringArray;
  italic: array of Integer;
  cur, all: Boolean;
  s, lineText: String;
begin
  Result := '';
  if Length(AWords) = 0 then Exit;

  for i := 0 to High(AWords) do
    FixOCRQuotes(AWords[i], AInk);

  for i := 0 to High(AWords) do
    with AWords[i] do
    begin
      sc := ItalicScore(AInk, Left, Top, Width, Height);
      letters := 0;
      for j := 1 to Length(Text) do
        if Text[j] in ['A'..'Z', 'a'..'z', '0'..'9'] then Inc(letters);
      // short words ("of", "-") have too few strokes to be sure, and a single
      // letter ("y", "a", "I") or none ("-", "|") is decided by its neighbours
      // (an upright "y" gave 1.22)
      if letters <= 1 then
        Italic := -1
      else if letters = 2 then
      begin
        if sc >= 1.20 then Italic := 1 else if sc <= 0.95 then Italic := 0 else Italic := -1;
      end
      else
      begin
        // upright text is up to 1.00, italic from 1.05 (bold italic) to 2
        if sc >= 1.08 then Italic := 1 else if sc <= 1.02 then Italic := 0 else Italic := -1;
      end;
    end;

  SetLength(italic, Length(AWords));
  all := True;
  i := 0;
  while i <= High(AWords) do
  begin
    first := i;
    line := AWords[i].Line;
    while (i <= High(AWords)) and (AWords[i].Line = line) do Inc(i);
    last := i - 1;

    // the ones not sure, like the nearest ones of the line that are
    for j := first to last do
    begin
      italic[j] := AWords[j].Italic;
      if italic[j] >= 0 then Continue;
      a := -1;
      for k := j-1 downto first do
        if AWords[k].Italic >= 0 then begin a := AWords[k].Italic; Break; end;
      b := -1;
      for k := j+1 to last do
        if AWords[k].Italic >= 0 then begin b := AWords[k].Italic; Break; end;
      if a < 0 then italic[j] := Max(0, b)
      else if b < 0 then italic[j] := a
      else if a = b then italic[j] := a
      else italic[j] := 0;
    end;

    n := last - first + 1;
    it := 0;
    for j := first to last do Inc(it, italic[j]);
    // songs: a line with ♪ and half of it italic is all italic
    if (it * 4 >= n * 3) or ((ANoteLines[line] or ANoteEnds[line]) and (it * 2 >= n)) then
      for j := first to last do italic[j] := 1;
    for j := first to last do
      if italic[j] = 0 then all := False;
  end;

  // the text, the fixes are done word by word of each line
  cur := False;
  i := 0;
  while i <= High(AWords) do
  begin
    first := i;
    line := AWords[i].Line;
    while (i <= High(AWords)) and (AWords[i].Line = line) do Inc(i);
    last := i - 1;

    ws := NIL;
    SetLength(ws, last - first + 1);
    for j := first to last do ws[j - first] := AWords[j].Text;
    FixOCRWords(ws);

    lineText := '';
    for j := first to last do
    begin
      s := ws[j - first];
      if (j = first) and ANoteLines[line] then
      begin
        // the ♪ was erased before reading: "(" alone is the one of "(♪"
        if s = '(' then
          s := '(' + MUSIC_NOTE
        else if s.StartsWith('(') then
          s := '(' + MUSIC_NOTE + ' ' + Copy(s, 2, MaxInt)
        else
          s := MUSIC_NOTE + ' ' + s;
      end;
      if not all then
      begin
        if (italic[j] = 1) and not cur then
        begin
          s := '{\i1}' + s;
          cur := True;
        end
        else if (italic[j] = 0) and cur then
        begin
          if j = first then
            Result := Result + '{\i0}'
          else
            lineText := lineText + '{\i0}';
          cur := False;
        end;
      end;
      if j > first then lineText := lineText + ' ';
      lineText := lineText + s;
    end;
    // the ♪ erased at the end, before a ")" if there's one
    if ANoteEnds[line] then
    begin
      if lineText.EndsWith(')') then
        Insert(' ' + MUSIC_NOTE, lineText, Length(lineText))
      else
        lineText := lineText + ' ' + MUSIC_NOTE;
    end;

    if Result <> '' then Result := Result + LineEnding;
    Result := Result + lineText;
  end;

  if all then
    Result := '{\i1}' + Result + '{\i0}'
  else if cur then
    Result := Result + '{\i0}';
end;

// -----------------------------------------------------------------------------

procedure TfrmImportSUP.btnOCRClick(Sender: TObject);
var
  c, r: Integer;
  s, lang, txt, saved: String;
  bmp: TBGRABitmap;
  ink: TInkMask;
  words, words2: TOCRWords;
  notes, noteEnds: TBooleanDynArray;
  useOEM: Boolean;

  // 0 ok, 1 it didn't run, 2 it doesn't work here, 3 the language
  function RunTesseract(const AFileName: String): Integer;
  var
    i: Integer;
    params: TStringArray;
  begin
    params := Tesseract_Params.Split(' ');
    for i := 0 to High(params) do
      params[i] := StringsReplace(params[i], ['%input', '%lang'], [AFileName, lang], []);

    // without it tesseract looks in the folder it was built with
    // (/usr/local/share/tessdata, /opt/homebrew/share/tessdata...) and
    // doesn't see the languages downloaded by Tero
    // --psm 6: a single block of text. With the automatic page layout
    // short entries ("OK.", "Go!") often came back empty
    // --oem 1: only the LSTM engine. The traineddata of tessdata has the old
    // one too, and both together gave "I'lll", "Soam |" or "-Who"
    // tessedit_create_tsv: the words with their boxes, for italics and ♪
    SetLength(params, Length(params)+6);
    params[High(params)-5] := '--tessdata-dir';
    params[High(params)-4] := TessDataFolder;
    params[High(params)-3] := '--psm';
    params[High(params)-2] := '6';
    params[High(params)-1] := '-c';
    params[High(params)]   := 'tessedit_create_tsv=1';
    if useOEM then
    begin
      SetLength(params, Length(params)+2);
      params[High(params)-1] := '--oem';
      params[High(params)]   := '1';
    end;

    TessOutput := '';
    if not ExecuteAppEx(Tools.Tesseract, params, NIL, @TessCB) then
      Result := 1
    else if IsTesseractRunError(TessOutput) then
      Result := 2
    else if IsTesseractLangError(TessOutput) then
    begin
      // a traineddata with only the old engine: without --oem 1, from now on
      if useOEM then
      begin
        useOEM := False;
        Result := RunTesseract(AFileName);
      end
      else
        Result := 3;
    end
    else
      Result := 0;
  end;

begin
  useOEM := True;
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
          if not MakeOCRInk(bmp, ink) then
            Continue;
        finally
          bmp.Free;
        end;

        try
          if not SaveInkForOCR(ink, s) then Continue;
          r := RunTesseract(s);
          if r = 0 then
          begin
            if ParseTesseractTSV(TessOutput, words) then
            begin
              // with ♪ erased, read again: tesseract joins it to the next letter
              if FindMusicNotes(ink, words, notes, noteEnds) and SaveInkForOCR(ink, s) then
              begin
                r := RunTesseract(s);
                if (r = 0) and ParseTesseractTSV(TessOutput, words2) and (Length(words2) > 0) and
                  (words2[High(words2)].Line = words[High(words)].Line) then
                  words := words2;
              end;
              // the spaces of a larger reading (see FixOCRSpaces); if it
              // fails the first reading is used as it is
              if (r = 0) and SaveInkForOCRScaled(ink, OCR_SPACES_SCALE, s) then
              begin
                saved := TessOutput;
                if (RunTesseract(s) = 0) and ParseTesseractTSV(TessOutput, words2, OCR_SPACES_SCALE) then
                  FixOCRSpaces(words, words2);
                TessOutput := saved;
              end;
              if r = 0 then
                txt := BuildOCRText(words, ink, notes, noteEnds);
            end
            else
            begin
              // an old tesseract without tsv: the text, italic or not as a whole
              txt := FixOCRText(Trim(TessOutput));
              if (txt <> '') and (ItalicScore(ink, 0, 0, Length(ink[0]), Length(ink)) >= 1.08) then
                txt := '{\i1}' + txt + '{\i0}';
            end;
          end;
        finally
          if FileExists(s) then
            DeleteFile(s);
        end;

        case r of
          1: begin
               ShowErrorMessageDialog(Format(lngTesseractRunError, [Tools.Tesseract]));
               Exit;
             end;
          2: begin
               ShowErrorMessageDialog(Format(lngTesseractRunError, [FirstLine(TessOutput)]));
               Exit;
             end;
          3: begin
               ShowErrorMessageDialog(Format(lngTesseractLangError, [cboLanguage.Text]));
               Exit;
             end;
        end;

        if CancelProcess then Exit;

        s := txt;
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

