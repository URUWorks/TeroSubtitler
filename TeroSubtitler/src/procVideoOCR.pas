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

unit procVideoOCR;

// Subtitles burned into the video (hardsubs): FFmpeg decodes the area of the
// frame where they are, in gray, and each frame is searched for text: light
// pixels with a dark border (the outline or the shadow of the letters) close
// to them. Consecutive frames with the same text are one subtitle, and its
// image is what stays in most of those frames (the background moves, the
// text doesn't). The images are read with Tesseract in the OCR window
// (Import SUP), like the ones of a Blu-ray or a DVD.
//
// No LCL here: the scan only needs FFmpeg (TProcess) and the arrays

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

type

  // where the subtitles are searched
  TVideoOCRArea = (voaBottomQuarter, voaBottomThird, voaBottomHalf, voaTopThird, voaWholeFrame, voaCustom);

  // voaCustom: the edges of the area, in % of the frame (from its top and
  // from its left)
  TVideoOCRRect = record
    Left, Top, Right, Bottom: Integer;
  end;

  TVideoOCRSettings = record
    Area       : TVideoOCRArea;
    Custom     : TVideoOCRRect; // voaCustom
    Brightness : Integer; // the minimum luma of the text, 0..255
    Step       : Integer; // one of every Step frames is analyzed (1, 2, 4)
  end;

  // the size the area is analyzed at (the video scaled to at most
  // VIDEOOCR_MAX_WIDTH) and its place in the frame, at that scale
  TVideoOCRGeometry = record
    Width,              // of the area
    Height,
    Top,                // of the area, in the scaled frame
    FrameHeight : Integer; // the scaled frame
    Left,               // of the area, in the scaled frame (voaCustom)
    FrameWidth  : Integer;
  end;

  // a subtitle found: its times and its text, one bit per pixel
  TVideoOCRItem = record
    InCue,
    OutCue  : Int64;   // ms, video time
    Left,
    Top,               // in the area
    Width,
    Height  : Integer;
    Ink     : TBytes;  // Width*Height bits, rows of (Width+7) div 8 bytes
  end;

  TVideoOCRItems = array of TVideoOCRItem;

  // the text of one frame: AInk[y*W+x] = 1 is a pixel of the text
  TVideoOCRDetector = class
  private
    FW, FH     : Integer;
    FBright    : Byte;
    FDark      : Byte;
    FRadius    : Integer;
    FMaxH      : Integer; // the highest a letter can be
    FNear      : TBytes;  // a dark pixel near (in the row or the column)
    FRowCount  : array of Integer;
    FLabels    : array of Integer;
    FStack     : array of Integer;
    procedure MakeNear(const AGray: PByte);
  public
    constructor Create(const AWidth, AHeight, AFrameHeight, ABrightness: Integer);
    // AGray: W*H bytes. Returns the pixels of the text in AInk (W*H bytes)
    function Detect(const AGray: PByte; var AInk: TBytes): Integer;
    property Width: Integer read FW;
    property Height: Integer read FH;
  end;

  // the progress of the scan; ACancel stops it
  TVideoOCRProgressEvent = procedure(const APosition, AMax: Integer; var ACancel: Boolean) of object;

const
  VIDEOOCR_MAX_WIDTH = 1280; // the text is about 30 px high, enough for Tesseract
  VIDEOOCR_CELL      = 8;    // the frames are compared in cells of 8x8 px

// the area of the frame analyzed, at the analysis scale
function VideoOCRGeometry(const AVideoWidth, AVideoHeight: Integer; const AArea: TVideoOCRArea): TVideoOCRGeometry; overload;
function VideoOCRGeometry(const AVideoWidth, AVideoHeight: Integer; const AArea: TVideoOCRArea; const ACustom: TVideoOCRRect): TVideoOCRGeometry; overload;
// the custom area kept inside the frame, at least 5% high and wide
function VideoOCRValidRect(const ARect: TVideoOCRRect): TVideoOCRRect;
function SameVideoOCRRect(const A, B: TVideoOCRRect): Boolean;

// the rate given to the fps filter of ffmpeg: "24000/1001" for 23.976...
function VideoOCRRateStr(const AFPS: Double; const AStep: Integer): String;

// the ffmpeg parameters that write the area of each frame, in gray, to stdout
function VideoOCRFFmpegParams(const AFileName: String; const AGeometry: TVideoOCRGeometry; const AArea: TVideoOCRArea; const AFPS: Double; const AStep: Integer): TStringArray;

// the scan: AFFmpeg is the executable. AVideoWidth/Height are the decoded
// size, ADurationMs is only for the progress (0 if it isn't known). False if
// ffmpeg couldn't be run or gave no frame (AError says why) or if it was
// cancelled (AError empty)
function ScanVideoForSubtitles(const AFFmpeg, AFileName: String;
  const AVideoWidth, AVideoHeight: Integer; const AFPS: Double;
  const ADurationMs: Int64; const ASettings: TVideoOCRSettings;
  const AOnProgress: TVideoOCRProgressEvent; out AItems: TVideoOCRItems;
  out AError: String): Boolean;

// for the preview of one frame: the text of the area (AGray, W*H) after the
// filter of the letters: 0 no text, 1 text kept, 2 light and bordered but
// not like letters (dropped)
function VideoOCRPreviewMask(const AGray: TBytes; const AGeometry: TVideoOCRGeometry;
  const ABrightness: Integer): TBytes;

// one frame of the area, at ATimeMs (video time), as the scan reads it
function VideoOCRGrabFrame(const AFFmpeg, AFileName: String; const AGeometry: TVideoOCRGeometry;
  const AArea: TVideoOCRArea; const ATimeMs: Int64; out AGray: TBytes): Boolean;

// the pixel (x, y) of an item is text
function VideoOCRItemPixel(const AItem: TVideoOCRItem; const X, Y: Integer): Boolean; inline;

// -----------------------------------------------------------------------------

implementation

uses
  Process, Math;

type

  // the subtitle being found: the frames it's in
  TVideoOCRSegment = record
    Open       : Boolean;
    First,
    Last       : Integer;     // frame numbers
    Frames     : Integer;     // frames with text in it
    Counts     : array of Word; // per pixel: frames it was text in
    RefCells   : TBytes;      // the cells of the frame with most text
    RefInk     : Integer;
  end;

  // the scan, frame by frame
  TVideoOCRScanner = class
  private
    FGeo       : TVideoOCRGeometry;
    FSettings  : TVideoOCRSettings;
    FFrameMs   : Double;
    FDetector  : TVideoOCRDetector;
    FInk       : TBytes;
    FCells,
    FPrevCells : TBytes;
    FCW, FCH   : Integer;
    FPrevInk   : Integer;
    FMinInk    : Integer;
    FSeg       : TVideoOCRSegment;
    FItems     : TVideoOCRItems;
    FCount     : Integer;
    procedure MakeCells(const AInk: TBytes; var ACells: TBytes);
    procedure StartSegment(const AFrame: Integer);
    procedure AddToSegment(const AFrame, AInkCount: Integer);
    procedure CloseSegment(const AEndFrame: Integer);
  public
    constructor Create(const AGeometry: TVideoOCRGeometry; const ASettings: TVideoOCRSettings; const AFrameMs: Double);
    destructor Destroy; override;
    procedure AddFrame(const AFrame: Integer; const AGray: PByte);
    function Finish(const AEndFrame: Integer): TVideoOCRItems;
  end;

const
  SPLIT_PREV = 0.40; // a frame this different from the one before is another subtitle
  SPLIT_REF  = 0.60; // ... or this different from the fullest one of the subtitle
  MERGE_SAME = 0.30; // two subtitles one after the other this alike are one
  MIN_DURATION_MS = 200;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

function VideoOCRItemPixel(const AItem: TVideoOCRItem; const X, Y: Integer): Boolean; inline;
begin
  Result := (AItem.Ink[Y * ((AItem.Width + 7) shr 3) + (X shr 3)] and (1 shl (X and 7))) <> 0;
end;

// -----------------------------------------------------------------------------

// 1 - |A and B| / |A or B| of the cells on, 0 when both are empty
function CellDistance(const A, B: TBytes): Double;
var
  i, both, any: Integer;
begin
  both := 0;
  any  := 0;
  for i := 0 to High(A) do
    if (A[i] <> 0) or (B[i] <> 0) then
    begin
      Inc(any);
      if (A[i] <> 0) and (B[i] <> 0) then Inc(both);
    end;

  if any = 0 then
    Result := 0
  else
    Result := 1 - both / any;
end;

// -----------------------------------------------------------------------------

function VideoOCRValidRect(const ARect: TVideoOCRRect): TVideoOCRRect;
const
  MIN_SIZE = 5;
begin
  Result.Left   := EnsureRange(ARect.Left, 0, 100 - MIN_SIZE);
  Result.Top    := EnsureRange(ARect.Top, 0, 100 - MIN_SIZE);
  Result.Right  := EnsureRange(ARect.Right, Result.Left + MIN_SIZE, 100);
  Result.Bottom := EnsureRange(ARect.Bottom, Result.Top + MIN_SIZE, 100);
end;

// -----------------------------------------------------------------------------

function SameVideoOCRRect(const A, B: TVideoOCRRect): Boolean;
begin
  Result := (A.Left = B.Left) and (A.Top = B.Top) and (A.Right = B.Right) and (A.Bottom = B.Bottom);
end;

// -----------------------------------------------------------------------------

function VideoOCRGeometry(const AVideoWidth, AVideoHeight: Integer; const AArea: TVideoOCRArea): TVideoOCRGeometry;
var
  r: TVideoOCRRect;
begin
  r.Left := 0; r.Top := 0; r.Right := 100; r.Bottom := 100;
  Result := VideoOCRGeometry(AVideoWidth, AVideoHeight, AArea, r);
end;

// -----------------------------------------------------------------------------

function VideoOCRGeometry(const AVideoWidth, AVideoHeight: Integer; const AArea: TVideoOCRArea; const ACustom: TVideoOCRRect): TVideoOCRGeometry;
var
  w, h: Integer;
  r: TVideoOCRRect;
begin
  w := Max(2, AVideoWidth);
  h := Max(2, AVideoHeight);
  // even sizes, some ffmpeg filters want them
  Result.Width       := Min(w, VIDEOOCR_MAX_WIDTH) and not 1;
  Result.FrameHeight := Max(2, Round(h * Result.Width / w)) and not 1;
  Result.FrameWidth  := Result.Width;
  Result.Left        := 0;

  if AArea = voaCustom then
  begin
    // the scaled frame is cut (scale, then crop): exact, in even pixels
    r := VideoOCRValidRect(ACustom);
    Result.Left   := (Result.FrameWidth * r.Left div 100) and not 1;
    Result.Top    := (Result.FrameHeight * r.Top div 100) and not 1;
    Result.Width  := Max(2, Min(Result.FrameWidth * r.Right div 100, Result.FrameWidth) - Result.Left) and not 1;
    Result.Height := Max(2, Min(Result.FrameHeight * r.Bottom div 100, Result.FrameHeight) - Result.Top) and not 1;
    Exit;
  end;

  case AArea of
    voaBottomQuarter : Result.Height := Result.FrameHeight div 4;
    voaBottomThird   : Result.Height := Result.FrameHeight div 3;
    voaBottomHalf    : Result.Height := Result.FrameHeight div 2;
    voaTopThird      : Result.Height := Result.FrameHeight div 3;
  else
    Result.Height := Result.FrameHeight;
  end;
  Result.Height := Max(2, Result.Height and not 1);

  if AArea = voaTopThird then
    Result.Top := 0
  else
    Result.Top := Result.FrameHeight - Result.Height;
end;

// -----------------------------------------------------------------------------

function VideoOCRRateStr(const AFPS: Double; const AStep: Integer): String;
const
  NTSC: array[0..3] of Integer = (24, 30, 48, 60);
var
  fs: TFormatSettings;
  i, step: Integer;
begin
  step := Max(1, AStep);
  for i := 0 to High(NTSC) do
    if Abs(AFPS - NTSC[i] * 1000 / 1001) < 0.005 then
      Exit(Format('%d/%d', [NTSC[i] * 1000, 1001 * step]));

  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  if AFPS > 0 then
    Result := FormatFloat('0.######', AFPS / step, fs)
  else
    Result := FormatFloat('0.######', 25 / step, fs);
end;

// -----------------------------------------------------------------------------

function VideoOCRFFmpegParams(const AFileName: String; const AGeometry: TVideoOCRGeometry; const AArea: TVideoOCRArea; const AFPS: Double; const AStep: Integer): TStringArray;
var
  crop: String;
begin
  // the area in fractions of the frame, so it doesn't depend on the size
  // ffmpeg decodes at (the scale gives the exact size of the frames read)
  case AArea of
    voaBottomQuarter : crop := 'crop=iw:ih/4:0:ih-ih/4';
    voaBottomThird   : crop := 'crop=iw:ih/3:0:ih-ih/3';
    voaBottomHalf    : crop := 'crop=iw:ih/2:0:ih-ih/2';
    voaTopThird      : crop := 'crop=iw:ih/3:0:0';
    // the frame at the size of the scan, then the area (the scale after it
    // has the same size, it does nothing)
    voaCustom        : crop := Format('scale=%d:%d:flags=bilinear,crop=%d:%d:%d:%d',
      [AGeometry.FrameWidth, AGeometry.FrameHeight, AGeometry.Width, AGeometry.Height, AGeometry.Left, AGeometry.Top]);
  else
    crop := 'null';
  end;

  // setpts: the times from 0, like the player. fps: constant rate, the frame
  // n is at n/rate, also in a VFR video
  Result := ['-hide_banner', '-nostdin', '-nostats', '-loglevel', 'error',
    '-i', AFileName, '-map', '0:v:0', '-an', '-sn', '-dn',
    '-vf', Format('setpts=PTS-STARTPTS,fps=%s,%s,scale=%d:%d:flags=bilinear,format=gray',
      [VideoOCRRateStr(AFPS, AStep), crop, AGeometry.Width, AGeometry.Height]),
    '-f', 'rawvideo', '-pix_fmt', 'gray', '-'];
end;

// -----------------------------------------------------------------------------

{ TVideoOCRDetector }

// -----------------------------------------------------------------------------

constructor TVideoOCRDetector.Create(const AWidth, AHeight, AFrameHeight, ABrightness: Integer);
begin
  inherited Create;
  FW := AWidth;
  FH := AHeight;
  FBright := EnsureRange(ABrightness, 1, 255);
  // the border: clearly darker than the text. With a dim text (a gray of
  // 120 to 140, Fist of Legend, tester list of 31/12) the border was only the
  // pure black (brightness 100 - 100): now at least 45% of the brightness
  // (the same as before from 180 up)
  FDark := EnsureRange(Max(ABrightness - 100, ABrightness * 45 div 100), 0, 110);
  // how far the border can be from the edge of a letter (the antialiasing
  // and the blur of the compression between them). 3 pixels at least: in a
  // SD video the blur from the text to the border is 3 pixels wide
  FRadius := Max(3, Round(AWidth / 400));
  FMaxH := Max(8, Round(AFrameHeight * 0.15));
  SetLength(FNear, FW * FH);
  SetLength(FRowCount, FW);
  SetLength(FLabels, FW * FH);
  SetLength(FStack, 4096);
end;

// -----------------------------------------------------------------------------

procedure TVideoOCRDetector.MakeNear(const AGray: PByte);
var
  x, y, i, n, r: Integer;
  row, pNear: PByte;
  d: Byte;
begin
  r := FRadius;
  d := FDark;

  // in each row, a dark pixel within r (a window that slides)
  for y := 0 to FH-1 do
  begin
    row := AGray + y * FW;
    pNear := @FNear[y * FW];
    n := 0;
    for x := 0 to Min(r, FW-1) do
      if row[x] <= d then Inc(n);
    for x := 0 to FW-1 do
    begin
      if n > 0 then pNear[x] := 1 else pNear[x] := 0;
      // the window of x+1: [x+1-r, x+1+r]
      i := x + 1 + r;
      if (i < FW) and (row[i] <= d) then Inc(n);
      i := x - r;
      if (i >= 0) and (row[i] <= d) then Dec(n);
    end;
  end;

  // the same in each column, all the columns at a time (row by row)
  for x := 0 to FW-1 do FRowCount[x] := 0;
  for y := 0 to Min(r, FH-1) do
  begin
    row := AGray + y * FW;
    for x := 0 to FW-1 do
      if row[x] <= d then Inc(FRowCount[x]);
  end;
  for y := 0 to FH-1 do
  begin
    pNear := @FNear[y * FW];
    for x := 0 to FW-1 do
      if FRowCount[x] > 0 then pNear[x] := 1;
    i := y + 1 + r;
    if i < FH then
    begin
      row := AGray + i * FW;
      for x := 0 to FW-1 do
        if row[x] <= d then Inc(FRowCount[x]);
    end;
    i := y - r;
    if i >= 0 then
    begin
      row := AGray + i * FW;
      for x := 0 to FW-1 do
        if row[x] <= d then Dec(FRowCount[x]);
    end;
  end;
end;

// -----------------------------------------------------------------------------

// The letters of a subtitle are light shapes closed by a dark outline (or a
// shadow): every light piece whose edge is dark all around, and that isn't
// higher than a letter. A light background next to a letter touches its
// outline too, but not all around, and the light pieces of the background
// (a wall, the sky) are bigger
function TVideoOCRDetector.Detect(const AGray: PByte; var AInk: TBytes): Integer;
var
  i, j, k, x, y, sp, cur, left, top, right, bottom, edge, bordered: Integer;
  b: Byte;
  isEdge, ok: Boolean;
begin
  Result := 0;
  if Length(AInk) <> FW * FH then SetLength(AInk, FW * FH);
  MakeNear(AGray);
  b := FBright;
  for i := 0 to FW * FH - 1 do
  begin
    FLabels[i] := 0; // 0 not light, -1 light and not looked at yet
    if AGray[i] >= b then FLabels[i] := -1;
    AInk[i] := 0;
  end;

  cur := 0;
  for i := 0 to FW * FH - 1 do
    if FLabels[i] = -1 then
    begin
      Inc(cur);
      left := FW; top := FH; right := -1; bottom := -1;
      edge := 0; bordered := 0;
      sp := 0;
      FLabels[i] := cur;
      FStack[0] := i;
      sp := 1;
      // first pass: the piece (4-connected), its box and its edge
      while sp > 0 do
      begin
        Dec(sp);
        k := FStack[sp];
        x := k mod FW;
        y := k div FW;
        if x < left then left := x;
        if x > right then right := x;
        if y < top then top := y;
        if y > bottom then bottom := y;
        isEdge := False;
        for j := 0 to 3 do
        begin
          case j of
            0: if x > 0 then k := y*FW + x-1 else begin isEdge := True; Continue; end;
            1: if x < FW-1 then k := y*FW + x+1 else begin isEdge := True; Continue; end;
            2: if y > 0 then k := (y-1)*FW + x else begin isEdge := True; Continue; end;
            3: if y < FH-1 then k := (y+1)*FW + x else begin isEdge := True; Continue; end;
          end;
          if FLabels[k] = -1 then
          begin
            FLabels[k] := cur;
            if sp > High(FStack) then SetLength(FStack, Length(FStack) * 2);
            FStack[sp] := k;
            Inc(sp);
          end
          else if FLabels[k] = 0 then
            isEdge := True;
        end;
        if isEdge then
        begin
          Inc(edge);
          // the border of the frame (the area) isn't an outline
          if (FNear[y*FW + x] <> 0) and (x > 0) and (x < FW-1) and (y > 0) and (y < FH-1) then
            Inc(bordered);
        end;
      end;

      // a letter: not too big, and closed by the outline (some edge pixels
      // can miss it: the antialiasing, the blocks of the compression)
      ok := (bottom - top + 1 <= FMaxH) and (right - left + 1 <= FMaxH * 2) and
        (edge > 0) and (bordered * 100 >= edge * 92);
      if ok then
        // second pass, over its box: its pixels are text
        for y := top to bottom do
          for x := left to right do
          begin
            k := y*FW + x;
            if FLabels[k] = cur then
            begin
              AInk[k] := 1;
              Inc(Result);
            end;
          end;
    end;
end;

// -----------------------------------------------------------------------------

{ Letters }

// -----------------------------------------------------------------------------

// What is like letters in AInk (W*H, 1 = text): the connected pieces as high
// as letters (1.5% to 15% of the frame) and the small ones (dots, commas,
// accents) next to them. Whatever else is set to 2: the edges of a window or
// of a lamp have a dark border too, but they aren't as high as a letter or
// are much bigger. Returns the pixels kept
function KeepLetters(var AInk: TBytes; const W, H, AFrameHeight: Integer): Integer;
type
  TPiece = record
    Left, Top, Right, Bottom, Pixels: Integer;
  end;
var
  labels: array of Integer;
  stack: array of Integer;
  pieces: array of TPiece;
  i, j, k, x, y, sp, cur, minH, maxH, ph, lineTop, lineBottom, lineLeft, lineRight, margin: Integer;
  valid: array of Boolean;
  anyValid: Boolean;

  procedure Push(const AIndex: Integer); inline;
  begin
    if sp > High(stack) then SetLength(stack, Length(stack) * 2 + 1024);
    stack[sp] := AIndex;
    Inc(sp);
  end;

begin
  Result := 0;
  if (W <= 0) or (H <= 0) then Exit;

  minH := Max(4, Round(AFrameHeight * 0.015));
  maxH := Max(minH + 1, Round(AFrameHeight * 0.15));

  SetLength(labels, W * H);
  for i := 0 to High(labels) do labels[i] := -1;
  stack := NIL;
  SetLength(stack, 1024);
  pieces := NIL;

  // the pieces, 8-connected
  for i := 0 to W * H - 1 do
    if (AInk[i] <> 0) and (labels[i] < 0) then
    begin
      cur := Length(pieces);
      SetLength(pieces, cur + 1);
      pieces[cur].Left := W; pieces[cur].Top := H;
      pieces[cur].Right := -1; pieces[cur].Bottom := -1;
      pieces[cur].Pixels := 0;
      sp := 0;
      labels[i] := cur;
      Push(i);
      while sp > 0 do
      begin
        Dec(sp);
        k := stack[sp];
        x := k mod W;
        y := k div W;
        with pieces[cur] do
        begin
          if x < Left then Left := x;
          if x > Right then Right := x;
          if y < Top then Top := y;
          if y > Bottom then Bottom := y;
          Inc(Pixels);
        end;
        for j := 0 to 7 do
        begin
          case j of
            0: if (x > 0) then k := y*W + x-1 else Continue;
            1: if (x < W-1) then k := y*W + x+1 else Continue;
            2: if (y > 0) then k := (y-1)*W + x else Continue;
            3: if (y < H-1) then k := (y+1)*W + x else Continue;
            4: if (x > 0) and (y > 0) then k := (y-1)*W + x-1 else Continue;
            5: if (x < W-1) and (y > 0) then k := (y-1)*W + x+1 else Continue;
            6: if (x > 0) and (y < H-1) then k := (y+1)*W + x-1 else Continue;
            7: if (x < W-1) and (y < H-1) then k := (y+1)*W + x+1 else Continue;
          end;
          if (AInk[k] <> 0) and (labels[k] < 0) then
          begin
            labels[k] := cur;
            Push(k);
          end;
        end;
      end;
    end;

  // the letters, and the box of the lines they are in
  SetLength(valid, Length(pieces));
  anyValid := False;
  lineTop := H; lineBottom := -1; lineLeft := W; lineRight := -1;
  for i := 0 to High(pieces) do
    with pieces[i] do
    begin
      ph := Bottom - Top + 1;
      // a letter isn't wider than a whole word, and has some ink: a
      // rectangle outline (a frame, a window) has almost none for its box
      valid[i] := (ph >= minH) and (ph <= maxH) and (Right - Left + 1 <= maxH * 4) and
        (Pixels * 25 >= (Right - Left + 1) * ph);
      if valid[i] then
      begin
        anyValid := True;
        lineTop    := Min(lineTop, Top);
        lineBottom := Max(lineBottom, Bottom);
        lineLeft   := Min(lineLeft, Left);
        lineRight  := Max(lineRight, Right);
      end;
    end;

  // the small ones are kept inside the box of the letters (and a bit
  // around it: the accents over the first line, the commas under the last)
  margin := minH;
  for i := 0 to High(pieces) do
    if not valid[i] and anyValid then
      with pieces[i] do
        // and not the specks of the background (a dot of an "i" is bigger)
        valid[i] := (Bottom - Top + 1 < minH) and (Right - Left + 1 < maxH) and
          (Pixels >= Max(3, (minH * minH) div 12)) and
          (Top >= lineTop - margin) and (Bottom <= lineBottom + margin) and
          (Left >= lineLeft - margin * 2) and (Right <= lineRight + margin * 2);

  for i := 0 to W * H - 1 do
    if labels[i] >= 0 then
    begin
      if valid[labels[i]] then
      begin
        AInk[i] := 1;
        Inc(Result);
      end
      else
        AInk[i] := 2;
    end;
end;

// -----------------------------------------------------------------------------

{ TVideoOCRScanner }

// -----------------------------------------------------------------------------

constructor TVideoOCRScanner.Create(const AGeometry: TVideoOCRGeometry; const ASettings: TVideoOCRSettings; const AFrameMs: Double);
begin
  inherited Create;
  FGeo := AGeometry;
  FSettings := ASettings;
  FFrameMs := AFrameMs;
  FDetector := TVideoOCRDetector.Create(FGeo.Width, FGeo.Height, FGeo.FrameHeight, ASettings.Brightness);
  FCW := (FGeo.Width + VIDEOOCR_CELL - 1) div VIDEOOCR_CELL;
  FCH := (FGeo.Height + VIDEOOCR_CELL - 1) div VIDEOOCR_CELL;
  SetLength(FCells, FCW * FCH);
  SetLength(FPrevCells, FCW * FCH);
  FPrevInk := 0;
  // "OK." at 30 px high has about 400 px of text
  FMinInk := Max(60, (FGeo.Width * FGeo.Height) div 1500);
  FSeg.Open := False;
  FItems := NIL;
  FCount := 0;
end;

// -----------------------------------------------------------------------------

destructor TVideoOCRScanner.Destroy;
begin
  FDetector.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TVideoOCRScanner.MakeCells(const AInk: TBytes; var ACells: TBytes);
var
  x, y, cx, cy: Integer;
  counts: array of Word;
begin
  SetLength(counts, FCW * FCH);
  for y := 0 to FGeo.Height-1 do
  begin
    cy := (y div VIDEOOCR_CELL) * FCW;
    for x := 0 to FGeo.Width-1 do
      if AInk[y * FGeo.Width + x] = 1 then
      begin
        cx := x div VIDEOOCR_CELL;
        Inc(counts[cy + cx]);
      end;
  end;
  // a cell is on with a few pixels: one alone is noise
  for x := 0 to High(counts) do
    if counts[x] >= 3 then ACells[x] := 1 else ACells[x] := 0;
end;

// -----------------------------------------------------------------------------

procedure TVideoOCRScanner.StartSegment(const AFrame: Integer);
var
  i: Integer;
begin
  FSeg.Open   := True;
  FSeg.First  := AFrame;
  FSeg.Last   := AFrame;
  FSeg.Frames := 0;
  SetLength(FSeg.Counts, FGeo.Width * FGeo.Height);
  for i := 0 to High(FSeg.Counts) do FSeg.Counts[i] := 0;
  FSeg.RefCells := Copy(FCells);
  FSeg.RefInk := 0;
end;

// -----------------------------------------------------------------------------

procedure TVideoOCRScanner.AddToSegment(const AFrame, AInkCount: Integer);
var
  i: Integer;
begin
  FSeg.Last := AFrame;
  if FSeg.Frames < High(Word) then
  begin
    Inc(FSeg.Frames);
    for i := 0 to High(FInk) do
      if FInk[i] <> 0 then Inc(FSeg.Counts[i]);
  end;
  if AInkCount > FSeg.RefInk then
  begin
    FSeg.RefInk := AInkCount;
    FSeg.RefCells := Copy(FCells);
  end;
end;

// -----------------------------------------------------------------------------

procedure TVideoOCRScanner.CloseSegment(const AEndFrame: Integer);
var
  ink: TBytes;
  i, x, y, need, l, t, r, b, n, bpr: Integer;
  item: TVideoOCRItem;
begin
  if not FSeg.Open then Exit;
  FSeg.Open := False;
  if FSeg.Frames = 0 then Exit;

  // what was text in most of its frames
  SetLength(ink, Length(FSeg.Counts));
  need := Max(1, (FSeg.Frames + 1) div 2);
  for i := 0 to High(ink) do
    if FSeg.Counts[i] >= need then ink[i] := 1 else ink[i] := 0;
  FSeg.Counts := NIL;

  if KeepLetters(ink, FGeo.Width, FGeo.Height, FGeo.FrameHeight) < FMinInk div 2 then Exit;

  l := FGeo.Width; t := FGeo.Height; r := -1; b := -1;
  for y := 0 to FGeo.Height-1 do
    for x := 0 to FGeo.Width-1 do
      if ink[y * FGeo.Width + x] = 1 then
      begin
        if x < l then l := x;
        if x > r then r := x;
        if y < t then t := y;
        if y > b then b := y;
      end;
  if r < 0 then Exit;

  item.InCue  := Round(FSeg.First * FFrameMs);
  item.OutCue := Round(AEndFrame * FFrameMs);
  item.Left   := l;
  item.Top    := t;
  item.Width  := r - l + 1;
  item.Height := b - t + 1;
  bpr := (item.Width + 7) shr 3;
  item.Ink := NIL;
  SetLength(item.Ink, bpr * item.Height);
  FillChar(item.Ink[0], Length(item.Ink), 0);
  for y := 0 to item.Height-1 do
    for x := 0 to item.Width-1 do
      if ink[(y + t) * FGeo.Width + x + l] = 1 then
        item.Ink[y * bpr + (x shr 3)] := item.Ink[y * bpr + (x shr 3)] or (1 shl (x and 7));

  n := Length(FItems);
  if FCount >= n then SetLength(FItems, Max(64, n * 2));
  FItems[FCount] := item;
  Inc(FCount);
end;

// -----------------------------------------------------------------------------

procedure TVideoOCRScanner.AddFrame(const AFrame: Integer; const AGray: PByte);
var
  inkCount: Integer;
  hasText: Boolean;
  dPrev, dRef: Double;
begin
  inkCount := FDetector.Detect(AGray, FInk);
  hasText := inkCount >= FMinInk;
  dPrev := 0;
  dRef := 0;
  if hasText then
  begin
    MakeCells(FInk, FCells);
    if FSeg.Open then
    begin
      dPrev := CellDistance(FCells, FPrevCells);
      dRef := CellDistance(FCells, FSeg.RefCells);
    end;
  end;

  if not hasText then
    CloseSegment(AFrame)
  else
  begin
    // another text: different from the frame before (a cut to the next
    // subtitle), or little by little from the fullest one (a fade)
    if FSeg.Open and ((FPrevInk < FMinInk) or (dPrev > SPLIT_PREV) or (dRef > SPLIT_REF)) then
      CloseSegment(AFrame);
    if not FSeg.Open then StartSegment(AFrame);
    AddToSegment(AFrame, inkCount);
    Move(FCells[0], FPrevCells[0], Length(FCells));
  end;
  FPrevInk := inkCount;
end;

// -----------------------------------------------------------------------------

// the cells of an item, in the cells of the area
procedure ItemCells(const AItem: TVideoOCRItem; const ACW, ACH: Integer; out ACells: TBytes);
var
  x, y, c: Integer;
  counts: array of Word;
begin
  SetLength(counts, ACW * ACH);
  for y := 0 to AItem.Height-1 do
    for x := 0 to AItem.Width-1 do
      if VideoOCRItemPixel(AItem, x, y) then
      begin
        c := ((AItem.Top + y) div VIDEOOCR_CELL) * ACW + (AItem.Left + x) div VIDEOOCR_CELL;
        Inc(counts[c]);
      end;
  SetLength(ACells, ACW * ACH);
  for c := 0 to High(counts) do
    if counts[c] >= 3 then ACells[c] := 1 else ACells[c] := 0;
end;

// -----------------------------------------------------------------------------

function TVideoOCRScanner.Finish(const AEndFrame: Integer): TVideoOCRItems;
var
  i, n: Integer;
  a, b: TBytes;
  gap: Double;
begin
  CloseSegment(AEndFrame);
  SetLength(FItems, FCount);

  // one subtitle cut in two (a flash, a cut of the scene behind it): the
  // second one right after the first and with the same text. The image of
  // the longer one is kept
  Result := NIL;
  SetLength(Result, Length(FItems));
  n := 0;
  gap := FFrameMs * 1.5;
  for i := 0 to High(FItems) do
  begin
    if n > 0 then
    begin
      ItemCells(Result[n-1], FCW, FCH, a);
      ItemCells(FItems[i], FCW, FCH, b);
      if (FItems[i].InCue - Result[n-1].OutCue <= gap) and (CellDistance(a, b) <= MERGE_SAME) then
      begin
        if (FItems[i].OutCue - FItems[i].InCue) > (Result[n-1].OutCue - Result[n-1].InCue) then
        begin
          FItems[i].InCue := Result[n-1].InCue;
          Result[n-1] := FItems[i];
        end
        else
          Result[n-1].OutCue := FItems[i].OutCue;
        Continue;
      end;
    end;
    Result[n] := FItems[i];
    Inc(n);
  end;
  SetLength(Result, n);

  // the flashes left (a fade, a frame with something white)
  n := 0;
  for i := 0 to High(Result) do
    if Result[i].OutCue - Result[i].InCue >= MIN_DURATION_MS then
    begin
      Result[n] := Result[i];
      Inc(n);
    end;
  SetLength(Result, n);
  FItems := NIL;
  FCount := 0;
end;

// -----------------------------------------------------------------------------

{ The scan }

// -----------------------------------------------------------------------------

function ScanVideoForSubtitles(const AFFmpeg, AFileName: String;
  const AVideoWidth, AVideoHeight: Integer; const AFPS: Double;
  const ADurationMs: Int64; const ASettings: TVideoOCRSettings;
  const AOnProgress: TVideoOCRProgressEvent; out AItems: TVideoOCRItems;
  out AError: String): Boolean;
var
  geo: TVideoOCRGeometry;
  proc: TProcess;
  scanner: TVideoOCRScanner;
  frame: TBytes;
  frameSize, filled, avail, got, frameNo, total: Integer;
  fps, frameMs: Double;
  cancel: Boolean;
  errText: String;
  lastProgress: QWord;

  procedure ReadStdErr;
  var
    buf: array[0..1023] of Char;
    k: Integer;
  begin
    while proc.Stderr.NumBytesAvailable > 0 do
    begin
      k := proc.Stderr.Read(buf, SizeOf(buf));
      if k <= 0 then Break;
      // the last lines are enough to say why
      if Length(errText) < 4096 then
        errText := errText + Copy(buf, 1, k);
    end;
  end;

begin
  Result := False;
  AItems := NIL;
  AError := '';
  if (AVideoWidth <= 0) or (AVideoHeight <= 0) then Exit;

  fps := AFPS;
  if fps <= 0 then fps := 25;
  frameMs := 1000 * Max(1, ASettings.Step) / fps;
  // with the exact rate of the NTSC videos (23.976 is 24000/1001)
  if Abs(fps - 24000/1001) < 0.005 then frameMs := Max(1, ASettings.Step) * 1001 / 24
  else if Abs(fps - 30000/1001) < 0.005 then frameMs := Max(1, ASettings.Step) * 1001 / 30
  else if Abs(fps - 60000/1001) < 0.005 then frameMs := Max(1, ASettings.Step) * 1001 / 60;

  geo := VideoOCRGeometry(AVideoWidth, AVideoHeight, ASettings.Area, ASettings.Custom);
  frameSize := geo.Width * geo.Height;
  SetLength(frame, frameSize);
  if ADurationMs > 0 then
    total := Max(1, Round(ADurationMs / frameMs))
  else
    total := 0;

  errText := '';
  frameNo := 0;
  cancel := False;
  scanner := TVideoOCRScanner.Create(geo, ASettings, frameMs);
  proc := TProcess.Create(NIL);
  try
    proc.Executable := AFFmpeg;
    proc.Parameters.AddStrings(VideoOCRFFmpegParams(AFileName, geo, ASettings.Area, fps, ASettings.Step));
    proc.Options := [poUsePipes, poNoConsole];
    proc.ShowWindow := swoHide;
    try
      proc.Execute;
    except
      on E: Exception do
      begin
        AError := E.Message;
        Exit;
      end;
    end;

    filled := 0;
    lastProgress := 0;
    // the frames as they come: nothing is waited for when there's nothing to
    // read, so the window keeps answering (and the cancel button too)
    while True do
    begin
      avail := proc.Output.NumBytesAvailable;
      if avail > 0 then
      begin
        got := proc.Output.Read(frame[filled], Min(avail, frameSize - filled));
        if got > 0 then Inc(filled, got);
        if filled = frameSize then
        begin
          scanner.AddFrame(frameNo, @frame[0]);
          Inc(frameNo);
          filled := 0;
        end;
      end
      else
      begin
        ReadStdErr;
        if not proc.Running then
        begin
          // what was written before it ended
          if proc.Output.NumBytesAvailable > 0 then Continue;
          Break;
        end;
        Sleep(2);
      end;

      if Assigned(AOnProgress) and (GetTickCount64 - lastProgress >= 100) then
      begin
        lastProgress := GetTickCount64;
        AOnProgress(frameNo, Max(total, frameNo), cancel);
        if cancel then
        begin
          proc.Terminate(0);
          Exit;
        end;
      end;
    end;
    ReadStdErr;

    if frameNo = 0 then
    begin
      AError := Trim(errText);
      if AError = '' then AError := Format('exit code %d', [proc.ExitCode]);
      Exit;
    end;

    AItems := scanner.Finish(frameNo);
    Result := True;
  finally
    proc.Free;
    scanner.Free;
  end;
end;

// -----------------------------------------------------------------------------

function VideoOCRGrabFrame(const AFFmpeg, AFileName: String; const AGeometry: TVideoOCRGeometry;
  const AArea: TVideoOCRArea; const ATimeMs: Int64; out AGray: TBytes): Boolean;
var
  proc: TProcess;
  params: TStringArray;
  size, filled, got: Integer;
  fs: TFormatSettings;
  buf: array[0..1023] of Byte;
  t0: QWord;
begin
  Result := False;
  size := AGeometry.Width * AGeometry.Height;
  AGray := NIL;
  SetLength(AGray, size);

  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  // the fps filter isn't needed for one frame: the same filters without it
  params := VideoOCRFFmpegParams(AFileName, AGeometry, AArea, 25, 1);
  params[High(params)-5] := StringReplace(params[High(params)-5], 'fps=25,', '', []);
  params := Concat(['-ss', FormatFloat('0.000', Max(0, ATimeMs) / 1000, fs)], params);
  Insert(['-frames:v', '1'], params, Length(params)-1);

  proc := TProcess.Create(NIL);
  try
    proc.Executable := AFFmpeg;
    proc.Parameters.AddStrings(params);
    proc.Options := [poUsePipes, poNoConsole];
    proc.ShowWindow := swoHide;
    try
      proc.Execute;
    except
      Exit;
    end;
    filled := 0;
    t0 := GetTickCount64;
    while (filled < size) and (GetTickCount64 - t0 < 20000) do
    begin
      if proc.Output.NumBytesAvailable > 0 then
      begin
        got := proc.Output.Read(AGray[filled], Min(proc.Output.NumBytesAvailable, size - filled));
        if got > 0 then Inc(filled, got);
      end
      else
      begin
        while proc.Stderr.NumBytesAvailable > 0 do
          proc.Stderr.Read(buf, SizeOf(buf));
        if not proc.Running and (proc.Output.NumBytesAvailable = 0) then Break;
        Sleep(5);
      end;
    end;
    if proc.Running then proc.Terminate(0);
    Result := filled = size;
  finally
    proc.Free;
  end;
end;

// -----------------------------------------------------------------------------

function VideoOCRPreviewMask(const AGray: TBytes; const AGeometry: TVideoOCRGeometry;
  const ABrightness: Integer): TBytes;
var
  detector: TVideoOCRDetector;
begin
  Result := NIL;
  if Length(AGray) < AGeometry.Width * AGeometry.Height then Exit;
  detector := TVideoOCRDetector.Create(AGeometry.Width, AGeometry.Height, AGeometry.FrameHeight, ABrightness);
  try
    detector.Detect(@AGray[0], Result);
    KeepLetters(Result, AGeometry.Width, AGeometry.Height, AGeometry.FrameHeight);
  finally
    detector.Free;
  end;
end;

// -----------------------------------------------------------------------------

end.
