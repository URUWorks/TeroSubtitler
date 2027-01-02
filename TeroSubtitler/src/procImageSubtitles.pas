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

unit procImageSubtitles;

// -----------------------------------------------------------------------------
// Subtitles as images, besides Blu-ray SUP (BlurayPGSParser):
//
// BDN XML (Sony): an XML with the events and one PNG for each, the input of
//   Blu-ray authoring tools (Scenarist, BDSup2Sub, Subtitle Edit).
// VobSub (.idx + .sub): the DVD subpictures (4 colors, RLE of 2 bits,
//   interlaced) in packs of a MPEG-2 program stream of 2048 bytes, and the
//   index with the palette and the position of each one. MKV takes it too.
//
// The image of each entry is drawn by the window (TUWBGRAText) and placed in
// the frame with the same margins and alignment as the SUP.
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Types, BGRABitmap, BGRABitmapTypes;

type

  { TBDNWriter }

  TBDNWriter = class
  private
    FFileName : String;
    FBaseName : String;
    FWidth, FHeight : Integer;
    FFPS : Double;
    FLanguage : String;
    FEvents : TStringList;
    FCount : Integer;
    FFirstIn, FLastOut : Integer;
  public
    constructor Create(const AFileName: String; const AVideoWidth, AVideoHeight: Integer; const AFPS: Double; const ALanguage: String);
    destructor Destroy; override;
    procedure Add(const AImage: TBGRABitmap; const AX, AY, AInMS, AOutMS: Integer);
    procedure Finish;
  end;

  { TVobSubWriter }

  TVobSubWriter = class
  private
    FIdxName : String;
    FSub : TFileStream;
    FWidth, FHeight : Integer;
    FLanguage : String;
    FIndex : TStringList;
  public
    constructor Create(const AFileName: String; const AVideoWidth, AVideoHeight: Integer; const ALanguage: String);
    destructor Destroy; override;
    procedure Add(const AImage: TBGRABitmap; const AX, AY, AInMS, AOutMS: Integer);
    procedure Finish;
  end;

// where the image goes in the frame (as WriteSUPDisplaySet)
procedure ImagePosition(const AImageWidth, AImageHeight, AVideoWidth, AVideoHeight: Integer;
  const AMargins: TRect; const AAlignment: TAlignment; const AVerticalAlignment: TVerticalAlignment;
  out AX, AY: Integer);

// the 2 letters of a language ('es-UY' -> 'es'), 'en' if it has none
function LanguageISO2(const ALanguage: String): String;
// ISO 639-2 ('es' -> 'spa') for BDN, 'und' if unknown
function LanguageISO3(const ALanguage: String): String;

// for the tests: the 4 colors of a pixel and the RLE of one line
function VobSubPixelColor(const P: TBGRAPixel): Byte;
function VobSubEncodeSPU(const AImage: TBGRABitmap; const AX, AY, ADurationMS: Integer): TBytes;

// -----------------------------------------------------------------------------

implementation

uses
  UWSystem.TimeUtils, Math;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

procedure ImagePosition(const AImageWidth, AImageHeight, AVideoWidth, AVideoHeight: Integer;
  const AMargins: TRect; const AAlignment: TAlignment; const AVerticalAlignment: TVerticalAlignment;
  out AX, AY: Integer);
begin
  case AAlignment of
    taLeftJustify  : AX := AMargins.Left;
    taRightJustify : AX := AVideoWidth - AImageWidth - AMargins.Right;
  else
    AX := (AVideoWidth - AImageWidth) div 2;
  end;
  case AVerticalAlignment of
    taAlignTop       : AY := AMargins.Top;
    taVerticalCenter : AY := (AVideoHeight - AImageHeight) div 2;
  else
    AY := AVideoHeight - (AImageHeight + AMargins.Bottom);
  end;
  // inside the frame
  AX := EnsureRange(AX, 0, Max(0, AVideoWidth - AImageWidth));
  AY := EnsureRange(AY, 0, Max(0, AVideoHeight - AImageHeight));
end;

// -----------------------------------------------------------------------------

// the part of the image that is inside the frame (NIL if it is all inside)
function CropToFrame(const AImage: TBGRABitmap; const AX, AY, AVideoWidth, AVideoHeight: Integer): TBGRABitmap;
var
  W, H: Integer;
begin
  Result := NIL;
  W := Min(AImage.Width, AVideoWidth - AX);
  H := Min(AImage.Height, AVideoHeight - AY);
  if (W = AImage.Width) and (H = AImage.Height) then Exit;
  Result := AImage.GetPart(Rect(0, 0, Max(1, W), Max(1, H)));
end;

// -----------------------------------------------------------------------------

function LanguageISO2(const ALanguage: String): String;
var
  p: Integer;
begin
  Result := LowerCase(Trim(ALanguage));
  p := Pos('-', Result);
  if p = 0 then p := Pos('_', Result);
  if p > 0 then SetLength(Result, p - 1);
  if Length(Result) <> 2 then Result := 'en';
end;

// -----------------------------------------------------------------------------

function LanguageISO3(const ALanguage: String): String;
const
  Codes: array[0..33] of array[0..1] of String = (
    ('en', 'eng'), ('es', 'spa'), ('pt', 'por'), ('fr', 'fra'), ('de', 'deu'),
    ('it', 'ita'), ('nl', 'nld'), ('sv', 'swe'), ('da', 'dan'), ('no', 'nor'),
    ('nb', 'nob'), ('fi', 'fin'), ('is', 'isl'), ('pl', 'pol'), ('cs', 'ces'),
    ('sk', 'slk'), ('sl', 'slv'), ('hr', 'hrv'), ('sr', 'srp'), ('bg', 'bul'),
    ('ro', 'ron'), ('hu', 'hun'), ('el', 'ell'), ('tr', 'tur'), ('ru', 'rus'),
    ('uk', 'ukr'), ('he', 'heb'), ('ar', 'ara'), ('hi', 'hin'), ('th', 'tha'),
    ('zh', 'zho'), ('ja', 'jpn'), ('ko', 'kor'), ('ca', 'cat'));
var
  L: String;
  i: Integer;
begin
  Result := 'und';
  L := LanguageISO2(ALanguage);
  for i := 0 to High(Codes) do
    if Codes[i][0] = L then Exit(Codes[i][1]);
end;

// -----------------------------------------------------------------------------

{ TBDNWriter }

// -----------------------------------------------------------------------------

constructor TBDNWriter.Create(const AFileName: String; const AVideoWidth, AVideoHeight: Integer; const AFPS: Double; const ALanguage: String);
begin
  FFileName := AFileName;
  FBaseName := ChangeFileExt(ExtractFileName(AFileName), '');
  FWidth    := AVideoWidth;
  FHeight   := AVideoHeight;
  FFPS      := AFPS;
  if FFPS <= 0 then FFPS := 23.976;
  FLanguage := LanguageISO3(ALanguage);
  FEvents   := TStringList.Create;
  FCount    := 0;
  FFirstIn  := -1;
  FLastOut  := 0;
end;

// -----------------------------------------------------------------------------

destructor TBDNWriter.Destroy;
begin
  FEvents.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

function BDNTimecode(const AMS: Integer; const AFPS: Double): String;
var
  H, M, S, F: Integer;
begin
  MSToTimecodeLabel(AMS, AFPS, H, M, S, F);
  Result := Format('%.2d:%.2d:%.2d:%.2d', [H, M, S, F]);
end;

// -----------------------------------------------------------------------------

procedure TBDNWriter.Add(const AImage: TBGRABitmap; const AX, AY, AInMS, AOutMS: Integer);
var
  PNG: String;
  Img, Part: TBGRABitmap;
begin
  // bigger than the frame (a long line with a big font): what fits
  Part := CropToFrame(AImage, AX, AY, FWidth, FHeight);
  if Assigned(Part) then Img := Part else Img := AImage;
  try
    // the images next to the XML: Name_0001.png
    Inc(FCount);
    PNG := Format('%s_%.4d.png', [FBaseName, FCount]);
    Img.SaveToFile(IncludeTrailingPathDelimiter(ExtractFileDir(FFileName)) + PNG);

    if FFirstIn < 0 then FFirstIn := AInMS;
    FLastOut := AOutMS;
    FEvents.Add(Format('    <Event InTC="%s" OutTC="%s" Forced="False">', [BDNTimecode(AInMS, FFPS), BDNTimecode(AOutMS, FFPS)]));
    FEvents.Add(Format('      <Graphic Width="%d" Height="%d" X="%d" Y="%d">%s</Graphic>', [Img.Width, Img.Height, AX, AY, PNG]));
    FEvents.Add('    </Event>');
  finally
    Part.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TBDNWriter.Finish;
var
  L: TStringList;
  VideoFormat, Rate, Title: String;
  FS: TFormatSettings;
begin
  // the names of the BDN format (0.93): 1080p/i, 720p, 576i, 480i
  case FHeight of
    480  : VideoFormat := '480i';
    576  : VideoFormat := '576i';
    720  : VideoFormat := '720p';
    1080 : VideoFormat := '1080p';
    2160 : VideoFormat := '2160p';
  else
    VideoFormat := IntToStr(FHeight) + 'p';
  end;

  FS := DefaultFormatSettings;
  FS.DecimalSeparator := '.';
  if Abs(FFPS - 24000/1001) < 0.01 then Rate := '23.976'
  else if Abs(FFPS - 30000/1001) < 0.01 then Rate := '29.97'
  else if Abs(FFPS - 60000/1001) < 0.01 then Rate := '59.94'
  else Rate := FormatFloat('0.###', FFPS, FS);

  Title := StringReplace(StringReplace(StringReplace(FBaseName, '&', '&amp;', [rfReplaceAll]), '"', '&quot;', [rfReplaceAll]), '<', '&lt;', [rfReplaceAll]);
  if FFirstIn < 0 then FFirstIn := 0;

  L := TStringList.Create;
  try
    L.Add('<?xml version="1.0" encoding="UTF-8"?>');
    L.Add('<BDN Version="0.93" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xsi:noNamespaceSchemaLocation="BD-03-006-0093b BDN File Format.xsd">');
    L.Add('  <Description>');
    L.Add(Format('    <Name Title="%s" Content=""/>', [Title]));
    L.Add(Format('    <Language Code="%s"/>', [FLanguage]));
    L.Add(Format('    <Format VideoFormat="%s" FrameRate="%s" DropFrame="False"/>', [VideoFormat, Rate]));
    L.Add(Format('    <Events Type="Graphic" FirstEventInTC="%s" LastEventOutTC="%s" NumberofEvents="%d"/>',
      [BDNTimecode(FFirstIn, FFPS), BDNTimecode(FLastOut, FFPS), FCount]));
    L.Add('  </Description>');
    L.Add('  <Events>');
    L.AddStrings(FEvents);
    L.Add('  </Events>');
    L.Add('</BDN>');
    L.WriteBOM := False;
    L.SaveToFile(FFileName, TEncoding.UTF8);
  finally
    L.Free;
  end;
end;

// -----------------------------------------------------------------------------

{ VobSub }

// -----------------------------------------------------------------------------

const
  // the 4 colors of the subpicture, index of the palette of the .idx:
  // 0 background (transparent), 1 text, 2 outline, 3 antialiasing
  VobSubPalette = '000000, ffffff, 000000, 808080, 000000, 000000, 000000, 000000, ' +
                  '000000, 000000, 000000, 000000, 000000, 000000, 000000, 000000';
  PackSize = 2048;

// -----------------------------------------------------------------------------

function VobSubPixelColor(const P: TBGRAPixel): Byte;
var
  Lum: Integer;
begin
  if P.alpha < 64 then Exit(0);
  Lum := (P.red * 299 + P.green * 587 + P.blue * 114) div 1000;
  if Lum >= 160 then
    Result := 1
  else if Lum < 64 then
    Result := 2
  else
    Result := 3;
end;

// -----------------------------------------------------------------------------

type

  { TNibbleWriter }

  TNibbleWriter = record
    Data : TBytes;
    Len  : Integer; // in nibbles
  end;

procedure NibbleAdd(var W: TNibbleWriter; const ANibble: Byte);
var
  i: Integer;
begin
  i := W.Len div 2;
  if i >= Length(W.Data) then SetLength(W.Data, Max(64, Length(W.Data) * 2));
  if W.Len mod 2 = 0 then
    W.Data[i] := (ANibble and $F) shl 4
  else
    W.Data[i] := W.Data[i] or (ANibble and $F);
  Inc(W.Len);
end;

// -----------------------------------------------------------------------------

// one run: 1-3 in 1 nibble, 4-15 in 2, 16-63 in 3, 64-255 in 4 and
// 0 (to the end of the line) in 4
procedure RunAdd(var W: TNibbleWriter; const ACount: Integer; const AColor: Byte);
var
  V, N, k: Integer;
begin
  V := (ACount shl 2) or (AColor and 3);
  if ACount = 0 then N := 4
  else if ACount < 4 then N := 1
  else if ACount < 16 then N := 2
  else if ACount < 64 then N := 3
  else N := 4;
  for k := N-1 downto 0 do
    NibbleAdd(W, (V shr (k * 4)) and $F);
end;

// -----------------------------------------------------------------------------

procedure EncodeLine(var W: TNibbleWriter; const AImage: TBGRABitmap; const AY: Integer);
var
  Line: PBGRAPixel;
  x, Run: Integer;
  C, Cur: Byte;
begin
  Line := AImage.ScanLine[AY];
  x := 0;
  while x < AImage.Width do
  begin
    Cur := VobSubPixelColor(Line[x]);
    Run := 1;
    while (x + Run < AImage.Width) and (Run < 255) do
    begin
      C := VobSubPixelColor(Line[x + Run]);
      if C <> Cur then Break;
      Inc(Run);
    end;
    if x + Run >= AImage.Width then
    begin
      // the rest of the line
      if Run < 4 then RunAdd(W, Run, Cur) else RunAdd(W, 0, Cur);
    end
    else
      RunAdd(W, Run, Cur);
    Inc(x, Run);
  end;
  // each line starts on a whole byte
  if W.Len mod 2 = 1 then NibbleAdd(W, 0);
end;

// -----------------------------------------------------------------------------

function VobSubEncodeSPU(const AImage: TBGRABitmap; const AX, AY, ADurationMS: Integer): TBytes;
var
  W: TNibbleWriter;
  y, TopLen, RLELen, C1, C2, Size, n, X2, Y2, Delay: Integer;

  procedure B(const V: Integer);
  begin
    Result[n] := V and $FF;
    Inc(n);
  end;

  procedure W16(const V: Integer);
  begin
    B(V shr 8);
    B(V);
  end;

begin
  W.Data := NIL;
  W.Len := 0;
  // interlaced: the even lines (top field), then the odd ones
  y := 0;
  while y < AImage.Height do
  begin
    EncodeLine(W, AImage, y);
    Inc(y, 2);
  end;
  TopLen := W.Len div 2;
  y := 1;
  while y < AImage.Height do
  begin
    EncodeLine(W, AImage, y);
    Inc(y, 2);
  end;
  RLELen := W.Len div 2;

  C1 := 4 + RLELen;   // first control sequence
  C2 := C1 + 24;      // second one (stop)
  if C2 mod 2 = 1 then Inc(C2); // even, with a padding byte
  Size := C2 + 6;

  Result := NIL;
  SetLength(Result, Size);
  n := 0;
  W16(Size);
  W16(C1);
  if RLELen > 0 then System.Move(W.Data[0], Result[4], RLELen);
  n := C1;

  X2 := AX + AImage.Width - 1;
  Y2 := AY + AImage.Height - 1;

  // start: colors, contrast, area, offsets of the fields, start display
  W16(0);          // at once
  W16(C2);         // next sequence
  B($03); B($32); B($10);          // SET_COLOR: 3=e2, 2=e1, 1=pattern, 0=background
  B($04); B($FF); B($F0);          // SET_CONTR: background transparent, the rest opaque
  B($05);                          // SET_DAREA
  B(AX shr 4); B(((AX and $F) shl 4) or (X2 shr 8)); B(X2);
  B(AY shr 4); B(((AY and $F) shl 4) or (Y2 shr 8)); B(Y2);
  B($06); W16(4); W16(4 + TopLen); // SET_DSPXA
  B($01);                          // STA_DSP
  B($FF);                          // end
  while n < C2 do B($FF);

  // stop, after the duration (in units of 1024/90000 s)
  Delay := Round(ADurationMS * 90 / 1024);
  if Delay > $FFFF then Delay := $FFFF;
  W16(Delay);
  W16(C2);         // points to itself: the last one
  B($02);          // STP_DSP
  B($FF);
end;

// -----------------------------------------------------------------------------

constructor TVobSubWriter.Create(const AFileName: String; const AVideoWidth, AVideoHeight: Integer; const ALanguage: String);
begin
  FIdxName  := ChangeFileExt(AFileName, '.idx');
  FSub      := TFileStream.Create(ChangeFileExt(AFileName, '.sub'), fmCreate);
  FWidth    := AVideoWidth;
  FHeight   := AVideoHeight;
  FLanguage := LanguageISO2(ALanguage);
  FIndex    := TStringList.Create;
end;

// -----------------------------------------------------------------------------

destructor TVobSubWriter.Destroy;
begin
  FSub.Free;
  FIndex.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TVobSubWriter.Add(const AImage: TBGRABitmap; const AX, AY, AInMS, AOutMS: Integer);
var
  SPU, Pack: TBytes;
  PTS: Int64;
  SPos, Chunk, Head, Pad, n, H, M, S, MS: Integer;
  First: Boolean;
  FilePos: Int64;
  Part: TBGRABitmap;

  procedure B(const V: Integer);
  begin
    Pack[n] := V and $FF;
    Inc(n);
  end;

  procedure PackHeader(const SCR: Int64; const AStuffing: Integer);
  var
    k: Integer;
  begin
    B($00); B($00); B($01); B($BA);
    // MPEG-2: '01' SCR, extension 0
    B($44 or ((SCR shr 27) and $38) or ((SCR shr 28) and $03));
    B(SCR shr 20);
    B($04 or ((SCR shr 12) and $F8) or ((SCR shr 13) and $03));
    B(SCR shr 5);
    B($04 or ((SCR shl 3) and $F8));
    B($01);
    B($01); B($89); B($C3);          // mux rate of DVD (10.08 Mbit/s)
    B($F8 or AStuffing);
    for k := 1 to AStuffing do B($FF);
  end;

begin
  // bigger than the frame: what fits (the decoders drop the whole image)
  Part := CropToFrame(AImage, AX, AY, FWidth, FHeight);
  try
    if Assigned(Part) then
      SPU := VobSubEncodeSPU(Part, AX, AY, AOutMS - AInMS)
    else
      SPU := VobSubEncodeSPU(AImage, AX, AY, AOutMS - AInMS);
  finally
    Part.Free;
  end;
  PTS := Int64(AInMS) * 90;
  FilePos := FSub.Position;

  Pack := NIL;
  SetLength(Pack, PackSize);
  SPos := 0;
  First := True;
  while SPos < Length(SPU) do
  begin
    FillChar(Pack[0], PackSize, 0);
    n := 0;
    // pack header (14) + PES header (6) + flags (3) [+ PTS (5)] + substream (1)
    Head := 14 + 6 + 3 + 1;
    if First then Inc(Head, 5);
    Chunk := Min(Length(SPU) - SPos, PackSize - Head);
    Pad := PackSize - Head - Chunk;
    // a short remainder (1-5 bytes) goes as stuffing of the pack header,
    // a longer one as a padding stream
    if (Pad > 0) and (Pad < 6) then
      PackHeader(PTS, Pad)
    else
      PackHeader(PTS, 0);

    B($00); B($00); B($01); B($BD); // private stream 1
    if First then
    begin
      B((3 + 5 + 1 + Chunk) shr 8); B(3 + 5 + 1 + Chunk);
      B($81); B($80); B($05);
      B($21 or ((PTS shr 29) and $0E));
      B(PTS shr 22);
      B($01 or ((PTS shr 14) and $FE));
      B(PTS shr 7);
      B($01 or ((PTS shl 1) and $FE));
    end
    else
    begin
      B((3 + 1 + Chunk) shr 8); B(3 + 1 + Chunk);
      B($81); B($00); B($00);
    end;
    B($20); // subpicture stream 0
    System.Move(SPU[SPos], Pack[n], Chunk);
    Inc(n, Chunk);
    Inc(SPos, Chunk);

    if Pad >= 6 then
    begin
      B($00); B($00); B($01); B($BE);
      B((Pad - 6) shr 8); B(Pad - 6);
      while n < PackSize do B($FF);
    end;

    FSub.WriteBuffer(Pack[0], PackSize);
    First := False;
  end;

  H  := AInMS div 3600000;
  M  := (AInMS div 60000) mod 60;
  S  := (AInMS div 1000) mod 60;
  MS := AInMS mod 1000;
  FIndex.Add(Format('timestamp: %.2d:%.2d:%.2d:%.3d, filepos: %s', [H, M, S, MS, LowerCase(IntToHex(FilePos, 9))]));
end;

// -----------------------------------------------------------------------------

procedure TVobSubWriter.Finish;
var
  L: TStringList;
begin
  L := TStringList.Create;
  try
    L.Add('# VobSub index file, v7 (do not modify this line!)');
    L.Add('#');
    L.Add('# Written by Tero Subtitler');
    L.Add('');
    L.Add(Format('size: %dx%d', [FWidth, FHeight]));
    L.Add('org: 0, 0');
    L.Add('scale: 100%, 100%');
    L.Add('alpha: 100%');
    L.Add('smooth: OFF');
    L.Add('fadein/out: 0, 0');
    L.Add('align: OFF at LEFT TOP');
    L.Add('time offset: 0');
    L.Add('forced subs: OFF');
    L.Add('palette: ' + VobSubPalette);
    L.Add('custom colors: OFF, tridx: 0000, colors: 000000, 000000, 000000, 000000');
    L.Add('');
    L.Add('langidx: 0');
    L.Add('');
    L.Add(Format('id: %s, index: 0', [FLanguage]));
    L.AddStrings(FIndex);
    L.WriteBOM := False;
    L.SaveToFile(FIdxName, TEncoding.ASCII);
  finally
    L.Free;
  end;
end;

// -----------------------------------------------------------------------------

end.
