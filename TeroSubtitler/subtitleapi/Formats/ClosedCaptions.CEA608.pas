{*
 *  URUWorks Subtitle API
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
 *  Copyright (C) 2001-2026 URUWorks, uruworks@gmail.com.
 *}

unit ClosedCaptions.CEA608;

// -----------------------------------------------------------------------------
// CEA-608 (line 21) closed captions: a decoder of the byte pairs (pop-on,
// roll-up and paint-on, the four channels) and an encoder of pop-on captions.
// The pairs are given with their parity bit, as in SCC and in the cc_data of
// CEA-708; one pair takes one frame (at 29.97).
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  SysUtils, Classes, ClosedCaptions;

const
  CC608DecodeColumns = 42;

type

  TCC608Mode = (cmNone, cmPopOn, cmPaintOn, cmRollUp, cmText);

  // 32 columns, and room for the files that write past the last one (a
  // decoder writes them over the last column; they are kept)
  TCC608Screen = array[0..CCMaxRows-1, 0..CC608DecodeColumns-1] of TCCCell;

  { TCC608Decoder }

  TCC608Decoder = class
  private
    FChannel    : Integer; // 1..4: CC1 and CC2 are in field 1, CC3 and CC4 in field 2
    FMem        : array[0..1] of TCC608Screen;
    FDisp       : Integer; // the memory on screen
    FMode       : TCC608Mode;
    FRow, FCol  : Integer;
    FItalic     : Boolean;
    FUnderline  : Boolean;
    FRollRows   : Integer;
    FDataChan   : Integer; // channel (1 or 2 of the field) of the last control code
    FLastC1     : Byte;
    FLastC2     : Byte;
    FLastCtrl   : Boolean; // the last pair was a control code (sent twice)
    FInXDS      : Boolean;
    FFrame      : Int64;
    FDirty      : Boolean;
    FGrow       : Boolean;
    FCaptions   : TCCCaptionCollector;
    // roll-up: each line is a caption, until the next one starts
    FLineStart  : Int64;
    FPending    : Boolean;
    FPendStart  : Int64;
    FPendText   : String;
    FPendTop    : Boolean;
    function Target: Integer;
    procedure ClearMem(const AMem: Integer);
    procedure ClearRow(const AMem, ARow: Integer);
    procedure WriteCell(const ACh: Word);
    procedure Backspace;
    procedure DoControl(const C1, C2: Byte);
    procedure DoPAC(const C1, C2: Byte);
    procedure DoMisc(const C2: Byte);
    procedure SetMode(const AMode: TCC608Mode);
    procedure CarriageReturn;
    procedure FinishRollUp;
    procedure Snapshot;
    function RowText(const AMem, ARow: Integer): String;
    function ScreenText(const AMem: Integer; out Top: Boolean): String;
  public
    constructor Create(const AChannel: Integer = 1);
    destructor Destroy; override;
    // a pair of bytes (with parity) of the field of the channel, at AFrame
    procedure AddPair(const AFrame: Int64; const B1, B2: Byte);
    procedure Finish(const AFrame: Int64);
    property Captions: TCCCaptionCollector read FCaptions;
  end;

  { Encoder }

  TCC608Unit = record
    Count : Integer;              // 1, or 2 for a control code (sent twice)
    Pairs : array[0..1] of Word;  // b1 shl 8 or b2, with parity
  end;

  TCC608Units = array of TCC608Unit;

  TCC608Pair = record
    Slot : Int64;
    Pair : Word;
  end;

  TCC608Pairs = array of TCC608Pair;

function CC608Parity(const B: Byte): Byte;
// the lines of a caption as shown by 608 (32 columns), the lines that don't
// fit are cut in the last space
function CC608Layout(const AText: String): TCCLines;
// the units that load a caption in the memory off screen (ENM, RCL, PACs and
// text); then EOC shows it
function CC608LoadUnits(const ALines: TCCLines; const ATop: Boolean; const AHAlign: Integer; const AChannel: Integer = 1): TCC608Units;
// all the pairs of the captions (times in slots of a pair), in order: each
// caption is loaded before its start to show it at its start (EOC) and is
// erased at its end (EDM) if the next one doesn't replace it
function CC608Schedule(const ACaptions: TCCCaptions; const AChannel: Integer = 1): TCC608Pairs;

// -----------------------------------------------------------------------------

implementation

const
  // basic characters that are not ASCII
  Basic608Codes : array[0..10] of Byte = ($27, $2A, $5C, $5E, $5F, $60, $7B, $7C, $7D, $7E, $7F);
  Basic608Chars : array[0..10] of Word = ($0027, $00E1, $00E9, $00ED, $00F3, $00FA, $00E7, $00F7, $00D1, $00F1, $2588);

  // 11h 30h..3Fh
  Special608 : array[0..15] of Word = (
    $00AE, $00B0, $00BD, $00BF, $2122, $00A2, $00A3, $266A,
    $00E0, $00A0, $00E8, $00E2, $00EA, $00EE, $00F4, $00FB);

  // 12h 20h..3Fh (Spanish, French, misc)
  Ext608A : array[0..31] of Word = (
    $00C1, $00C9, $00D3, $00DA, $00DC, $00FC, $2018, $00A1,
    $002A, $2019, $2014, $00A9, $2120, $2022, $201C, $201D,
    $00C0, $00C2, $00C7, $00C8, $00CA, $00CB, $00EB, $00CE,
    $00CF, $00EF, $00D4, $00D9, $00F9, $00DB, $00AB, $00BB);
  Ext608AFallback : array[0..31] of Char = (
    'A', 'E', 'O', 'U', 'U', 'u', '''', '!',
    '.', '''', '-', 'c', ' ', '.', '"', '"',
    'A', 'A', 'C', 'E', 'E', 'E', 'e', 'I',
    'I', 'i', 'O', 'U', 'u', 'U', '"', '"');

  // 13h 20h..3Fh (Portuguese, German, Danish)
  Ext608B : array[0..31] of Word = (
    $00C3, $00E3, $00CD, $00CC, $00EC, $00D2, $00F2, $00D5,
    $00F5, $007B, $007D, $005C, $005E, $005F, $007C, $007E,
    $00C4, $00E4, $00D6, $00F6, $00DF, $00A5, $00A4, $00A6,
    $00C5, $00E5, $00D8, $00F8, $250C, $2510, $2514, $2518);
  Ext608BFallback : array[0..31] of Char = (
    'A', 'a', 'I', 'I', 'i', 'O', 'o', 'O',
    'o', '(', ')', '/', ' ', '-', '!', '-',
    'A', 'a', 'O', 'o', 's', 'Y', ' ', '!',
    'A', 'a', 'O', 'o', '+', '+', '+', '+');

  // first byte and base of the second of the PAC of each row (channel 1)
  PACRow : array[0..14] of record B1, B2: Byte; end = (
    (B1: $11; B2: $40), (B1: $11; B2: $60), (B1: $12; B2: $40), (B1: $12; B2: $60),
    (B1: $15; B2: $40), (B1: $15; B2: $60), (B1: $16; B2: $40), (B1: $16; B2: $60),
    (B1: $17; B2: $40), (B1: $17; B2: $60), (B1: $10; B2: $40), (B1: $13; B2: $40),
    (B1: $13; B2: $60), (B1: $14; B2: $40), (B1: $14; B2: $60));

  // misc control codes (second byte, first 14h / 15h in field 2)
  ccRCL = $20;
  ccBS  = $21;
  ccDER = $24;
  ccRU2 = $25;
  ccRU4 = $27;
  ccRDC = $29;
  ccTR  = $2A;
  ccRTD = $2B;
  ccEDM = $2C;
  ccCR  = $2D;
  ccENM = $2E;
  ccEOC = $2F;

// -----------------------------------------------------------------------------

function CC608Parity(const B: Byte): Byte;
var
  i, n: Integer;
begin
  Result := B and $7F;
  n := 0;
  for i := 0 to 6 do
    if ((Result shr i) and 1) = 1 then Inc(n);
  if not Odd(n) then Result := Result or $80;
end;

// -----------------------------------------------------------------------------

function BasicToChar(const B: Byte): Word;
var
  i: Integer;
begin
  for i := 0 to High(Basic608Codes) do
    if Basic608Codes[i] = B then Exit(Basic608Chars[i]);
  Result := B;
end;

// -----------------------------------------------------------------------------

{ TCC608Decoder }

// -----------------------------------------------------------------------------

constructor TCC608Decoder.Create(const AChannel: Integer = 1);
begin
  FChannel  := AChannel;
  if (FChannel < 1) or (FChannel > 4) then FChannel := 1;
  FCaptions := TCCCaptionCollector.Create;
  ClearMem(0);
  ClearMem(1);
  FDisp     := 0;
  FMode     := cmNone;
  FRow      := CCMaxRows - 1;
  FCol      := 0;
  FRollRows := 2;
  FDataChan := 1;
  FLineStart := -1;
end;

// -----------------------------------------------------------------------------

destructor TCC608Decoder.Destroy;
begin
  FCaptions.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

function TCC608Decoder.Target: Integer;
begin
  // pop-on writes off screen, the rest on screen
  if FMode = cmPopOn then
    Result := 1 - FDisp
  else
    Result := FDisp;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.ClearMem(const AMem: Integer);
begin
  FillChar(FMem[AMem], SizeOf(TCC608Screen), 0);
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.ClearRow(const AMem, ARow: Integer);
begin
  FillChar(FMem[AMem][ARow], SizeOf(FMem[AMem][ARow]), 0);
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.WriteCell(const ACh: Word);
begin
  if FMode in [cmNone, cmText] then Exit;

  if FMode = cmRollUp then
  begin
    // the first character of a line: the previous line ends here
    if (FLineStart < 0) and (ACh <> 32) then
    begin
      FLineStart := FFrame;
      if FPending then
      begin
        FCaptions.Add(FPendStart, FFrame, FPendText, FPendTop);
        FPending := False;
      end;
    end;
  end
  else if Target = FDisp then
  begin
    FDirty := True;
    FGrow  := True;
  end;

  FMem[Target][FRow][FCol].Ch        := ACh;
  FMem[Target][FRow][FCol].Italic    := FItalic;
  FMem[Target][FRow][FCol].Underline := FUnderline;
  if FCol < CC608DecodeColumns - 1 then Inc(FCol);
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.Backspace;
begin
  if FMode in [cmNone, cmText] then Exit;
  if FCol > 0 then Dec(FCol);
  FMem[Target][FRow][FCol].Ch := 0;
  if (FMode <> cmRollUp) and (Target = FDisp) then
  begin
    FDirty := True;
    FGrow  := False;
  end;
end;

// -----------------------------------------------------------------------------

function TCC608Decoder.RowText(const AMem, ARow: Integer): String;
var
  Rows: TCCRows;
  c, f, l: Integer;
begin
  SetLength(Rows, 1);
  SetLength(Rows[0], CC608DecodeColumns);
  for c := 0 to CC608DecodeColumns-1 do Rows[0][c] := FMem[AMem][ARow][c];
  Result := CCRenderRows(Rows, f, l);
end;

// -----------------------------------------------------------------------------

function TCC608Decoder.ScreenText(const AMem: Integer; out Top: Boolean): String;
var
  Rows: TCCRows;
  r, c, f, l: Integer;
begin
  SetLength(Rows, CCMaxRows);
  for r := 0 to CCMaxRows-1 do
  begin
    SetLength(Rows[r], CC608DecodeColumns);
    for c := 0 to CC608DecodeColumns-1 do Rows[r][c] := FMem[AMem][r][c];
  end;
  Result := CCRenderRows(Rows, f, l);
  Top := (f >= 0) and (f + l < CCMaxRows - 1); // its middle in the top half
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.Snapshot;
var
  T: String;
  Top: Boolean;
begin
  if not FDirty then Exit;
  FDirty := False;
  T := ScreenText(FDisp, Top);
  if FMode = cmRollUp then
  begin
    // the lines of roll-up are captions of their own; only what was shown
    // before (pop-on, paint-on) ends here
    if T = '' then FCaptions.Close(FFrame);
  end
  else
    FCaptions.Update(FFrame, T, Top, FGrow and (FMode = cmPaintOn));
  FGrow := False;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.FinishRollUp;
var
  T: String;
begin
  T := RowText(FDisp, FRow);
  if FPending then
  begin
    if (T <> '') and (FLineStart >= 0) then
      FCaptions.Add(FPendStart, FLineStart, FPendText, FPendTop)
    else
      FCaptions.Add(FPendStart, FFrame, FPendText, FPendTop);
    FPending := False;
  end;
  if (T <> '') and (FLineStart >= 0) then
    FCaptions.Add(FLineStart, FFrame, T, FRow < CCMaxRows div 2);
  FLineStart := -1;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.CarriageReturn;
var
  T: String;
  r, Top: Integer;
begin
  T := RowText(FDisp, FRow);
  if T <> '' then
  begin
    if FPending then
      FCaptions.Add(FPendStart, FFrame, FPendText, FPendTop);
    FPending   := True;
    FPendText  := T;
    if FLineStart >= 0 then FPendStart := FLineStart else FPendStart := FFrame;
    FPendTop   := FRow < CCMaxRows div 2;
  end;
  FLineStart := -1;

  // the rows of the window go up one
  Top := FRow - FRollRows + 1;
  if Top < 0 then Top := 0;
  for r := 0 to CCMaxRows-1 do
    if (r < Top) or (r > FRow) then ClearRow(FDisp, r);
  for r := Top to FRow - 1 do
    FMem[FDisp][r] := FMem[FDisp][r+1];
  ClearRow(FDisp, FRow);
  FCol := 0;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.SetMode(const AMode: TCC608Mode);
begin
  if AMode = FMode then Exit;

  if FMode = cmRollUp then FinishRollUp;

  if AMode = cmRollUp then
  begin
    // from pop-on or paint-on: both memories are erased
    ClearMem(0);
    ClearMem(1);
    FDirty := True;
    FGrow  := False;
    FRow   := CCMaxRows - 1;
    FCol   := 0;
    FLineStart := -1;
  end;
  FMode := AMode;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.DoMisc(const C2: Byte);
begin
  case C2 of
    ccRCL : SetMode(cmPopOn);
    ccBS  : Backspace;
    ccDER : if not (FMode in [cmNone, cmText]) then
            begin
              FillChar(FMem[Target][FRow][FCol], (CC608DecodeColumns - FCol) * SizeOf(TCCCell), 0);
              if (FMode <> cmRollUp) and (Target = FDisp) then
              begin
                FDirty := True;
                FGrow  := False;
              end;
            end;
    ccRU2..ccRU4 :
            begin
              SetMode(cmRollUp);
              FRollRows := C2 - ccRU2 + 2;
            end;
    ccRDC : SetMode(cmPaintOn);
    ccTR, ccRTD : SetMode(cmText);
    ccEDM : begin
              if FMode = cmRollUp then FinishRollUp;
              ClearMem(FDisp);
              FDirty := True;
              FGrow  := False;
            end;
    ccCR  : if FMode = cmRollUp then CarriageReturn;
    ccENM : ClearMem(1 - FDisp);
    ccEOC : begin
              if FMode = cmRollUp then FinishRollUp;
              FDisp  := 1 - FDisp;
              FMode  := cmPopOn;
              FDirty := True;
              FGrow  := False;
            end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.DoPAC(const C1, C2: Byte);
var
  r, Row, a: Integer;
begin
  Row := -1;
  for r := 0 to High(PACRow) do
    if (PACRow[r].B1 = C1) and (PACRow[r].B2 = (C2 and $60)) then
    begin
      Row := r;
      Break;
    end;
  if Row < 0 then Exit;

  if (FMode = cmRollUp) and (Row <> FRow) then
  begin
    // the base row of roll-up moves, with the line being written
    FMem[FDisp][Row] := FMem[FDisp][FRow];
    ClearRow(FDisp, FRow);
  end;

  FRow := Row;
  a := C2 and $1F;
  FUnderline := (a and 1) = 1;
  if a < $10 then
  begin
    FItalic := (a shr 1) = 7;
    FCol    := 0;
  end
  else
  begin
    FItalic := False;
    FCol    := ((a - $10) shr 1) * 4;
  end;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.DoControl(const C1, C2: Byte);
begin
  // C1 of channel 1 (bit 3 off)
  if C2 >= $40 then
    DoPAC(C1, C2)
  else
    case C1 of
      $11 : if (C2 >= $20) and (C2 <= $2F) then
            begin
              // mid-row: the style of what follows, it takes a space
              FItalic    := C2 >= $2E;
              FUnderline := (C2 and 1) = 1;
              WriteCell(32);
            end
            else if (C2 >= $30) and (C2 <= $3F) then
            begin
              if C2 = $39 then
                WriteCell(32) // transparent space
              else
                WriteCell(Special608[C2 - $30]);
            end;
      $12, $13 :
            if (C2 >= $20) and (C2 <= $3F) then
            begin
              // the extended character replaces the basic one sent before it
              if FCol > 0 then Dec(FCol);
              if C1 = $12 then
                WriteCell(Ext608A[C2 - $20])
              else
                WriteCell(Ext608B[C2 - $20]);
            end;
      $14, $15 :
            if (C2 >= $20) and (C2 <= $2F) then DoMisc(C2);
      $17 : if (C2 >= $21) and (C2 <= $23) then
            begin
              // tab offset
              Inc(FCol, C2 - $20);
              if FCol > CC608DecodeColumns - 1 then FCol := CC608DecodeColumns - 1;
            end;
    end;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.AddPair(const AFrame: Int64; const B1, B2: Byte);
var
  C1, C2: Byte;
  Chan: Integer;
begin
  FFrame := AFrame;
  C1 := B1 and $7F;
  C2 := B2 and $7F;

  if (C1 = 0) and (C2 = 0) then
  begin
    Snapshot;
    Exit;
  end;

  if (C1 >= $10) and (C1 <= $1F) then
  begin
    FInXDS := False;
    // control codes are sent twice, the second one is skipped
    if FLastCtrl and (C1 = FLastC1) and (C2 = FLastC2) then
    begin
      FLastCtrl := False;
      Exit;
    end;
    FLastCtrl := True;
    FLastC1   := C1;
    FLastC2   := C2;

    if (C1 and $08) <> 0 then Chan := 2 else Chan := 1;
    FDataChan := Chan;
    if Chan = ((FChannel - 1) mod 2) + 1 then
      DoControl(C1 and $F7, C2);
  end
  else
  begin
    FLastCtrl := False;
    if C1 < $10 then
    begin
      // XDS (field 2): from 01h..0Eh to 0Fh, not captions
      if (C1 >= $01) and (C1 <= $0E) then FInXDS := True
      else if C1 = $0F then FInXDS := False;
      Exit;
    end;
    if FInXDS then Exit;
    if FDataChan <> ((FChannel - 1) mod 2) + 1 then Exit;

    WriteCell(BasicToChar(C1));
    if C2 >= $20 then WriteCell(BasicToChar(C2));
  end;

  Snapshot;
end;

// -----------------------------------------------------------------------------

procedure TCC608Decoder.Finish(const AFrame: Int64);
begin
  FFrame := AFrame;
  Snapshot;
  if FMode = cmRollUp then FinishRollUp;
  FCaptions.Close(AFrame);
end;

// -----------------------------------------------------------------------------

{ Encoder }

// -----------------------------------------------------------------------------

type
  TCharKind = (ckBasic, ckSpecial, ckExtA, ckExtB, ckNone);

// -----------------------------------------------------------------------------

function EncodeChar(const C: Word; out Code: Byte; out Fallback: Char): TCharKind;
var
  i: Integer;
begin
  Fallback := ' ';
  Code     := 0;
  if C = $2019 then
  begin
    // ’: the apostrophe of 608 (27h) shows it
    Code := $27;
    Exit(ckBasic);
  end;
  for i := 0 to High(Basic608Chars) do
    if Basic608Chars[i] = C then
    begin
      Code := Basic608Codes[i];
      Exit(ckBasic);
    end;
  if (C >= $20) and (C <= $7E) then
  begin
    // ASCII, but the codes that 608 uses for other characters
    Code := C;
    for i := 0 to High(Basic608Codes) do
      if Basic608Codes[i] = C then Code := 0;
    if Code <> 0 then Exit(ckBasic);
  end;
  for i := 0 to High(Special608) do
    if (Special608[i] = C) and (i <> 9) then
    begin
      Code := $30 + i;
      Exit(ckSpecial);
    end;
  for i := 0 to High(Ext608A) do
    if Ext608A[i] = C then
    begin
      Code := $20 + i;
      Fallback := Ext608AFallback[i];
      Exit(ckExtA);
    end;
  for i := 0 to High(Ext608B) do
    if Ext608B[i] = C then
    begin
      Code := $20 + i;
      Fallback := Ext608BFallback[i];
      Exit(ckExtB);
    end;
  Result := ckNone;
end;

// -----------------------------------------------------------------------------

type
  TCellKind = (clChar, clMidRow);

  TLayoutCell = record
    Kind      : TCellKind;
    Ch        : Word;
    Italic    : Boolean;
    Underline : Boolean;
  end;

  TLayoutCells = array of TLayoutCell;

// -----------------------------------------------------------------------------

// the cells of a line: the characters, and a mid-row code (that takes a
// column) where italics or underline change; it takes the place of a space
function LineCells(const L: TCCLine): TLayoutCells;
var
  k, n: Integer;
  CurI, CurU: Boolean;
  WantI, WantU: Boolean;

  procedure Add(const AKind: TCellKind; const ACh: Word; const AI, AU: Boolean);
  begin
    SetLength(Result, n + 1);
    Result[n].Kind      := AKind;
    Result[n].Ch        := ACh;
    Result[n].Italic    := AI;
    Result[n].Underline := AU;
    Inc(n);
  end;

begin
  n := 0;
  SetLength(Result, 0);
  if Length(L) = 0 then Exit;

  // the PAC gives the underline, the italics need a mid-row code
  CurI := False;
  CurU := L[0].Underline;
  if L[0].Italic then
  begin
    Add(clMidRow, 32, True, L[0].Underline);
    CurI := True;
  end;

  for k := 0 to High(L) do
  begin
    if L[k].Ch = 32 then
    begin
      // the style changes in the space: the mid-row code takes its place.
      // The style of the next word (a change inside a word waits for the
      // next space: the code would add a space in the middle of it)
      WantI := CurI;
      WantU := CurU;
      if (k < High(L)) and (L[k+1].Ch <> 32) then
      begin
        WantI := L[k+1].Italic;
        WantU := L[k+1].Underline;
      end;
      if (WantI <> CurI) or (WantU <> CurU) then
      begin
        Add(clMidRow, 32, WantI, WantU);
        CurI := WantI;
        CurU := WantU;
      end
      else
        Add(clChar, 32, CurI, CurU);
    end
    else
      Add(clChar, L[k].Ch, CurI, CurU);
  end;
end;

// -----------------------------------------------------------------------------

function CC608Layout(const AText: String): TCCLines;
var
  Lines: TCCLines;
  W, i: Integer;
  Fits: Boolean;
begin
  Lines := CCParseText(AText);
  W := CCMaxColumns;
  repeat
    Result := CCWrapLines(Lines, W);
    Fits := True;
    for i := 0 to High(Result) do
      if Length(LineCells(Result[i])) > CCMaxColumns then
      begin
        Fits := False;
        Break;
      end;
    Dec(W);
  until Fits or (W < 16);
  if Length(Result) > CCMaxRows then SetLength(Result, CCMaxRows);
end;

// -----------------------------------------------------------------------------

function CC608LoadUnits(const ALines: TCCLines; const ATop: Boolean; const AHAlign: Integer; const AChannel: Integer = 1): TCC608Units;
var
  n: Integer;
  ChanBit, MiscB1: Byte;
  Pending: Integer; // basic character waiting for its pair, -1 none
  i, k, Row, Col, Indent, Tab: Integer;
  Cells: TLayoutCells;
  Kind: TCharKind;
  Code: Byte;
  Fallback: Char;
  B2: Byte;

  procedure AddUnit(const B1, B2: Byte; const Twice: Boolean);
  var
    P: Word;
  begin
    P := (CC608Parity(B1) shl 8) or CC608Parity(B2);
    SetLength(Result, n + 1);
    Result[n].Pairs[0] := P;
    Result[n].Pairs[1] := P;
    if Twice then Result[n].Count := 2 else Result[n].Count := 1;
    Inc(n);
  end;

  procedure Control(const B1, B2: Byte);
  begin
    AddUnit(B1 or ChanBit, B2, True);
  end;

  procedure Flush;
  begin
    if Pending >= 0 then
    begin
      AddUnit(Pending, 0, False);
      Pending := -1;
    end;
  end;

  procedure Basic(const B: Byte);
  begin
    if Pending >= 0 then
    begin
      AddUnit(Pending, B, False);
      Pending := -1;
    end
    else
      Pending := B;
  end;

begin
  n := 0;
  SetLength(Result, 0);
  // CC2 and CC4: bit 3 of the first byte
  if (AChannel = 2) or (AChannel = 4) then ChanBit := $08 else ChanBit := 0;
  if AChannel >= 3 then MiscB1 := $15 else MiscB1 := $14;
  Pending := -1;

  Control(MiscB1, ccENM);
  Control(MiscB1, ccRCL);

  for i := 0 to High(ALines) do
  begin
    Cells := LineCells(ALines[i]);
    if Length(Cells) = 0 then Continue;

    if ATop then
      Row := i
    else
      Row := CCMaxRows - Length(ALines) + i;
    if Row < 0 then Row := 0;
    if Row > CCMaxRows - 1 then Row := CCMaxRows - 1;

    case AHAlign of
      1 : Col := 0;
      2 : Col := CCMaxColumns - Length(Cells);
    else
      Col := (CCMaxColumns - Length(Cells)) div 2;
    end;
    if Col < 0 then Col := 0;

    Indent := (Col div 4) * 4;
    Tab    := Col - Indent;
    if Indent = 0 then
      B2 := PACRow[Row].B2 // white, column 0
    else
      B2 := PACRow[Row].B2 or $10 or ((Indent div 4) shl 1);
    if (Cells[0].Kind = clChar) and Cells[0].Underline then B2 := B2 or 1;
    Control(PACRow[Row].B1, B2);
    if Tab > 0 then Control($17, $20 + Tab);

    for k := 0 to High(Cells) do
      if Cells[k].Kind = clMidRow then
      begin
        Flush;
        if Cells[k].Italic then
          B2 := $2E
        else
          B2 := $20;
        if Cells[k].Underline then B2 := B2 or 1;
        Control($11, B2);
      end
      else
      begin
        Kind := EncodeChar(Cells[k].Ch, Code, Fallback);
        case Kind of
          ckBasic   : Basic(Code);
          ckSpecial : begin
                        Flush;
                        Control($11, Code);
                      end;
          ckExtA,
          ckExtB    : begin
                        // the basic one is shown by the decoders without the
                        // extended characters, the others replace it
                        Basic(Ord(Fallback));
                        Flush;
                        if Kind = ckExtA then Control($12, Code) else Control($13, Code);
                      end;
        else
          Basic(Ord('?'));
        end;
      end;
    Flush;
  end;
end;

// -----------------------------------------------------------------------------

function CC608Schedule(const ACaptions: TCCCaptions; const AChannel: Integer = 1): TCC608Pairs;
var
  n, i, u, Len: Integer;
  NextFree, Slot, PrevEnd, Start: Int64;
  NeedEDM, HasPrev: Boolean;
  Units: TCC608Units;
  MiscB1, ChanBit: Byte;
  EDM, EOC: Word;

  procedure Emit(const ASlot: Int64; const APair: Word);
  begin
    if n = Length(Result) then SetLength(Result, n * 2 + 256);
    Result[n].Slot := ASlot;
    Result[n].Pair := APair;
    Inc(n);
  end;

  procedure EmitTwice(var ASlot: Int64; const APair: Word);
  begin
    Emit(ASlot, APair);
    Emit(ASlot + 1, APair);
    Inc(ASlot, 2);
  end;

  procedure EmitUnit(var ASlot: Int64; const AUnit: TCC608Unit);
  var
    j: Integer;
  begin
    for j := 0 to AUnit.Count - 1 do
    begin
      Emit(ASlot, AUnit.Pairs[j]);
      Inc(ASlot);
    end;
  end;

begin
  n := 0;
  SetLength(Result, 0);
  if (AChannel = 2) or (AChannel = 4) then ChanBit := $08 else ChanBit := 0;
  if AChannel >= 3 then MiscB1 := $15 else MiscB1 := $14;
  EDM := (CC608Parity(MiscB1 or ChanBit) shl 8) or CC608Parity(ccEDM);
  EOC := (CC608Parity(MiscB1 or ChanBit) shl 8) or CC608Parity(ccEOC);

  NextFree := 0;
  PrevEnd  := 0;
  HasPrev  := False;

  for i := 0 to High(ACaptions) do
  begin
    if ACaptions[i].EndFrame <= ACaptions[i].StartFrame then Continue;
    Units := CC608LoadUnits(CC608Layout(ACaptions[i].Text), ACaptions[i].Top, ACaptions[i].HAlign, AChannel);
    if Length(Units) <= 2 then Continue; // no text

    Len := 0;
    for u := 0 to High(Units) do Inc(Len, Units[u].Count);

    Start := ACaptions[i].StartFrame;
    // the previous one is erased at its end if this one doesn't replace it
    NeedEDM := HasPrev and (PrevEnd < Start);
    if NeedEDM and (PrevEnd + 2 <= Start - Len) then
    begin
      Slot := PrevEnd;
      if Slot < NextFree then Slot := NextFree;
      EmitTwice(Slot, EDM);
      NextFree := Slot;
      NeedEDM  := False;
    end;

    // EOC at the start; with the erase of the previous one in between (and a
    // slot more, to put it at the end of the previous one between two units)
    Slot := Start - Len;
    if NeedEDM then Dec(Slot, 3);
    if Slot < NextFree then Slot := NextFree;

    for u := 0 to High(Units) do
    begin
      if NeedEDM and (Slot + Units[u].Count > PrevEnd) then
      begin
        if Slot < PrevEnd then Slot := PrevEnd; // nothing is sent until then
        EmitTwice(Slot, EDM);
        NeedEDM := False;
      end;
      EmitUnit(Slot, Units[u]);
    end;
    if NeedEDM then
    begin
      if Slot < PrevEnd then Slot := PrevEnd;
      EmitTwice(Slot, EDM);
    end;
    if Slot < Start then Slot := Start;
    EmitTwice(Slot, EOC);
    NextFree := Slot;

    // shown from the EOC (Slot - 2), late if the previous ones didn't leave room
    PrevEnd := ACaptions[i].EndFrame;
    if PrevEnd <= Slot - 2 then PrevEnd := Slot - 1;
    HasPrev := True;
  end;

  if HasPrev then
  begin
    Slot := PrevEnd;
    if Slot < NextFree then Slot := NextFree;
    EmitTwice(Slot, EDM);
  end;

  SetLength(Result, n);
end;

// -----------------------------------------------------------------------------

end.
