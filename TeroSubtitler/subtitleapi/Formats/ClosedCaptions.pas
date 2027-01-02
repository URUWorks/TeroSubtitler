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
 *  Copyright (C) 2001-2027 URUWorks, uruworks@gmail.com.
 *}

unit ClosedCaptions;

// -----------------------------------------------------------------------------
// What CEA-608 and CEA-708 (closed captions) share: frame rates and timecodes,
// the captions found on screen, the text of a cell grid with its italics and
// underline, and the text of an entry split in lines of a caption.
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  SysUtils, Classes;

const
  CCMaxRows    = 15; // rows of the 608 screen (and the most a 708 window has)
  CCMaxColumns = 32; // columns of a 608 row

type

  { TCCRate }

  // frame rate as a fraction (29.97 = 30000/1001) and the labels it uses
  TCCRate = record
    Num, Den  : Integer;
    Nominal   : Integer; // frames per second of the labels (30 at 29.97)
    DropFrame : Boolean; // drop frame labels (only for 29.97 and 59.94)
  end;

  { TCCCell }

  TCCCell = record
    Ch        : Word; // UTF-16 code, 0 = empty
    Italic    : Boolean;
    Underline : Boolean;
  end;

  TCCRow  = array of TCCCell;
  TCCRows = array of TCCRow;

  { TCCCaption }

  TCCCaption = record
    StartFrame : Int64;
    EndFrame   : Int64;
    Text       : String;  // with the tags of Tero ({\i1}, {\u1})
    Top        : Boolean; // shown in the top half of the screen
    HAlign     : Integer; // 0 center, 1 left, 2 right
  end;

  TCCCaptions = array of TCCCaption;

  { TCCChar / TCCLine: the text of an entry, by characters with their style }

  TCCChar = record
    Ch        : Word;
    Italic    : Boolean;
    Underline : Boolean;
  end;

  TCCLine  = array of TCCChar;
  TCCLines = array of TCCLine;

  { TCCCaptionCollector }

  // the captions of a decoder: each change of what is on screen closes the
  // caption shown and opens the new one
  TCCCaptionCollector = class
  private
    FCaptions  : TCCCaptions;
    FCount     : Integer;
    FOpen      : Boolean;
    FOpenStart : Int64;
    FOpenText  : String;
    FOpenPlain : String;
    FOpenTop   : Boolean;
    function GetCaption(const Index: Integer): TCCCaption;
  public
    procedure Add(const AStart, AEnd: Int64; const AText: String; const ATop: Boolean);
    // what is on screen from AFrame. AGrow: text was only written on screen
    // (paint-on, nothing erased): it's the same caption, still being written
    procedure Update(const AFrame: Int64; const AText: String; const ATop, AGrow: Boolean);
    procedure Close(const AFrame: Int64);
    procedure Clear;
    property Count: Integer read FCount;
    property Captions[Index: Integer]: TCCCaption read GetCaption; default;
    property IsOpen: Boolean read FOpen;
  end;

{ Frame rates and timecodes }

function CCRateFromFPS(const FPS: Double; const DropFrame: Boolean = False): TCCRate;
function CCRate(const ANum, ADen, ANominal: Integer; const DropFrame: Boolean = False): TCCRate;
function CCRateToFPS(const R: TCCRate): Double;
function CCFrameToMS(const Frame: Int64; const R: TCCRate): Integer;
function CCMSToFrame(const MS: Int64; const R: TCCRate): Int64;
function CCFrameToLabel(const Frame: Int64; const R: TCCRate): String;
// 'hh:mm:ss:ff' (also ';', '.' or ',' before the frames), in the labels of R
function CCLabelToFrame(const S: String; const R: TCCRate; out Frame: Int64): Boolean;
function CCIsLabel(const S: String): Boolean;

{ Text }

function CCUTF16ToUTF8(const Ch: Word): String;
function CCRenderRows(const Rows: TCCRows; out FirstRow, LastRow: Integer): String;
function CCPlainText(const S: String): String;
// the text of an entry in lines of at most AWidth characters, tags out
// (italic and underline are kept by character)
function CCParseText(const AText: String): TCCLines;
function CCWrapLines(const ALines: TCCLines; const AWidth: Integer): TCCLines;

{ Bytes }

function CCHexToBytes(const S: String; out Bytes: TBytes): Boolean;
function CCBytesToHex(const Bytes: TBytes): String;

// -----------------------------------------------------------------------------

implementation

// -----------------------------------------------------------------------------

{ Frame rates and timecodes }

// -----------------------------------------------------------------------------

function CCRate(const ANum, ADen, ANominal: Integer; const DropFrame: Boolean = False): TCCRate;
begin
  Result.Num       := ANum;
  Result.Den       := ADen;
  Result.Nominal   := ANominal;
  Result.DropFrame := DropFrame and (ADen = 1001) and (ANominal mod 30 = 0);
end;

// -----------------------------------------------------------------------------

function CCRateFromFPS(const FPS: Double; const DropFrame: Boolean = False): TCCRate;
begin
  if Abs(FPS - 23.976) < 0.01 then
    Result := CCRate(24000, 1001, 24)
  else if Abs(FPS - 29.97) < 0.01 then
    Result := CCRate(30000, 1001, 30, DropFrame)
  else if Abs(FPS - 59.94) < 0.01 then
    Result := CCRate(60000, 1001, 60, DropFrame)
  else if (FPS > 0) and (Abs(FPS - Round(FPS)) < 0.001) then
    Result := CCRate(Round(FPS), 1, Round(FPS))
  else if FPS > 0 then
    Result := CCRate(Round(FPS * 1000), 1000, Round(FPS))
  else
    Result := CCRate(30000, 1001, 30, DropFrame);
end;

// -----------------------------------------------------------------------------

function CCRateToFPS(const R: TCCRate): Double;
begin
  Result := R.Num / R.Den;
end;

// -----------------------------------------------------------------------------

function CCFrameToMS(const Frame: Int64; const R: TCCRate): Integer;
begin
  // rounded: frame * 1000 * den / num
  if Frame <= 0 then Exit(0);
  Result := (Frame * 1000 * R.Den * 2 + R.Num) div (Int64(R.Num) * 2);
end;

// -----------------------------------------------------------------------------

function CCMSToFrame(const MS: Int64; const R: TCCRate): Int64;
begin
  if MS <= 0 then Exit(0);
  Result := (MS * R.Num * 2 + Int64(1000) * R.Den) div (Int64(2000) * R.Den);
end;

// -----------------------------------------------------------------------------

function CCFrameToLabel(const Frame: Int64; const R: TCCRate): String;
var
  n, d, m, Drop, Per10, PerMin : Int64;
  Sep : Char;
begin
  n := Frame;
  if n < 0 then n := 0;
  Sep := ':';
  if R.DropFrame then
  begin
    // the labels ;00 and ;01 (;00 to ;03 at 59.94) of each minute but every
    // tenth don't exist
    Drop   := R.Nominal div 15;
    Per10  := Int64(R.Nominal) * 600 - Drop * 9;
    PerMin := Int64(R.Nominal) * 60 - Drop;
    d := n div Per10;
    m := n mod Per10;
    if m > Drop then
      n := n + Drop * 9 * d + Drop * ((m - Drop) div PerMin)
    else
      n := n + Drop * 9 * d;
    Sep := ';';
  end;

  Result := Format('%.2d:%.2d:%.2d%s%.2d', [n div (Int64(R.Nominal) * 3600),
    (n div (Int64(R.Nominal) * 60)) mod 60, (n div R.Nominal) mod 60, Sep,
    n mod R.Nominal]);
end;

// -----------------------------------------------------------------------------

function CCIsLabel(const S: String): Boolean;
var
  i: Integer;
begin
  Result := False;
  if Length(S) < 11 then Exit;
  for i := 1 to 11 do
    case i of
      3, 6 : if S[i] <> ':' then Exit;
      9    : if not (S[i] in [':', ';', '.', ',']) then Exit;
    else
      if not (S[i] in ['0'..'9']) then Exit;
    end;
  Result := True;
end;

// -----------------------------------------------------------------------------

function CCLabelToFrame(const S: String; const R: TCCRate; out Frame: Int64): Boolean;
var
  h, m, sec, f, Drop, TotalMin: Int64;
begin
  Frame  := 0;
  Result := CCIsLabel(S);
  if not Result then Exit;

  h   := StrToInt(Copy(S, 1, 2));
  m   := StrToInt(Copy(S, 4, 2));
  sec := StrToInt(Copy(S, 7, 2));
  f   := StrToInt(Copy(S, 10, 2));

  Frame := ((h * 3600) + (m * 60) + sec) * R.Nominal + f;
  if R.DropFrame then
  begin
    Drop     := R.Nominal div 15;
    TotalMin := h * 60 + m;
    Frame    := Frame - Drop * (TotalMin - TotalMin div 10);
  end;
end;

// -----------------------------------------------------------------------------

{ Text }

// -----------------------------------------------------------------------------

function CCUTF16ToUTF8(const Ch: Word): String;
var
  W: UnicodeString;
begin
  if Ch < $80 then
    Result := Chr(Ch)
  else
  begin
    W := WideChar(Ch);
    Result := UTF8Encode(W);
  end;
end;

// -----------------------------------------------------------------------------

function IsBlankCell(const C: TCCCell): Boolean; inline;
begin
  Result := (C.Ch = 0) or (C.Ch = 32) or (C.Ch = $A0);
end;

// -----------------------------------------------------------------------------

function CCRenderRows(const Rows: TCCRows; out FirstRow, LastRow: Integer): String;
var
  r, c, CFirst, CLast : Integer;
  Pending    : String;
  CurI, CurU : Boolean;
  First      : Boolean;
begin
  Result   := '';
  Pending  := '';
  CurI     := False;
  CurU     := False;
  First    := True;
  FirstRow := -1;
  LastRow  := -1;

  for r := 0 to High(Rows) do
  begin
    CFirst := -1;
    CLast  := -1;
    for c := 0 to High(Rows[r]) do
      if not IsBlankCell(Rows[r][c]) then
      begin
        if CFirst < 0 then CFirst := c;
        CLast := c;
      end;
    if CFirst < 0 then Continue;

    if FirstRow < 0 then FirstRow := r;
    LastRow := r;
    if not First then Pending := Pending + sLineBreak;
    First := False;

    for c := CFirst to CLast do
      if IsBlankCell(Rows[r][c]) then
        Pending := Pending + ' '
      else
      begin
        // a tag closes before the spaces and opens after them
        if CurU and not Rows[r][c].Underline then
        begin
          Result := Result + '{\u0}';
          CurU := False;
        end;
        if CurI and not Rows[r][c].Italic then
        begin
          Result := Result + '{\i0}';
          CurI := False;
        end;
        Result  := Result + Pending;
        Pending := '';
        if not CurI and Rows[r][c].Italic then
        begin
          Result := Result + '{\i1}';
          CurI := True;
        end;
        if not CurU and Rows[r][c].Underline then
        begin
          Result := Result + '{\u1}';
          CurU := True;
        end;
        Result := Result + CCUTF16ToUTF8(Rows[r][c].Ch);
      end;
  end;

  if CurU then Result := Result + '{\u0}';
  if CurI then Result := Result + '{\i0}';
end;

// -----------------------------------------------------------------------------

function CCPlainText(const S: String): String;
var
  i: Integer;
  InTag: Boolean;
begin
  Result := '';
  InTag  := False;
  i := 1;
  while i <= Length(S) do
  begin
    if not InTag and (S[i] = '{') and (i < Length(S)) and (S[i+1] = '\') then
      InTag := True
    else if InTag then
    begin
      if S[i] = '}' then InTag := False;
    end
    else
      Result := Result + S[i];
    Inc(i);
  end;
end;

// -----------------------------------------------------------------------------

function CCParseText(const AText: String): TCCLines;
var
  W     : UnicodeString;
  i, j  : Integer;
  Tag   : String;
  I1, U1: Boolean;
  Line  : TCCLine;

  procedure AddChar(const C: Word);
  begin
    SetLength(Line, Length(Line) + 1);
    Line[High(Line)].Ch        := C;
    Line[High(Line)].Italic    := I1;
    Line[High(Line)].Underline := U1;
  end;

  procedure EndLine;
  var
    a, b, k: Integer;
    T: TCCLine;
  begin
    // without the spaces of the ends; empty lines out
    a := 0;
    b := High(Line);
    while (a <= b) and (Line[a].Ch = 32) do Inc(a);
    while (b >= a) and (Line[b].Ch = 32) do Dec(b);
    if a <= b then
    begin
      SetLength(T, b - a + 1);
      for k := a to b do T[k - a] := Line[k];
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := T;
    end;
    SetLength(Line, 0);
  end;

begin
  SetLength(Result, 0);
  SetLength(Line, 0);
  W  := UTF8Decode(AText);
  I1 := False;
  U1 := False;
  i  := 1;
  while i <= Length(W) do
  begin
    if (W[i] = '{') and (i < Length(W)) and (W[i+1] = '\') then
    begin
      j := i + 2;
      while (j <= Length(W)) and (W[j] <> '}') do Inc(j);
      if j <= Length(W) then
      begin
        Tag := LowerCase(UTF8Encode(Copy(W, i + 2, j - i - 2)));
        if Tag = 'i1' then I1 := True
        else if Tag = 'i0' then I1 := False
        else if Tag = 'u1' then U1 := True
        else if Tag = 'u0' then U1 := False;
        i := j + 1;
        Continue;
      end;
    end;

    case Ord(W[i]) of
      13 : begin
             EndLine;
             if (i < Length(W)) and (W[i+1] = #10) then Inc(i);
           end;
      10 : EndLine;
      9, $A0, $2002..$200A : AddChar(32);
      $2026 : begin // ...
                AddChar(Ord('.'));
                AddChar(Ord('.'));
                AddChar(Ord('.'));
              end;
      $2010..$2013 : AddChar(Ord('-'));
      $D800..$DFFF : ; // outside the BMP: no closed caption has it
      0..8, 11, 12, 14..31 : ;
    else
      AddChar(Ord(W[i]));
    end;
    Inc(i);
  end;
  EndLine;
end;

// -----------------------------------------------------------------------------

function CCWrapLines(const ALines: TCCLines; const AWidth: Integer): TCCLines;
var
  i, k, Cut, Start, Last : Integer;
  Part : TCCLine;
  L    : TCCLine;

  procedure AddPart(const AFrom, ATo: Integer);
  var
    a, b, n: Integer;
  begin
    a := AFrom;
    b := ATo;
    while (a <= b) and (L[a].Ch = 32) do Inc(a);
    while (b >= a) and (L[b].Ch = 32) do Dec(b);
    if a > b then Exit;
    SetLength(Part, b - a + 1);
    for n := a to b do Part[n - a] := L[n];
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Part;
  end;

begin
  SetLength(Result, 0);
  for i := 0 to High(ALines) do
  begin
    L := ALines[i];
    Start := 0;
    Last  := High(L);
    while Last - Start + 1 > AWidth do
    begin
      // the last space that leaves the part in the width
      Cut := -1;
      for k := Start + AWidth downto Start + 1 do
        if L[k].Ch = 32 then
        begin
          Cut := k;
          Break;
        end;
      if Cut < 0 then
      begin
        AddPart(Start, Start + AWidth - 1);
        Start := Start + AWidth;
      end
      else
      begin
        AddPart(Start, Cut - 1);
        Start := Cut + 1;
      end;
      while (Start <= Last) and (L[Start].Ch = 32) do Inc(Start);
    end;
    if Start <= Last then AddPart(Start, Last);
  end;
end;

// -----------------------------------------------------------------------------

{ Bytes }

// -----------------------------------------------------------------------------

function HexValue(const C: Char): Integer; inline;
begin
  case C of
    '0'..'9' : Result := Ord(C) - Ord('0');
    'A'..'F' : Result := Ord(C) - Ord('A') + 10;
    'a'..'f' : Result := Ord(C) - Ord('a') + 10;
  else
    Result := -1;
  end;
end;

// -----------------------------------------------------------------------------

function CCHexToBytes(const S: String; out Bytes: TBytes): Boolean;
var
  i, n, a, b: Integer;
begin
  SetLength(Bytes, Length(S) div 2);
  n := 0;
  i := 1;
  Result := True;
  while i <= Length(S) do
  begin
    if S[i] in [' ', #9] then
    begin
      Inc(i);
      Continue;
    end;
    if i = Length(S) then Exit(False);
    a := HexValue(S[i]);
    b := HexValue(S[i+1]);
    if (a < 0) or (b < 0) then Exit(False);
    Bytes[n] := (a shl 4) or b;
    Inc(n);
    Inc(i, 2);
  end;
  SetLength(Bytes, n);
end;

// -----------------------------------------------------------------------------

function CCBytesToHex(const Bytes: TBytes): String;
const
  Digits: array[0..15] of Char = '0123456789ABCDEF';
var
  i: Integer;
begin
  SetLength(Result, Length(Bytes) * 2);
  for i := 0 to High(Bytes) do
  begin
    Result[i*2+1] := Digits[Bytes[i] shr 4];
    Result[i*2+2] := Digits[Bytes[i] and $0F];
  end;
end;

// -----------------------------------------------------------------------------

{ TCCCaptionCollector }

// -----------------------------------------------------------------------------

function TCCCaptionCollector.GetCaption(const Index: Integer): TCCCaption;
begin
  Result := FCaptions[Index];
end;

// -----------------------------------------------------------------------------

procedure TCCCaptionCollector.Add(const AStart, AEnd: Int64; const AText: String; const ATop: Boolean);
begin
  if Trim(CCPlainText(AText)) = '' then Exit;
  if FCount = Length(FCaptions) then
    SetLength(FCaptions, FCount * 2 + 16);
  FCaptions[FCount].StartFrame := AStart;
  if AEnd > AStart then
    FCaptions[FCount].EndFrame := AEnd
  else
    FCaptions[FCount].EndFrame := AStart + 1;
  FCaptions[FCount].Text   := AText;
  FCaptions[FCount].Top    := ATop;
  FCaptions[FCount].HAlign := 0;
  Inc(FCount);
end;

// -----------------------------------------------------------------------------

procedure TCCCaptionCollector.Update(const AFrame: Int64; const AText: String; const ATop, AGrow: Boolean);
var
  Plain: String;
begin
  Plain := CCPlainText(AText);
  if FOpen then
  begin
    if AText = FOpenText then Exit;
    if AGrow and (Trim(Plain) <> '') then
    begin
      FOpenText  := AText;
      FOpenPlain := Plain;
      Exit;
    end;
    Close(AFrame);
  end;

  if Trim(Plain) <> '' then
  begin
    FOpen      := True;
    FOpenStart := AFrame;
    FOpenText  := AText;
    FOpenPlain := Plain;
    FOpenTop   := ATop;
  end;
end;

// -----------------------------------------------------------------------------

procedure TCCCaptionCollector.Close(const AFrame: Int64);
begin
  if not FOpen then Exit;
  FOpen := False;
  Add(FOpenStart, AFrame, FOpenText, FOpenTop);
end;

// -----------------------------------------------------------------------------

procedure TCCCaptionCollector.Clear;
begin
  SetLength(FCaptions, 0);
  FCount := 0;
  FOpen  := False;
end;

// -----------------------------------------------------------------------------

end.
