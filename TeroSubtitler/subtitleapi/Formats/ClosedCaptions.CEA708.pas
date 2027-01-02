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

unit ClosedCaptions.CEA708;

// -----------------------------------------------------------------------------
// CEA-708 (DTVCC) closed captions: a decoder of the windows of one service
// and an encoder of pop-on captions in two windows that take turns (each
// caption is loaded hidden before its start, shown at its start and deleted
// at its end). The bytes are those of the service blocks; the DTVCC packets
// and the cc_data that carry them are made by the container (MCC).
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  SysUtils, Classes, ClosedCaptions;

const
  CC708MaxBlock = 31; // bytes of a service block

type

  { TCC708Decoder }

  TCC708Window = record
    Defined   : Boolean;
    Visible   : Boolean;
    RelPos    : Boolean;
    AnchorV   : Integer;
    AnchorH   : Integer;
    Rows      : Integer;
    Cols      : Integer;
    PenRow    : Integer;
    PenCol    : Integer;
    Italic    : Boolean;
    Underline : Boolean;
    Text      : TCCRows;
  end;

  TCC708Decoder = class
  private
    FService  : Integer;
    FWindows  : array[0..7] of TCC708Window;
    FCur      : Integer;
    FPacket   : TBytes;
    FPacketSize : Integer;
    FPacketOn : Boolean;
    FDirty    : Boolean;
    FGrow     : Boolean;
    FCaptions : TCCCaptionCollector;
    FHasData  : Boolean;
    procedure ProcessPacket;
    procedure ProcessService(const Data: TBytes; const AFrom, ACount: Integer);
    procedure WriteChar(const Ch: Word);
    procedure ChangedWindow(const W: Integer; const AGrow: Boolean);
    procedure ClearWindow(const W: Integer);
    procedure DeleteWindow(const W: Integer);
  public
    constructor Create(const AService: Integer = 1);
    destructor Destroy; override;
    // a cc_data of type 2 (DTVCC data) or 3 (start of a DTVCC packet)
    procedure AddData(const AType: Integer; const B1, B2: Byte);
    // what is on screen at the end of a frame
    procedure EndFrame(const AFrame: Int64);
    procedure Finish(const AFrame: Int64);
    property Captions: TCCCaptionCollector read FCaptions;
    // the service had commands or text
    property HasData: Boolean read FHasData;
  end;

  { Encoder }

  TCC708Block = record
    Frame : Int64;
    Data  : TBytes; // commands of the service, at most ACapacity bytes
  end;

  TCC708Blocks = array of TCC708Block;

// the commands of the captions by frame, ACapacity bytes per frame at most
// (31 is the most of one service block)
function CC708Schedule(const ACaptions: TCCCaptions; const ACapacity: Integer = CC708MaxBlock): TCC708Blocks;

// -----------------------------------------------------------------------------

implementation

const
  // EXT1 + G2
  G2Codes : array[0..25] of Byte = (
    $20, $21, $25, $2A, $2C, $30, $31, $32, $33, $34, $35, $39, $3A,
    $3C, $3D, $3F, $76, $77, $78, $79, $7A, $7B, $7C, $7D, $7E, $7F);
  G2Chars : array[0..25] of Word = (
    $0020, $00A0, $2026, $0160, $0152, $2588, $2018, $2019, $201C, $201D, $2022, $2122, $0161,
    $0153, $2120, $0178, $215B, $215C, $215D, $215E, $2502, $2510, $2514, $2500, $2518, $250C);

  cmdETX = $03;
  cmdBS  = $08;
  cmdFF  = $0C;
  cmdCR  = $0D;
  cmdHCR = $0E;
  cmdEXT1 = $10;
  cmdP16 = $18;
  cmdCW0 = $80;
  cmdCLW = $88;
  cmdDSW = $89;
  cmdHDW = $8A;
  cmdTGW = $8B;
  cmdDLW = $8C;
  cmdDLY = $8D;
  cmdDLC = $8E;
  cmdRST = $8F;
  cmdSPA = $90;
  cmdSPC = $91;
  cmdSPL = $92;
  cmdSWA = $97;
  cmdDF0 = $98;

// -----------------------------------------------------------------------------

{ TCC708Decoder }

// -----------------------------------------------------------------------------

constructor TCC708Decoder.Create(const AService: Integer = 1);
begin
  FService  := AService;
  FCur      := -1;
  FCaptions := TCCCaptionCollector.Create;
end;

// -----------------------------------------------------------------------------

destructor TCC708Decoder.Destroy;
begin
  FCaptions.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.ChangedWindow(const W: Integer; const AGrow: Boolean);
begin
  if (W < 0) or not FWindows[W].Visible then Exit;
  FDirty := True;
  if not AGrow then FGrow := False;
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.ClearWindow(const W: Integer);
begin
  SetLength(FWindows[W].Text, 0);
  SetLength(FWindows[W].Text, CCMaxRows);
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.DeleteWindow(const W: Integer);
begin
  if FWindows[W].Visible then ChangedWindow(W, False);
  FWindows[W].Defined := False;
  FWindows[W].Visible := False;
  ClearWindow(W);
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.WriteChar(const Ch: Word);
var
  R, C, k: Integer;
begin
  if (FCur < 0) or not FWindows[FCur].Defined then Exit;
  FHasData := True;
  with FWindows[FCur] do
  begin
    R := PenRow;
    C := PenCol;
    if R > CCMaxRows - 1 then R := CCMaxRows - 1;
    if C > 63 then C := 63;
    if Length(Text) < CCMaxRows then SetLength(Text, CCMaxRows);
    if Length(Text[R]) <= C then
    begin
      k := Length(Text[R]);
      SetLength(Text[R], C + 1);
      while k <= C do
      begin
        Text[R][k].Ch := 0;
        Text[R][k].Italic := False;
        Text[R][k].Underline := False;
        Inc(k);
      end;
    end;
    Text[R][C].Ch        := Ch;
    Text[R][C].Italic    := Italic;
    Text[R][C].Underline := Underline;
    PenCol := C + 1;
  end;
  ChangedWindow(FCur, True);
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.ProcessService(const Data: TBytes; const AFrom, ACount: Integer);
var
  i, Last, w, k, Mask: Integer;
  b: Byte;

  function P(const AOffset: Integer): Byte;
  begin
    if i + AOffset <= Last then
      Result := Data[i + AOffset]
    else
      Result := 0;
  end;

begin
  i    := AFrom;
  Last := AFrom + ACount - 1;
  while i <= Last do
  begin
    b := Data[i];
    case b of
      // C0
      $00, cmdETX : Inc(i);
      cmdBS  : begin
                 if (FCur >= 0) and FWindows[FCur].Defined then
                   with FWindows[FCur] do
                   begin
                     if PenCol > 0 then Dec(PenCol);
                     if (PenRow < Length(Text)) and (PenCol < Length(Text[PenRow])) then
                       Text[PenRow][PenCol].Ch := 0;
                     ChangedWindow(FCur, False);
                   end;
                 Inc(i);
               end;
      cmdFF  : begin
                 if (FCur >= 0) and FWindows[FCur].Defined then
                 begin
                   ClearWindow(FCur);
                   FWindows[FCur].PenRow := 0;
                   FWindows[FCur].PenCol := 0;
                   ChangedWindow(FCur, False);
                 end;
                 Inc(i);
               end;
      cmdCR  : begin
                 if (FCur >= 0) and FWindows[FCur].Defined then
                   with FWindows[FCur] do
                   begin
                     Inc(PenRow);
                     PenCol := 0;
                     if PenRow >= Rows then
                     begin
                       // the rows go up
                       if Length(Text) < CCMaxRows then SetLength(Text, CCMaxRows);
                       for k := 0 to CCMaxRows - 2 do Text[k] := Text[k+1];
                       Text[CCMaxRows - 1] := NIL;
                       PenRow := Rows - 1;
                       ChangedWindow(FCur, False);
                     end;
                   end;
                 Inc(i);
               end;
      cmdHCR : begin
                 if (FCur >= 0) and FWindows[FCur].Defined then
                   with FWindows[FCur] do
                   begin
                     if PenRow < Length(Text) then Text[PenRow] := NIL;
                     PenCol := 0;
                     ChangedWindow(FCur, False);
                   end;
                 Inc(i);
               end;
      cmdEXT1 :
               begin
                 b := P(1);
                 case b of
                   $00..$07 : Inc(i, 2);
                   $08..$0F : Inc(i, 3);
                   $10..$17 : Inc(i, 4);
                   $18..$1F : Inc(i, 5);
                   $20..$7F : begin
                                for k := 0 to High(G2Codes) do
                                  if G2Codes[k] = b then
                                  begin
                                    WriteChar(G2Chars[k]);
                                    Break;
                                  end;
                                Inc(i, 2);
                              end;
                   $80..$87 : Inc(i, 6);
                   $88..$8F : Inc(i, 7);
                   $90..$9F : Inc(i, 3 + (P(2) and $3F)); // variable length
                 else
                   Inc(i, 2); // G3: the [CC] icon
                 end;
               end;
      $01, $02, $04..$07, $09..$0B, $0F : Inc(i);
      $11..$17 : Inc(i, 2);
      cmdP16 : begin
                 WriteChar((P(1) shl 8) or P(2));
                 Inc(i, 3);
               end;
      $19..$1F : Inc(i, 3);
      // G0
      $20..$7E : begin
                   WriteChar(b);
                   Inc(i);
                 end;
      $7F : begin
              WriteChar($266A);
              Inc(i);
            end;
      // C1
      cmdCW0..cmdCW0+7 :
               begin
                 FCur := b - cmdCW0;
                 Inc(i);
               end;
      cmdCLW, cmdDSW, cmdHDW, cmdTGW, cmdDLW :
               begin
                 Mask := P(1);
                 FHasData := True;
                 for w := 0 to 7 do
                   if ((Mask shr w) and 1) = 1 then
                     case b of
                       cmdCLW : if FWindows[w].Defined then
                                begin
                                  ClearWindow(w);
                                  ChangedWindow(w, False);
                                end;
                       cmdDSW : if FWindows[w].Defined and not FWindows[w].Visible then
                                begin
                                  FWindows[w].Visible := True;
                                  ChangedWindow(w, False);
                                end;
                       cmdHDW : if FWindows[w].Visible then
                                begin
                                  ChangedWindow(w, False);
                                  FWindows[w].Visible := False;
                                end;
                       cmdTGW : if FWindows[w].Defined then
                                begin
                                  if FWindows[w].Visible then ChangedWindow(w, False);
                                  FWindows[w].Visible := not FWindows[w].Visible;
                                  ChangedWindow(w, False);
                                end;
                       cmdDLW : DeleteWindow(w);
                     end;
                 Inc(i, 2);
               end;
      cmdDLY : Inc(i, 2);
      cmdDLC : Inc(i);
      cmdRST : begin
                 for w := 0 to 7 do DeleteWindow(w);
                 FCur := -1;
                 Inc(i);
               end;
      cmdSPA : begin
                 if (FCur >= 0) and FWindows[FCur].Defined then
                 begin
                   FWindows[FCur].Italic    := (P(2) and $80) <> 0;
                   FWindows[FCur].Underline := (P(2) and $40) <> 0;
                 end;
                 Inc(i, 3);
               end;
      cmdSPC : Inc(i, 4);
      cmdSPL : begin
                 if (FCur >= 0) and FWindows[FCur].Defined then
                 begin
                   FWindows[FCur].PenRow := P(1) and $0F;
                   FWindows[FCur].PenCol := P(2) and $3F;
                 end;
                 Inc(i, 3);
               end;
      $93..$96 : Inc(i);
      cmdSWA : Inc(i, 5);
      cmdDF0..cmdDF0+7 :
               begin
                 w := b - cmdDF0;
                 FHasData := True;
                 if not FWindows[w].Defined then
                 begin
                   FillChar(FWindows[w], SizeOf(TCC708Window), 0);
                   FWindows[w].Defined := True;
                   ClearWindow(w);
                 end;
                 with FWindows[w] do
                 begin
                   if Visible then ChangedWindow(w, False);
                   Visible := ((P(1) shr 5) and 1) = 1;
                   RelPos  := (P(2) and $80) <> 0;
                   AnchorV := P(2) and $7F;
                   AnchorH := P(3);
                   Rows    := (P(4) and $0F) + 1;
                   Cols    := (P(5) and $3F) + 1;
                   if Visible then ChangedWindow(w, False);
                 end;
                 FCur := w;
                 Inc(i, 7);
               end;
      // G1: Latin-1
      $A0..$FF : begin
                   WriteChar(b);
                   Inc(i);
                 end;
    else
      Inc(i);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.ProcessPacket;
var
  Len, i, Svc, Size: Integer;
begin
  FPacketOn := False;
  Len := Length(FPacket);
  if FPacketSize < Len then Len := FPacketSize;

  i := 1; // after the header of the packet
  while i < Len do
  begin
    Svc  := FPacket[i] shr 5;
    Size := FPacket[i] and $1F;
    Inc(i);
    if (Svc = 0) and (Size = 0) then Break; // padding
    if Svc = 7 then
    begin
      // extended service number
      if i >= Len then Break;
      Svc := FPacket[i] and $3F;
      Inc(i);
    end;
    if i + Size > Len then Size := Len - i;
    if (Svc = FService) and (Size > 0) then ProcessService(FPacket, i, Size);
    Inc(i, Size);
  end;
  SetLength(FPacket, 0);
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.AddData(const AType: Integer; const B1, B2: Byte);
var
  n: Integer;
begin
  if AType = 3 then
  begin
    if FPacketOn then ProcessPacket;
    FPacketSize := (B1 and $3F) * 2;
    if FPacketSize = 0 then FPacketSize := 128;
    SetLength(FPacket, 2);
    FPacket[0] := B1;
    FPacket[1] := B2;
    FPacketOn  := True;
  end
  else if (AType = 2) and FPacketOn then
  begin
    n := Length(FPacket);
    SetLength(FPacket, n + 2);
    FPacket[n]   := B1;
    FPacket[n+1] := B2;
  end
  else
    Exit;

  if FPacketOn and (Length(FPacket) >= FPacketSize) then ProcessPacket;
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.EndFrame(const AFrame: Int64);
var
  Order: array[0..7] of Integer;
  Pos: array[0..7] of Integer;
  n, w, k, x, f, l: Integer;
  S, Part: String;
  Top: Boolean;
begin
  if not FDirty then Exit;
  FDirty := False;

  // the visible windows from top to bottom
  FillChar(Order, SizeOf(Order), 0);
  FillChar(Pos, SizeOf(Pos), 0);
  n := 0;
  for w := 0 to 7 do
    if FWindows[w].Defined and FWindows[w].Visible then
    begin
      if FWindows[w].RelPos then
        Pos[w] := FWindows[w].AnchorV
      else
        Pos[w] := FWindows[w].AnchorV * 100 div 75;
      k := n;
      while (k > 0) and (Pos[Order[k-1]] > Pos[w]) do
      begin
        Order[k] := Order[k-1];
        Dec(k);
      end;
      Order[k] := w;
      Inc(n);
    end;

  S   := '';
  Top := False;
  for x := 0 to n - 1 do
  begin
    Part := CCRenderRows(FWindows[Order[x]].Text, f, l);
    if Part = '' then Continue;
    if S = '' then
      Top := Pos[Order[x]] < 50
    else
      S := S + sLineBreak;
    S := S + Part;
  end;

  FCaptions.Update(AFrame, S, Top, FGrow);
  FGrow := True;
end;

// -----------------------------------------------------------------------------

procedure TCC708Decoder.Finish(const AFrame: Int64);
begin
  if FPacketOn then ProcessPacket;
  EndFrame(AFrame);
  FCaptions.Close(AFrame);
end;

// -----------------------------------------------------------------------------

{ Encoder }

// -----------------------------------------------------------------------------

type
  TCmd  = TBytes;
  TCmds = array of TCmd;

// -----------------------------------------------------------------------------

function Cmd(const A: array of Byte): TCmd;
var
  i: Integer;
begin
  SetLength(Result, Length(A));
  for i := 0 to High(A) do Result[i] := A[i];
end;

// -----------------------------------------------------------------------------

function EncodeChar708(const C: Word): TCmd;
var
  k: Integer;
begin
  if (C >= $20) and (C <= $7E) then
    Exit(Cmd([C]));
  if C = $266A then
    Exit(Cmd([$7F]));
  if (C >= $A1) and (C <= $FF) then
    Exit(Cmd([C]));
  for k := 0 to High(G2Chars) do
    if G2Chars[k] = C then
      Exit(Cmd([cmdEXT1, G2Codes[k]]));
  if (C > $FF) and ((C < $D800) or (C > $DFFF)) then
    Exit(Cmd([cmdP16, C shr 8, C and $FF]));
  Result := Cmd([Ord('?')]);
end;

// -----------------------------------------------------------------------------

// the commands that load a caption hidden in the window W
function LoadCommands(const ACaption: TCCCaption; const W: Integer): TCmds;
var
  Lines: TCCLines;
  n, i, k, MaxLen, AnchorV, AnchorH, AnchorPt, Justify: Integer;
  CurI, CurU: Boolean;

  procedure Add(const C: TCmd);
  begin
    SetLength(Result, n + 1);
    Result[n] := C;
    Inc(n);
  end;

begin
  n := 0;
  SetLength(Result, 0);
  Lines := CCWrapLines(CCParseText(ACaption.Text), CCMaxColumns);
  if Length(Lines) = 0 then Exit;
  if Length(Lines) > CCMaxRows then SetLength(Lines, CCMaxRows);

  MaxLen := 1;
  for i := 0 to High(Lines) do
    if Length(Lines[i]) > MaxLen then MaxLen := Length(Lines[i]);

  // anchored by the point of the side where it is, in percent
  case ACaption.HAlign of
    1 : begin AnchorH := 10; Justify := 0; end;
    2 : begin AnchorH := 90; Justify := 1; end;
  else
    AnchorH := 50;
    Justify := 2;
  end;
  if ACaption.Top then
  begin
    AnchorV  := 10;
    AnchorPt := 0; // top
  end
  else
  begin
    AnchorV  := 90;
    AnchorPt := 6; // bottom
  end;
  case ACaption.HAlign of
    1 : ;
    2 : Inc(AnchorPt, 2);
  else
    Inc(AnchorPt, 1);
  end;

  // DefineWindow: hidden, rows and columns locked, relative position,
  // window style 1, pen style 1
  Add(Cmd([cmdDF0 + W, $18, $80 or AnchorV, AnchorH, (AnchorPt shl 4) or (Length(Lines) - 1),
    MaxLen - 1, (1 shl 3) or 1]));
  // SetWindowAttributes: transparent fill (the pen has the black background),
  // left to right, bottom to top, the justification
  Add(Cmd([cmdSWA, $C0, $00, (3 shl 2) or Justify, $00]));

  for i := 0 to High(Lines) do
  begin
    Add(Cmd([cmdSPL, i, 0]));
    CurI := not Lines[i][0].Italic; // to set it at the first character
    CurU := Lines[i][0].Underline;
    for k := 0 to High(Lines[i]) do
    begin
      if (Lines[i][k].Italic <> CurI) or (Lines[i][k].Underline <> CurU) then
      begin
        CurI := Lines[i][k].Italic;
        CurU := Lines[i][k].Underline;
        // SetPenAttributes: standard size, normal offset
        Add(Cmd([cmdSPA, $05, (Ord(CurI) shl 7) or (Ord(CurU) shl 6)]));
      end;
      Add(EncodeChar708(Lines[i][k].Ch));
    end;
  end;
end;

// -----------------------------------------------------------------------------

function CC708Schedule(const ACaptions: TCCCaptions; const ACapacity: Integer = CC708MaxBlock): TCC708Blocks;
var
  Lo, Hi, f, Last, ShowAt, DelAt: Int64;
  Buf  : array of TBytes;
  Used : array of Boolean;
  Chunks: TCmds;
  ChunkFrames: array of Int64;
  WinFree: array[0..1] of Int64; // first frame each window can be loaded again
  Cmds: TCmds;
  i, c, k, n, w, Cap: Integer;
  Ok: Boolean;

  procedure Append(var B: TBytes; const C: TCmd);
  var
    j, m: Integer;
  begin
    m := Length(B);
    SetLength(B, m + Length(C));
    for j := 0 to High(C) do B[m + j] := C[j];
  end;

  function Room(const AFrame: Int64): Integer;
  begin
    Result := ACapacity - Length(Buf[AFrame - Lo]);
  end;

  // a command at the first frame from AFrame with room for it
  function PlaceAt(AFrame: Int64; const C: TCmd): Int64;
  begin
    if AFrame < Lo then AFrame := Lo;
    while (AFrame < Hi) and (Room(AFrame) < Length(C)) do Inc(AFrame);
    if AFrame >= Hi then AFrame := Hi - 1;
    Append(Buf[AFrame - Lo], C);
    Result := AFrame;
  end;

begin
  SetLength(Result, 0);
  if Length(ACaptions) = 0 then Exit;
  Cap := ACapacity - 5; // for the DSW and DLW of other windows in the frame
  if Cap < 8 then Cap := 8;

  Lo := High(Int64);
  Hi := 0;
  for i := 0 to High(ACaptions) do
  begin
    if ACaptions[i].StartFrame < Lo then Lo := ACaptions[i].StartFrame;
    if ACaptions[i].EndFrame > Hi then Hi := ACaptions[i].EndFrame;
  end;
  Lo := Lo - 300;
  if Lo < 0 then Lo := 0;
  Hi := Hi + 600;
  SetLength(Buf, Hi - Lo);
  SetLength(Used, Hi - Lo);
  WinFree[0] := Lo;
  WinFree[1] := Lo;

  for i := 0 to High(ACaptions) do
  begin
    if ACaptions[i].EndFrame <= ACaptions[i].StartFrame then Continue;
    w := i mod 2;
    Cmds := LoadCommands(ACaptions[i], w);
    if Length(Cmds) = 0 then Continue;

    // in chunks of whole commands; each one after the first selects its window
    SetLength(Chunks, 1);
    SetLength(Chunks[0], 0);
    for c := 0 to High(Cmds) do
    begin
      if Length(Chunks[High(Chunks)]) + Length(Cmds[c]) > Cap then
      begin
        SetLength(Chunks, Length(Chunks) + 1);
        Chunks[High(Chunks)] := Cmd([cmdCW0 + w]);
      end;
      Append(Chunks[High(Chunks)], Cmds[c]);
    end;
    SetLength(ChunkFrames, Length(Chunks));

    // back from the frame before the start, in free frames
    Ok := True;
    f  := ACaptions[i].StartFrame - 1;
    for c := High(Chunks) downto 0 do
    begin
      while (f >= WinFree[w]) and (f >= Lo) and (Used[f - Lo] or (Room(f) < Length(Chunks[c]))) do Dec(f);
      if (f < WinFree[w]) or (f < Lo) then
      begin
        Ok := False;
        Break;
      end;
      ChunkFrames[c] := f;
      Dec(f);
    end;
    if not Ok then
    begin
      // no room before: from the first free frame, it is shown later
      f := WinFree[w];
      for c := 0 to High(Chunks) do
      begin
        while (f < Hi - 1) and (Used[f - Lo] or (Room(f) < Length(Chunks[c]))) do Inc(f);
        ChunkFrames[c] := f;
        Inc(f);
      end;
    end;

    Last := Lo;
    for c := 0 to High(Chunks) do
    begin
      Append(Buf[ChunkFrames[c] - Lo], Chunks[c]);
      Used[ChunkFrames[c] - Lo] := True;
      if ChunkFrames[c] > Last then Last := ChunkFrames[c];
    end;

    ShowAt := ACaptions[i].StartFrame;
    if ShowAt <= Last then ShowAt := Last + 1;
    ShowAt := PlaceAt(ShowAt, Cmd([cmdDSW, 1 shl w]));
    DelAt  := ACaptions[i].EndFrame;
    if DelAt <= ShowAt then DelAt := ShowAt + 1;
    DelAt  := PlaceAt(DelAt, Cmd([cmdDLW, 1 shl w]));
    WinFree[w] := DelAt + 1;
  end;

  n := 0;
  for k := 0 to High(Buf) do
    if Length(Buf[k]) > 0 then Inc(n);
  SetLength(Result, n);
  n := 0;
  for k := 0 to High(Buf) do
    if Length(Buf[k]) > 0 then
    begin
      Result[n].Frame := Lo + k;
      Result[n].Data  := Buf[k];
      Inc(n);
    end;
end;

// -----------------------------------------------------------------------------

end.
