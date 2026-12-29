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

unit MacCaptionMCC;

// -----------------------------------------------------------------------------
// MacCaption (MCC): one line by frame with the ancillary data packet (SMPTE
// 291) of a caption distribution packet (CDP, SMPTE 334-2) whose cc_data
// carries CEA-608 and CEA-708. It's opened with the captions of CC1, or of
// the 708 service 1 if CC1 has none (then CC2, CC3); it's saved with both:
// pop-on in CC1 and in the service 1.
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, UWSubtitleAPI, UWSubtitleAPI.Formats;

type

  { TUWMacCaptionMCC }

  TUWMacCaptionMCC = class(TUWSubtitleCustomFormat)
  public
    function Name: String; override;
    function Format: TUWSubtitleFormats; override;
    function Extension: String; override;
    function IsTimeBased: Boolean; override;
    function HasStyleSupport: Boolean; override;
    function IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean; override;
    function LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean; override;
    function SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean; override;
  end;

// the hexadecimal of a line with the letters G..Z of MCC, and back
function MCCExpand(const S: String): String;
function MCCCompress(const Bytes: TBytes): String;

// -----------------------------------------------------------------------------

implementation

uses
  ClosedCaptions, ClosedCaptions.CEA608, ClosedCaptions.CEA708, ScenaristSCC,
  UWSystem.TimeUtils;

const
  MCCFormat = 'File Format=MacCaption_MCC V1.0';
  MCCRate   = 'Time Code Rate=';

  MCCInfo : array[0..32] of String = (
    '///////////////////////////////////////////////////////////////////////////////////',
    '// Computer Prompting and Captioning Company',
    '// Ancillary Data Packet Transfer File',
    '//',
    '// Permission to generate this format is granted provided that',
    '// 1. This ANC Transfer file format is used on an as-is basis and no warranty is given, and',
    '// 2. This entire descriptive information text is included in a generated .mcc file.',
    '//',
    '// General file format:',
    '// HH:MM:SS:FF(tab)[Hexadecimal ANC data in groups of 2 characters]',
    '// Hexadecimal data starts with the Ancillary Data Packet DID (Data ID defined in S291M)',
    '// and concludes with the Check Sum following the User Data Words.',
    '// Each time code line must contain at most one complete ancillary data packet.',
    '// To transfer additional ANC Data successive lines may contain identical time code.',
    '// Time Code Rate=[24, 25, 30, 30DF, 50, 60]',
    '//',
    '// ANC data bytes may be represented by one ASCII character according to the following schema:',
    '// G FAh 00h 00h',
    '// H 2 x (FAh 00h 00h)',
    '// I 3 x (FAh 00h 00h)',
    '// J 4 x (FAh 00h 00h)',
    '// K 5 x (FAh 00h 00h)',
    '// L 6 x (FAh 00h 00h)',
    '// M 7 x (FAh 00h 00h)',
    '// N 8 x (FAh 00h 00h)',
    '// O 9 x (FAh 00h 00h)',
    '// P FBh 80h 80h',
    '// Q FCh 80h 80h',
    '// R FDh 80h 80h',
    '// S 96h 69h',
    '// T 61h 01h',
    '// U E1h 00h 00h 00h',
    '// Z 00h'
  );

  DayNames   : array[1..7] of String = ('Sunday', 'Monday', 'Tuesday', 'Wednesday', 'Thursday', 'Friday', 'Saturday');
  MonthNames : array[1..12] of String = ('January', 'February', 'March', 'April', 'May', 'June', 'July',
    'August', 'September', 'October', 'November', 'December');

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.Name: String;
begin
  Result := IndexToName(Integer(Format));
end;

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.Format: TUWSubtitleFormats;
begin
  Result := TUWSubtitleFormats.sfMacCaptionMCC;
end;

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.Extension: String;
begin
  Result := '*.mcc';
end;

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.IsTimeBased: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.HasStyleSupport: Boolean;
begin
  Result := False;
end;

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean;
begin
  Result := Pos('file format=maccaption_mcc', LowerCase(Trim(SubtitleFile[Row]))) = 1;
end;

// -----------------------------------------------------------------------------

{ Compression }

// -----------------------------------------------------------------------------

function MCCExpand(const S: String): String;
var
  i, n: Integer;
begin
  Result := '';
  for i := 1 to Length(S) do
    case S[i] of
      'G'..'O' : for n := 0 to Ord(S[i]) - Ord('G') do Result := Result + 'FA0000';
      'P' : Result := Result + 'FB8080';
      'Q' : Result := Result + 'FC8080';
      'R' : Result := Result + 'FD8080';
      'S' : Result := Result + '9669';
      'T' : Result := Result + '6101';
      'U' : Result := Result + 'E1000000';
      'Z' : Result := Result + '00';
      '0'..'9', 'A'..'F', 'a'..'f' : Result := Result + S[i];
    end;
end;

// -----------------------------------------------------------------------------

function MCCCompress(const Bytes: TBytes): String;
var
  i, n: Integer;

  function At(const AIndex: Integer; const A: array of Byte): Boolean;
  var
    k: Integer;
  begin
    Result := AIndex + High(A) <= High(Bytes);
    if not Result then Exit;
    for k := 0 to High(A) do
      if Bytes[AIndex + k] <> A[k] then Exit(False);
  end;

begin
  Result := '';
  i := 0;
  while i <= High(Bytes) do
  begin
    if At(i, [$FA, 0, 0]) then
    begin
      n := 0;
      while (n < 9) and At(i + n * 3, [$FA, 0, 0]) do Inc(n);
      Result := Result + Chr(Ord('G') + n - 1);
      Inc(i, n * 3);
    end
    else if At(i, [$FB, $80, $80]) then begin Result := Result + 'P'; Inc(i, 3); end
    else if At(i, [$FC, $80, $80]) then begin Result := Result + 'Q'; Inc(i, 3); end
    else if At(i, [$FD, $80, $80]) then begin Result := Result + 'R'; Inc(i, 3); end
    else if At(i, [$96, $69]) then begin Result := Result + 'S'; Inc(i, 2); end
    else if At(i, [$61, $01]) then begin Result := Result + 'T'; Inc(i, 2); end
    else if At(i, [$E1, 0, 0, 0]) then begin Result := Result + 'U'; Inc(i, 4); end
    else if Bytes[i] = 0 then begin Result := Result + 'Z'; Inc(i); end
    else
    begin
      Result := Result + IntToHex(Bytes[i], 2);
      Inc(i);
    end;
  end;
end;

// -----------------------------------------------------------------------------

{ Frame rates }

// -----------------------------------------------------------------------------

// the frame rate of the CDP (cdp_frame_rate)
function RateFromCDP(const ACode: Integer; out R: TCCRate): Boolean;
begin
  Result := True;
  case ACode of
    1 : R := CCRate(24000, 1001, 24);
    2 : R := CCRate(24, 1, 24);
    3 : R := CCRate(25, 1, 25);
    4 : R := CCRate(30000, 1001, 30);
    5 : R := CCRate(30, 1, 30);
    6 : R := CCRate(50, 1, 50);
    7 : R := CCRate(60000, 1001, 60);
    8 : R := CCRate(60, 1, 60);
  else
    Result := False;
  end;
end;

// -----------------------------------------------------------------------------

function CDPRateCode(const R: TCCRate): Byte;
begin
  case R.Nominal of
    24 : if R.Den = 1001 then Result := 1 else Result := 2;
    25 : Result := 3;
    30 : if R.Den = 1001 then Result := 4 else Result := 5;
    50 : Result := 6;
    60 : if R.Den = 1001 then Result := 7 else Result := 8;
  else
    Result := 4;
  end;
end;

// -----------------------------------------------------------------------------

// cc_data per frame: 9600 bit/s of 708
function CCCount(const R: TCCRate): Integer;
begin
  case R.Nominal of
    24 : Result := 25;
    25 : Result := 24;
    50 : Result := 12;
    60 : Result := 10;
  else
    Result := 20;
  end;
end;

// -----------------------------------------------------------------------------

{ TUWMacCaptionMCC }

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
var
  R, CDPRate   : TCCRate;
  HasCDPRate   : Boolean;
  D708         : TCC708Decoder;
  D1, D2, D3   : TCC608Decoder;
  i, k, Idx, Last, Count, Nominal : Integer;
  L, V, Hex    : String;
  B            : TBytes;
  Frame, LastFrame : Int64;
  DF           : Boolean;
  Marker, CCType : Byte;
begin
  Result := False;

  // the labels: Time Code Rate=, the real frame rate: the CDP
  Nominal := 30;
  DF := False;
  HasCDPRate := False;
  for i := 0 to SubtitleFile.Count - 1 do
  begin
    L := Trim(SubtitleFile[i]);
    if Pos(LowerCase(MCCRate), LowerCase(L)) = 1 then
    begin
      V  := UpperCase(Trim(Copy(L, Length(MCCRate) + 1, Length(L))));
      DF := Pos('DF', V) > 0;
      Nominal := StrToIntDef(Trim(StringReplace(V, 'DF', '', [])), 30);
    end
    else if CCIsLabel(L) and not HasCDPRate then
    begin
      Hex := MCCExpand(Trim(Copy(L, 12, Length(L))));
      if CCHexToBytes(Hex, B) and (Length(B) > 6) and (B[3] = $96) and (B[4] = $69) then
        HasCDPRate := RateFromCDP(B[6] shr 4, CDPRate);
      if HasCDPRate then Break;
    end;
  end;
  if HasCDPRate and (CDPRate.Nominal = Nominal) then
    R := CCRate(CDPRate.Num, CDPRate.Den, Nominal, DF)
  else
  begin
    case Nominal of
      24 : R := CCRate(24000, 1001, 24);
      25 : R := CCRate(25, 1, 25);
      50 : R := CCRate(50, 1, 50);
      60 : R := CCRate(60000, 1001, 60, DF);
    else
      R := CCRate(30000, 1001, 30, DF);
    end;
  end;

  D708 := TCC708Decoder.Create(1);
  D1   := TCC608Decoder.Create(1);
  D2   := TCC608Decoder.Create(2);
  D3   := TCC608Decoder.Create(3);
  try
    LastFrame := 0;
    for i := 0 to SubtitleFile.Count - 1 do
    begin
      L := Trim(SubtitleFile[i]);
      if not CCIsLabel(L) or not CCLabelToFrame(Copy(L, 1, 11), R, Frame) then Continue;
      // "hh:mm:ss:ff.1": the field of the frame
      V := Trim(Copy(L, 12, Length(L)));
      if (V <> '') and (V[1] = '.') then V := Trim(Copy(V, 3, Length(V)));
      if not CCHexToBytes(MCCExpand(V), B) or (Length(B) < 4) then Continue;
      if Frame > LastFrame then LastFrame := Frame;

      if (B[0] = $61) and (B[1] = $01) and (Length(B) > 10) and (B[3] = $96) and (B[4] = $69) then
      begin
        // CDP: header (7), the sections until the footer (74h)
        Last := 3 + B[5] - 1;
        if Last > High(B) then Last := High(B);
        Idx := 10;
        while Idx <= Last do
          case B[Idx] of
            $71 : Inc(Idx, 5); // time code
            $72 : begin
                    if Idx + 1 > Last then Break;
                    Count := B[Idx+1] and $1F;
                    Inc(Idx, 2);
                    for k := 0 to Count - 1 do
                    begin
                      if Idx + 2 > High(B) then Break;
                      Marker := B[Idx];
                      if (Marker and $04) <> 0 then // cc_valid
                      begin
                        CCType := Marker and $03;
                        case CCType of
                          0 : begin
                                D1.AddPair(Frame, B[Idx+1], B[Idx+2]);
                                D2.AddPair(Frame, B[Idx+1], B[Idx+2]);
                              end;
                          1 : D3.AddPair(Frame, B[Idx+1], B[Idx+2]);
                        else
                          D708.AddData(CCType, B[Idx+1], B[Idx+2]);
                        end;
                      end;
                      Inc(Idx, 3);
                    end;
                  end;
            $73 : if Idx + 1 <= Last then
                    Inc(Idx, 2 + (B[Idx+1] and $0F) * 7) // service info
                  else
                    Break;
            $74 : Break; // footer
          else
            // future sections: id and length
            if Idx + 1 <= Last then Inc(Idx, 2 + B[Idx+1]) else Break;
          end;
      end
      else if (B[0] = $61) and (B[1] = $02) then
      begin
        // CEA-608 alone (SMPTE 334-1): field and line, two bytes
        Idx := 3;
        while Idx + 2 <= High(B) do
        begin
          if (B[Idx] and $80) <> 0 then
          begin
            D1.AddPair(Frame, B[Idx+1], B[Idx+2]);
            D2.AddPair(Frame, B[Idx+1], B[Idx+2]);
          end
          else
            D3.AddPair(Frame, B[Idx+1], B[Idx+2]);
          Inc(Idx, 3);
        end;
      end;

      D708.EndFrame(Frame);
    end;

    D708.Finish(LastFrame + 1);
    D1.Finish(LastFrame + 1);
    D2.Finish(LastFrame + 1);
    D3.Finish(LastFrame + 1);

    // CC1 first: it's the same text as the service 1 in nearly all the files
    // (708 made from 608), and its roll-up is read by lines
    if D1.Captions.Count > 0 then
      CaptionsToEntries(D1.Captions, R, Subtitles)
    else if D708.Captions.Count > 0 then
      CaptionsToEntries(D708.Captions, R, Subtitles)
    else if D2.Captions.Count > 0 then
      CaptionsToEntries(D2.Captions, R, Subtitles)
    else
      CaptionsToEntries(D3.Captions, R, Subtitles);

    Subtitles.FileFrameRate := CCRateToFPS(R);
    Subtitles.FileFrameRateNominal := False;
    // the fps of the project: the timings are on frames of this rate (without
    // it Tero offered to round them to the frames of another one)
    Subtitles.FrameRate := Subtitles.FileFrameRate;
    if R.DropFrame then
      Subtitles.TimecodeMode := tcDF
    else
      Subtitles.TimecodeMode := tcNDF;
  finally
    D708.Free;
    D1.Free;
    D2.Free;
    D3.Free;
    if Subtitles.Count > 0 then Result := True;
  end;
end;

// -----------------------------------------------------------------------------

function TUWMacCaptionMCC.SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean;
var
  R          : TCCRate;
  Caps, Slots : TCCCaptions;
  P          : TCC608Pairs;
  Blocks     : TCC708Blocks;
  i, k, n, Factor, Count, Cap, PIdx, BIdx : Integer;
  First, Last, Frame : Int64;
  Seq, DTVCCSeq : Integer;
  CDP, Packet, Anc : TBytes;
  Sum        : Integer;
  RateName   : String;
  G          : TGUID;
  Now_       : TDateTime;

  procedure Put(var A: TBytes; const V: Byte);
  begin
    SetLength(A, Length(A) + 1);
    A[High(A)] := V;
  end;

begin
  Result := False;

  R := CCRateFromFPS(FPS, LabelTimecodeMode = tcDF);
  if not (R.Nominal in [24, 25, 30, 50, 60]) then
    R := CCRate(30000, 1001, 30, LabelTimecodeMode = tcDF);
  case R.Nominal of
    30 : if R.DropFrame then RateName := '30DF' else RateName := '30';
    60 : if R.DropFrame then RateName := '60DF' else RateName := '60';
  else
    RateName := IntToStr(R.Nominal);
  end;

  Count := CCCount(R);
  // 608 at 29.97 (a pair every two frames at 50 and 60)
  if R.Nominal >= 50 then Factor := 2 else Factor := 1;
  // the rest of cc_data for a DTVCC packet: its header and the service block's
  Cap := (Count - 2) * 2 - 2;
  if Cap > CC708MaxBlock then Cap := CC708MaxBlock;

  Caps  := EntriesToCaptions(Subtitles, SubtitleMode, FromItem, ToItem, R);
  Slots := Copy(Caps);
  for i := 0 to High(Slots) do
  begin
    Slots[i].StartFrame := Slots[i].StartFrame div Factor;
    Slots[i].EndFrame   := Slots[i].EndFrame div Factor;
  end;
  P      := CC608Schedule(Slots, 1);
  Blocks := CC708Schedule(Caps, Cap);

  StringList.Clear;
  StringList.Add(MCCFormat);
  StringList.Add('');
  for i := 0 to High(MCCInfo) do StringList.Add(MCCInfo[i]);
  StringList.Add('');
  CreateGUID(G);
  StringList.Add('UUID=' + Copy(GUIDToString(G), 2, 36));
  StringList.Add('Creation Program=Tero Subtitler');
  Now_ := Now;
  StringList.Add(SysUtils.Format('Creation Date=%s, %s %d, %d', [DayNames[DayOfWeek(Now_)],
    MonthNames[StrToInt(FormatDateTime('m', Now_))], StrToInt(FormatDateTime('d', Now_)),
    StrToInt(FormatDateTime('yyyy', Now_))]));
  StringList.Add('Creation Time=' + FormatDateTime('hh:nn:ss', Now_));
  StringList.Add(MCCRate + RateName);
  StringList.Add('');

  if (Length(P) > 0) or (Length(Blocks) > 0) then
  begin
    // every frame, from the hour of the first data to the last one
    First := High(Int64);
    Last  := 0;
    if Length(P) > 0 then
    begin
      First := P[0].Slot * Factor;
      Last  := P[High(P)].Slot * Factor;
    end;
    if Length(Blocks) > 0 then
    begin
      if Blocks[0].Frame < First then First := Blocks[0].Frame;
      if Blocks[High(Blocks)].Frame > Last then Last := Blocks[High(Blocks)].Frame;
    end;
    First := CCMSToFrame((CCFrameToMS(First, R) div 3600000) * 3600000, R);
    Inc(Last);

    Seq := 0;
    DTVCCSeq := 0;
    PIdx := 0;
    BIdx := 0;
    Frame := First;
    while Frame <= Last do
    begin
      SetLength(CDP, 0);
      Put(CDP, $96);
      Put(CDP, $69);
      Put(CDP, 0); // length
      Put(CDP, (CDPRateCode(R) shl 4) or $0F);
      Put(CDP, $43); // ccdata_present, caption_service_active
      Put(CDP, Seq shr 8);
      Put(CDP, Seq and $FF);
      Put(CDP, $72);
      Put(CDP, $E0 or Count);

      // CEA-608: field 1, field 2
      while (PIdx <= High(P)) and (P[PIdx].Slot * Factor < Frame) do Inc(PIdx);
      Put(CDP, $FC);
      if (PIdx <= High(P)) and (P[PIdx].Slot * Factor = Frame) then
      begin
        Put(CDP, P[PIdx].Pair shr 8);
        Put(CDP, P[PIdx].Pair and $FF);
        Inc(PIdx);
      end
      else
      begin
        Put(CDP, $80);
        Put(CDP, $80);
      end;
      Put(CDP, $FD);
      Put(CDP, $80);
      Put(CDP, $80);
      n := 2;

      // CEA-708: a DTVCC packet with a block of the service 1
      while (BIdx <= High(Blocks)) and (Blocks[BIdx].Frame < Frame) do Inc(BIdx);
      if (BIdx <= High(Blocks)) and (Blocks[BIdx].Frame = Frame) then
      begin
        SetLength(Packet, 0);
        Put(Packet, 0); // header
        Put(Packet, (1 shl 5) or Length(Blocks[BIdx].Data));
        for k := 0 to High(Blocks[BIdx].Data) do Put(Packet, Blocks[BIdx].Data[k]);
        if Odd(Length(Packet)) then Put(Packet, 0);
        Packet[0] := (DTVCCSeq shl 6) or ((Length(Packet) div 2) and $3F);
        DTVCCSeq := (DTVCCSeq + 1) mod 4;
        k := 0;
        while (k < Length(Packet)) and (n < Count) do
        begin
          if k = 0 then Put(CDP, $FF) else Put(CDP, $FE);
          Put(CDP, Packet[k]);
          Put(CDP, Packet[k+1]);
          Inc(k, 2);
          Inc(n);
        end;
        Inc(BIdx);
      end;
      while n < Count do
      begin
        Put(CDP, $FA);
        Put(CDP, 0);
        Put(CDP, 0);
        Inc(n);
      end;

      // footer
      Put(CDP, $74);
      Put(CDP, Seq shr 8);
      Put(CDP, Seq and $FF);
      Put(CDP, 0); // checksum
      CDP[2] := Length(CDP);
      Sum := 0;
      for k := 0 to High(CDP) do Inc(Sum, CDP[k]);
      CDP[High(CDP)] := (256 - (Sum and $FF)) and $FF;

      // the ANC packet: DID, SDID, DC, the CDP and its checksum
      SetLength(Anc, 0);
      Put(Anc, $61);
      Put(Anc, $01);
      Put(Anc, Length(CDP));
      for k := 0 to High(CDP) do Put(Anc, CDP[k]);
      Sum := 0;
      for k := 0 to High(Anc) do Inc(Sum, Anc[k]);
      Put(Anc, Sum and $FF);

      StringList.Add(CCFrameToLabel(Frame, R) + #9 + MCCCompress(Anc));
      Seq := (Seq + 1) and $FFFF;
      Inc(Frame);
    end;
  end;

  try
    StringList.SaveToFile(FileName, TEncoding.ASCII);
    Result := True;
  except
  end;
end;

// -----------------------------------------------------------------------------

end.
