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

unit ScenaristSCC;

// -----------------------------------------------------------------------------
// Scenarist Closed Caption (SCC): the CEA-608 byte pairs of field 1, by
// timecode of 29.97 (';' before the frames in drop frame). It's opened with
// pop-on, roll-up and paint-on captions (CC1, or CC2 if CC1 has none) and
// saved as pop-on captions in CC1.
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, UWSubtitleAPI, UWSubtitleAPI.Formats, ClosedCaptions;

type

  { TUWScenaristSCC }

  TUWScenaristSCC = class(TUWSubtitleCustomFormat)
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

// the captions of the entries, in frames of R (sorted by start)
function EntriesToCaptions(const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem, ToItem: Integer; const R: TCCRate): TCCCaptions;
// the captions found, as entries
procedure CaptionsToEntries(const ACaptions: TCCCaptionCollector; const R: TCCRate; var Subtitles: TUWSubtitles);

// -----------------------------------------------------------------------------

implementation

uses
  ClosedCaptions.CEA608, UWSystem.TimeUtils;

const
  SCCHeader = 'Scenarist_SCC V1.0';

// -----------------------------------------------------------------------------

function TUWScenaristSCC.Name: String;
begin
  Result := IndexToName(Integer(Format));
end;

// -----------------------------------------------------------------------------

function TUWScenaristSCC.Format: TUWSubtitleFormats;
begin
  Result := TUWSubtitleFormats.sfScenaristSCC;
end;

// -----------------------------------------------------------------------------

function TUWScenaristSCC.Extension: String;
begin
  Result := '*.scc';
end;

// -----------------------------------------------------------------------------

function TUWScenaristSCC.IsTimeBased: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWScenaristSCC.HasStyleSupport: Boolean;
begin
  Result := False;
end;

// -----------------------------------------------------------------------------

function TUWScenaristSCC.IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean;
begin
  Result := Pos(LowerCase(SCCHeader), LowerCase(Trim(SubtitleFile[Row]))) = 1;
end;

// -----------------------------------------------------------------------------

function TUWScenaristSCC.LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
var
  Dec1, Dec2 : TCC608Decoder;
  R          : TCCRate;
  i, k, a, b : Integer;
  L, W       : String;
  Frame, LastFrame : Int64;
  Words      : TStringArray;
  Bytes      : TBytes;
begin
  Result := False;
  R := CCRate(30000, 1001, 30);
  Dec1 := TCC608Decoder.Create(1);
  Dec2 := TCC608Decoder.Create(2);
  try
    LastFrame := 0;
    for i := 0 to SubtitleFile.Count - 1 do
    begin
      L := Trim(SubtitleFile[i]);
      if not CCIsLabel(L) then Continue;
      // ';' (or '.'): drop frame
      R.DropFrame := L[9] in [';', '.'];
      if not CCLabelToFrame(Copy(L, 1, 11), R, Frame) then Continue;

      Words := Trim(Copy(L, 12, Length(L))).Split([' ', #9], TStringSplitOptions.ExcludeEmpty);
      k := 0;
      for W in Words do
      begin
        if (Length(W) <> 4) or not CCHexToBytes(W, Bytes) or (Length(Bytes) <> 2) then Continue;
        a := Bytes[0];
        b := Bytes[1];
        Dec1.AddPair(Frame + k, a, b);
        Dec2.AddPair(Frame + k, a, b);
        Inc(k);
      end;
      if Frame + k > LastFrame then LastFrame := Frame + k;
    end;
    // the last caption without erase: two seconds more
    Dec1.Finish(LastFrame + 60);
    Dec2.Finish(LastFrame + 60);

    if Dec1.Captions.Count > 0 then
      CaptionsToEntries(Dec1.Captions, R, Subtitles)
    else
      CaptionsToEntries(Dec2.Captions, R, Subtitles);

    Subtitles.FileFrameRate := 30000 / 1001;
    Subtitles.FileFrameRateNominal := False;
    // the fps of the project: the timings are on frames of this rate (without
    // it Tero offered to round them to the frames of another one)
    Subtitles.FrameRate := Subtitles.FileFrameRate;
    if R.DropFrame then
      Subtitles.TimecodeMode := tcDF
    else
      Subtitles.TimecodeMode := tcNDF;
  finally
    Dec1.Free;
    Dec2.Free;
    if Subtitles.Count > 0 then Result := True;
  end;
end;

// -----------------------------------------------------------------------------

function TUWScenaristSCC.SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean;
var
  R    : TCCRate;
  Caps : TCCCaptions;
  P    : TCC608Pairs;
  i    : Integer;
  Line : String;
begin
  Result := False;
  // SCC is always 29.97, drop frame if the timecodes of the project are
  R    := CCRate(30000, 1001, 30, LabelTimecodeMode = tcDF);
  Caps := EntriesToCaptions(Subtitles, SubtitleMode, FromItem, ToItem, R);
  P    := CC608Schedule(Caps, 1);

  StringList.Clear;
  StringList.Add(SCCHeader);
  StringList.Add('');

  // a line for each run of consecutive frames with data
  Line := '';
  for i := 0 to High(P) do
  begin
    if (i = 0) or (P[i].Slot <> P[i-1].Slot + 1) then
    begin
      if Line <> '' then
      begin
        StringList.Add(Line);
        StringList.Add('');
      end;
      Line := CCFrameToLabel(P[i].Slot, R) + #9;
    end
    else
      Line := Line + ' ';
    Line := Line + LowerCase(IntToHex(P[i].Pair, 4));
  end;
  if Line <> '' then
  begin
    StringList.Add(Line);
    StringList.Add('');
  end;

  try
    // ASCII, never with BOM
    StringList.SaveToFile(FileName, TEncoding.ASCII);
    Result := True;
  except
  end;
end;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

function EntriesToCaptions(const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem, ToItem: Integer; const R: TCCRate): TCCCaptions;
var
  i, n, k: Integer;
  C: TCCCaption;
begin
  SetLength(Result, 0);
  n := 0;
  for i := FromItem to ToItem do
  begin
    if SubtitleMode = smText then
      C.Text := Subtitles.Text[i]
    else
      C.Text := Subtitles.Translation[i];
    if Trim(C.Text) = '' then Continue;
    C.StartFrame := CCMSToFrame(Subtitles.InitialTime[i], R);
    C.EndFrame   := CCMSToFrame(Subtitles.FinalTime[i], R);
    if C.EndFrame <= C.StartFrame then C.EndFrame := C.StartFrame + 1;
    C.Top := Subtitles[i].VAlign = svaTop;
    case Subtitles[i].Align of
      shaLeft  : C.HAlign := 1;
      shaRight : C.HAlign := 2;
    else
      C.HAlign := 0;
    end;
    // {\anN} in the text (SubRip, WebVTT...)
    if (Pos('{\an7}', C.Text) > 0) or (Pos('{\an8}', C.Text) > 0) or (Pos('{\an9}', C.Text) > 0) then
      C.Top := True;
    if Subtitles[i].Align = shaNone then
      if (Pos('{\an1}', C.Text) > 0) or (Pos('{\an4}', C.Text) > 0) or (Pos('{\an7}', C.Text) > 0) then
        C.HAlign := 1
      else if (Pos('{\an3}', C.Text) > 0) or (Pos('{\an6}', C.Text) > 0) or (Pos('{\an9}', C.Text) > 0) then
        C.HAlign := 2;

    // in order of start
    SetLength(Result, n + 1);
    k := n;
    while (k > 0) and (Result[k-1].StartFrame > C.StartFrame) do
    begin
      Result[k] := Result[k-1];
      Dec(k);
    end;
    Result[k] := C;
    Inc(n);
  end;
end;

// -----------------------------------------------------------------------------

procedure CaptionsToEntries(const ACaptions: TCCCaptionCollector; const R: TCCRate; var Subtitles: TUWSubtitles);
var
  i: Integer;
  Item: TUWSubtitleItem;
begin
  for i := 0 to ACaptions.Count - 1 do
  begin
    ClearSubtitleItem(Item);
    Item.InitialTime := CCFrameToMS(ACaptions[i].StartFrame, R);
    Item.FinalTime   := CCFrameToMS(ACaptions[i].EndFrame, R);
    Item.Text        := ACaptions[i].Text;
    if ACaptions[i].Top then Item.VAlign := svaTop;
    Subtitles.Add(Item, NIL);
  end;
end;

// -----------------------------------------------------------------------------

end.
