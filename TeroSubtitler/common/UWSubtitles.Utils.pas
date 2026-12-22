{*
 *  URUWorks Subtitles Utils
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

unit UWSubtitles.Utils;

// -----------------------------------------------------------------------------

interface

uses SysUtils, StrUtils, Classes, Graphics, Math, uregexpr;

type

  TAutomaticDurationMode = (dmAlwaysNew, dmIfGreater, dmIfSmaller);

  TRegExReplaceSpaces = class
    function ReplaceSpaces(ARegExpr: TRegExpr): RegExprString;
  end;

{ Timings }

function SetDurationLimits(const Duration, Min, Max: Cardinal; const UseMax: Boolean = True; const UseMin: Boolean = True): Cardinal; // maximum duration and minimum duration
function SetDelay(const Time, Delay: Integer): Cardinal;                        // positive or negative, time or frames
function TimeExpander(const Text: String; const Duration, MSecsValue, CharsValue, MinMSecsDuration: Cardinal; const Expand: Boolean): Cardinal; // expand/reduce the final time of certain subtitles under certain conditions
function ExtendLength(const NextInitialTime: Cardinal; const AGapMs: Cardinal): Cardinal;
function AutomaticDurations(const Text: String; const Duration, msPerChar, msPerWord, msPerLine: Cardinal; const Mode: TAutomaticDurationMode): Cardinal; // calculate the duration of subtitles using a simple formula
procedure ShiftTime(const InitialTime, FinalTime, Delta: Integer; out NewInitialTime, NewFinalTime: Integer); // Time to shift subtitle forwards/backwards
procedure ShiftTimeRelative(const InitialTime, FinalTime, TargetTime, VideoTime: Integer; out NewInitialTime, NewFinalTime: Integer);
procedure RoundFramesValue(const InitialTime, FinalTime: Integer; const AFPS: Single; out NewInitialTime, NewFinalTime: Integer; const SMPTE: Boolean = False);
function RoundTimeValue(const ATimeValue, AFactor: Integer; const ARoundUp: Boolean = False): Cardinal;

{ Texts }

function FixTags(const Text: String; const StartTag, EndTag: Char): String;
function FixIncompleteTags(const Text: String; const StartTag: Char = '{'; const EndTag: Char = '}'): String;
function IsValidASSTag(const ATag: String): Boolean;
function RemoveInvalidTags(const Text: String): String;
function HasInvalidTags(const Text: String): Boolean;
function CleanupTags(const Text: String; const Tags: Array of String; const StartTag: Char = '{'; const EndTag: Char = '}'): String;
function RemoveUnnecessaryDots(Text: String): String;
function RemoveUnnecessarySpaces(const Text: String; const BreakChar: String = sLineBreak): String;
function HasProhibitedChars(Text, Chars: String): Boolean;
function HasTooLongLine(Text: String; const MaxChars: Integer = 42): Boolean;
function SmartLineAdjust(Text: String; const ChrsPerLine: Integer; const BreakChar: String = sLineBreak): String; // constrain subtitles bigger than three lines into two and adjust length of lines
function AutoBreakSubtitle(Text: String; const ChrsPerLine: Integer; const BreakChar: String = sLineBreak; const UnbreakBefore: Boolean = True): String;
function UnbreakSubtitles(const Text: String; const BreakChar: String = sLineBreak; const UnbreakDialog: Boolean = False): String;
function UnbreakSubtitlesIfLessThanChars(const Text: String; const MaxChars: Integer; const BreakChar: String = sLineBreak): String;
function DivideLines(Text: String; const InitialTime, FinalTime: Cardinal; const AddDots: Boolean = False; const ChrsPerLine: Integer = 43; const Gap: Integer = 833; const BreakChar: String = sLineBreak; const Ellipsis: String = '...'): String;
function DivideLinesAtPosition(Text: String; const InitialTime, FinalTime, Position: Cardinal; const Gap: Integer = 833): String;
function ReverseText(Text: String): String;
function FixRTLPunctuation(const Text: String; const Delimiter: String = sLineBreak): String;
function IsHearingImpaired(const Text: String; const ARoundBrackets: Boolean = True): Boolean;
function FixHearingImpaired(const Text: String; const Enter: String = sLineBreak; const ARoundBrackets: Boolean = True): String;
function HasRepeatedChar(const Text, RepeatableChars: String): Boolean;
function FixRepeatedChar(Text: String; const RepeatableChars: String): String;
function FixIncompleteOpenedHyphen(const Text: String): String;
function SpacingOfOpeningHyphen(const Text: String; const AddSpace: Boolean): String;
type
  TQuoteStyle = record
    Name, DOpen, DClose, SOpen, SClose: String;
  end;

const
  // AppOptions.QuoteStyle, 0 = straight
  QuoteStyles: array[0..6] of TQuoteStyle = (
    (Name: '"..." ''...'''; DOpen: '"'; DClose: '"'; SOpen: ''''; SClose: ''''),
    (Name: '“...” ‘...’'; DOpen: '“'; DClose: '”'; SOpen: '‘'; SClose: '’'),
    (Name: '«...» “...”'; DOpen: '«'; DClose: '»'; SOpen: '“'; SClose: '”'),
    (Name: '« ... » ‹ ... ›'; DOpen: '«'#$C2#$A0; DClose: #$C2#$A0'»'; SOpen: '‹'#$C2#$A0; SClose: #$C2#$A0'›'),
    (Name: '„...“ ‚...‘'; DOpen: '„'; DClose: '“'; SOpen: '‚'; SClose: '‘'),
    (Name: '„...” ‚...’'; DOpen: '„'; DClose: '”'; SOpen: '‚'; SClose: '’'),
    (Name: '”...” ’...’'; DOpen: '”'; DClose: '”'; SOpen: '’'; SClose: '’')
  );

function FixInterrobang(Text: String): String;
function RemoveSpacesWithinBrackets(const Text: String): String;
function StraightToCurlyQuotes(const Text: String; const AStyle: Integer = 1): String;
function CurlyToStraightQuotes(const Text: String): String;
function SmartQuoteChar(const ATextBefore: String; const AQuote: Char; const AStyle: Integer): String;
function FixBrackets(const Text: String): String;
function HasBracketErrors(const Text: String): Boolean;
function RemoveLeadingChar(const Text: String; const LeadCharsPrimary: array of String; const LeadCharsSecondary: array of String): String;

{ Draw }

procedure DrawASSText(const ACanvas: TCanvas; const ARect: TRect; Text: String);

// -----------------------------------------------------------------------------

implementation

uses UWSystem.SysUtils, UWSystem.StrUtils, UWSystem.TimeUtils, UWSystem.Encoding,
  LazUTF8, LCLIntf;

const
  startTag: String = '{';
  endTag: String = '}';
  boldTag: String = 'b';
  italicTag: String = 'i';
  underlineTag: String = 'u';
  strikeoutTag: String = 's';
  colorTag: String = 'c';

// -----------------------------------------------------------------------------

{ Timings }

// -----------------------------------------------------------------------------

function SetDurationLimits(const Duration, Min, Max: Cardinal; const UseMax: Boolean = True; const UseMin: Boolean = True): Cardinal;
begin
  if not UseMax and not UseMin then
    Result := Duration
  else if UseMax and UseMin then
    Result := Range(Duration, Min, Max)
  else if UseMax then
    Result := Math.Max(Duration, Max)
  else if UseMin then
    Result := Math.Max(Duration, Min);
end;

// -----------------------------------------------------------------------------

function SetDelay(const Time, Delay: Integer): Cardinal;
begin
  if (Time + Delay) > 0 then
    Result := Time + Delay
  else
    Result := 0;
end;

// -----------------------------------------------------------------------------

function TimeExpander(const Text: String; const Duration, MSecsValue, CharsValue,
  MinMSecsDuration: Cardinal; const Expand: Boolean): Cardinal;
var
  Apply : Boolean;
  pc    : Cardinal;
begin
  Result := Duration;
  Apply  := True;
  pc     := UTF8Length(Text);

  if (CharsValue > 0) and (pc <= CharsValue) then Apply := False;

  if Apply then
  begin
    if (MinMSecsDuration > 0) then
    begin
      if (Expand and (Duration > MinMSecsDuration)) or (not Expand and (Duration < MinMSecsDuration)) then
        Apply := False;
    end;

    if Apply then
    begin
      //TODO: Prevent overlapping

      if Expand then
        Result := Duration + MSecsValue
      else
        Result := Duration - MSecsValue;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function ExtendLength(const NextInitialTime: Cardinal; const AGapMs: Cardinal): Cardinal;
begin
  Result := NextInitialTime - AGapMs;
end;

// -----------------------------------------------------------------------------

function AutomaticDurations(const Text: String; const Duration, msPerChar,
  msPerWord, msPerLine: Cardinal; const Mode: TAutomaticDurationMode): Cardinal;
var
  pc, pw,
  pl, nd: Cardinal;
begin
  Result := Duration;

  pc := UTF8Length(Text);
  pw := WordCount(Text);
  pl := LineCount(Text);
  nd := (pc * msPerChar) + (pw * msPerWord) + (pl * msPerLine);

  case Mode of
    dmAlwaysNew: Result := nd;
    dmIfGreater: if nd > Duration then Result := nd;
    dmIfSmaller: if nd < Duration then Result := nd;
  end;
end;

// -----------------------------------------------------------------------------

procedure ShiftTime(const InitialTime, FinalTime, Delta: Integer;
  out NewInitialTime, NewFinalTime: Integer);
begin
  NewInitialTime := InitialTime + Delta;
  NewFinalTime   := FinalTime   + Delta;

  if NewInitialTime < 0 then NewInitialTime := 0;
  if NewFinalTime   < 0 then NewFinalTime   := 0;
end;

// -----------------------------------------------------------------------------

procedure ShiftTimeRelative(const InitialTime, FinalTime, TargetTime, VideoTime: Integer;
  out NewInitialTime, NewFinalTime: Integer);
var
  Delta: Integer;
begin
  Delta := TargetTime - VideoTime;
  ShiftTime(InitialTime, FinalTime, Delta, NewInitialTime, NewFinalTime);
end;

// -----------------------------------------------------------------------------

procedure RoundFramesValue(const InitialTime, FinalTime: Integer; const AFPS: Single; out NewInitialTime, NewFinalTime: Integer; const SMPTE: Boolean = False);
begin
  // the times are real also in SMPTE (see TimecodeLabelToMS): the frames
  // are the ones of AFPS (23.976, 29.97...) as they are. Before, x1.001 and
  // /1.001 here rounded them to the frames of the nominal rate (24, 30), that
  // are not frames of the video (almost every time moved up to half a frame)
  //if SMPTE then ...
  begin
    NewInitialTime := RoundTimeWithFrames(InitialTime, AFPS);
    NewFinalTime   := RoundTimeWithFrames(FinalTime, AFPS);
  end;
end;

// -----------------------------------------------------------------------------

function RoundTimeValue(const ATimeValue, AFactor: Integer; const ARoundUp: Boolean = False): Cardinal;
var
  ModValue : Integer;
begin
  ModValue := ATimeValue mod AFactor;

  if (ModValue > 0) and (ARoundUp or (ModValue >= AFactor div 2)) then
    ModValue := ModValue - AFactor;

  Result := ATimeValue - ModValue;
end;

// -----------------------------------------------------------------------------

{ Texts }

// -----------------------------------------------------------------------------

function TRegExReplaceSpaces.ReplaceSpaces(ARegExpr: TRegExpr): RegExprString;
begin
  Result := ReplaceString(ARegExpr.Match[0], ' ', '');
end;

// -----------------------------------------------------------------------------

function FixTags(const Text: String; const StartTag, EndTag: Char): String;

  function RemoveSpaces(const S: String): String;
  var
    rs : TRegExReplaceSpaces;
  begin
    with TRegExpr.Create('({.+})') do
    try
      ModifierG := False;
      Result := Replace(S, @rs.ReplaceSpaces);
    finally
      Free;
    end;
  end;

begin
  Result := RemoveSpaces(Text); //Result := ReplaceRegExpr(Format('\s+(?=[^%s%s]*\%s)', [StartTag, EndTag, EndTag]), Text, '', [rroModifierG]);
  if (StartTag = '{') and (EndTag = '}') then
    Result := RemoveInvalidTags(Result);
  Result := FixIncompleteTags(Result, StartTag, EndTag);
end;

// -----------------------------------------------------------------------------

function IsValidASSTag(const ATag: String): Boolean;
const
  Num  = '-?\d+(\.\d+)?';
  UNum = '\d+(\.\d+)?';
  Hex  = '&H?[0-9A-Fa-f]{1,8}&?'; // Tero writes \c&BBGGRR& without the H
begin
  // ATag is a single override tag without the leading backslash, e.g. "i1",
  // "an8", "c&H00FF00&", "pos(10,20)"
  Result := ExecRegExpr('^(' +
    '[ius][01]|b([01]|[1-9]00)' +                         // styles
    '|an[1-9]|a(1[01]?|[235679])' +                       // alignment
    '|[1-4]?c(' + Hex + ')?' +                            // colors
    '|alpha(' + Hex + ')?|[1-4]a' + Hex +                 // alpha
    '|fn.+|fs[+-]?' + UNum + '|fe\d+' +                   // font
    '|fsc[xy]?' + UNum + '|fsp' + Num +                   // scale/spacing
    '|fr[xyz]?' + Num + '|fa[xy]' + Num +                 // rotation/shearing
    '|[xy]?(bord|shad)' + Num + '|be' + UNum + '|blur' + UNum +
    '|q[0-3]|r.*|p\d+|pbo' + Num +
    '|(k|K|kf|ko)\d+' +                                   // karaoke
    '|(pos|org|move|fad|fade|i?clip|t)\(.*\)' +           // functions
    ')$', ATag);
end;

// -----------------------------------------------------------------------------

function RemoveInvalidTags(const Text: String): String;
var
  i, p, Depth, BlockEnd : Integer;
  Block, Tag, NewBlock  : String;

  procedure AddTag;
  begin
    if not Tag.IsEmpty and IsValidASSTag(Tag) then
      NewBlock := NewBlock + '\' + Tag;
    Tag := '';
  end;

begin
  // Only override blocks ({\...}) are checked, other {...} are comments.
  // Unknown tags or tags with invalid arguments (e.g. {\i2}) are removed, and
  // so are the blocks that become empty.
  Result := '';
  i := 1;
  while i <= Text.Length do
  begin
    BlockEnd := 0;
    if (Text[i] = '{') and (i < Text.Length) and (Text[i+1] = '\') then
      BlockEnd := PosEx('}', Text, i+1);

    if BlockEnd = 0 then
    begin
      Result := Result + Text[i];
      Inc(i);
      Continue;
    end;

    Block    := Copy(Text, i+1, BlockEnd-i-1);
    NewBlock := '';
    Tag      := '';
    Depth    := 0;
    for p := 1 to Block.Length do
    begin
      if (Block[p] = '\') and (Depth = 0) then
        AddTag
      else
      begin
        if Block[p] = '(' then
          Inc(Depth)
        else if (Block[p] = ')') and (Depth > 0) then
          Dec(Depth);
        Tag := Tag + Block[p];
      end;
    end;
    AddTag;

    if not NewBlock.IsEmpty then
      Result := Result + '{' + NewBlock + '}';

    i := BlockEnd + 1;
  end;
end;

// -----------------------------------------------------------------------------

function HasInvalidTags(const Text: String): Boolean;
begin
  Result := RemoveInvalidTags(Text) <> Text;
end;

// -----------------------------------------------------------------------------

function FixIncompleteTags(const Text: String; const StartTag: Char = '{'; const EndTag: Char = '}'): String;
type
  TTagPos = record
    Pos, Len : Integer;
    Name     : String;
  end;
  TTagPosArray = array of TTagPos;
var
  Opened,
  Deletes : TTagPosArray;
  Num     : String;
  p, TagLen : Integer;
  Prefix,
  Suffix  : String;
  Name    : String;
  i, x    : Integer;
  Tmp     : TTagPos;

  procedure Add(var AList: TTagPosArray; const APos, ALen: Integer; const AName: String);
  begin
    SetLength(AList, Length(AList)+1);
    AList[High(AList)].Pos  := APos;
    AList[High(AList)].Len  := ALen;
    AList[High(AList)].Name := AName;
  end;

  function IsAtEnd(const APos, ALen: Integer): Boolean;
  begin
    Result := (APos + ALen - 1) >= Text.Length;
  end;

begin
  // Balances single toggle tags ({\i1}...{\i0}, also b (incl. weights), u, s):
  // - an opening tag never closed gets its closing tag appended, or is
  //   removed if nothing follows it
  // - a closing tag never opened gets its opening tag prepended if it is at
  //   the end of the text, otherwise it is removed
  // Positions refer to the original text and all edits are applied at the
  // end, so an edit doesn't shift the positions of the next ones.
  Result := Text;
  if Text.IsEmpty then Exit;

  Opened  := NIL;
  Deletes := NIL;
  Prefix  := '';
  Suffix  := '';

  // byte scan (not TRegExpr, whose positions are in UTF-16 chars)
  p := 1;
  while p <= Text.Length - 4 do
  begin
    TagLen := 0;
    if (Text[p] = StartTag) and (Text[p+1] = '\') and (Text[p+2] in ['i', 'b', 'u', 's']) then
    begin
      Num := '';
      x := p + 3;
      while (x <= Text.Length) and (Text[x] in ['0'..'9']) and (Num.Length < 3) do
      begin
        Num := Num + Text[x];
        Inc(x);
      end;
      if not Num.IsEmpty and (x <= Text.Length) and (Text[x] = EndTag) then
        TagLen := x - p + 1;
    end;

    if TagLen = 0 then
    begin
      Inc(p);
      Continue;
    end;

    Name := Text[p+2];
    x := -1;
    for i := High(Opened) downto 0 do
      if Opened[i].Name = Name then
      begin
        x := i;
        Break;
      end;

    if Num <> '0' then
    begin
      if x = -1 then // an already open tag is left as it is
        Add(Opened, p, TagLen, Name);
    end
    else if x > -1 then
      System.Delete(Opened, x, 1)
    else if IsAtEnd(p, TagLen) then
      Prefix := Prefix + StartTag + '\' + Name + '1' + EndTag
    else
      Add(Deletes, p, TagLen, Name);

    Inc(p, TagLen);
  end;

  for i := High(Opened) downto 0 do
    if IsAtEnd(Opened[i].Pos, Opened[i].Len) then
      Add(Deletes, Opened[i].Pos, Opened[i].Len, Opened[i].Name)
    else
      Suffix := Suffix + StartTag + '\' + Opened[i].Name + '0' + EndTag;

  // delete from the end so the positions stay valid
  for i := 1 to High(Deletes) do
  begin
    x := i;
    while (x > 0) and (Deletes[x-1].Pos < Deletes[x].Pos) do
    begin
      Tmp          := Deletes[x-1];
      Deletes[x-1] := Deletes[x];
      Deletes[x]   := Tmp;
      Dec(x);
    end;
  end;
  for i := 0 to High(Deletes) do
    System.Delete(Result, Deletes[i].Pos, Deletes[i].Len);

  Result := Prefix + Result + Suffix;
end;

// -----------------------------------------------------------------------------

function CleanupTags(const Text: String; const Tags: Array of String; const StartTag: Char = '{'; const EndTag: Char = '}'): String;
var
  i : Integer;
  sTag, eTag: String;
begin
  Result := Text;
  if Result.IsEmpty or (Length(Tags) = 0) then Exit;

  for i := 0 to Length(Tags)-1 do
  begin
    Result := ReplaceRegExpr(
      Format('(%s\\%s1%s)([\s\S]*?)(%s\\%s0%s)(\s*)\1([\s\S]*?)\3', [StartTag, Tags[i], EndTag, StartTag, Tags[i], EndTag]),
      Result,
      '$1$2$4$5$3',
      [rroModifierI, rroModifierG, rroModifierM, rroUseSubstitution]);
  end;

  //
  for i := 0 to Length(Tags)-1 do
  begin
    sTag := Format('%s\%s1%s', [StartTag, Tags[i], EndTag]);
    eTag := Format('%s\%s0%s', [StartTag, Tags[i], EndTag]);

    while Result.Contains(sTag+sTag) and Result.Contains(eTag+eTag) do
      Result := StringsReplace(Result, [sTag+sTag, eTag+eTag], [sTag, eTag], [rfReplaceAll]);
  end;
end;

// -----------------------------------------------------------------------------

function RemoveUnnecessaryDots(Text: String): String;
begin
  while UTF8Pos('....', Text) > 0 do UTF8Delete(Text, UTF8Pos('....', Text), 1);
  Result := Text;
end;

// -----------------------------------------------------------------------------

function RemoveUnnecessarySpaces(const Text: String; const BreakChar: String = sLineBreak): String;
var
  v1, v2: String;
begin
  Result := Trim(Text);
  v1 := ' ' + BreakChar;
  v2 := BreakChar + ' ';

  while AnsiContainsText(Result, '  ') do Result := ReplaceString(Result, '  ', ' ');
  while AnsiContainsText(Result, v1) do Result := ReplaceString(Result, v1, BreakChar);
  while AnsiContainsText(Result, v2) do Result := ReplaceString(Result, v2, BreakChar);
  if AnsiEndsText(BreakChar, Result) then SetLength(Result, Result.Length - BreakChar.Length); // bytes, not UTF8Length: it cut a char in two
  if AnsiStartsText(BreakChar, Result) then Delete(Result, 1, BreakChar.Length);
end;

// -----------------------------------------------------------------------------

function HasProhibitedChars(Text, Chars: String): Boolean;
var
  split: TStringList;
  i: Integer;
begin
  Result := False;
  if (Text <> '') and (Chars <> '') then
  begin
    Text  := LowerCase(Text);
    Chars := LowerCase(Chars);
    split := TStringList.Create;
    try
      SplitRegExpr('\,', Chars, split);
      for i := 0 to split.Count-1 do
      begin
        if AnsiContainsText(Text, split[i]) then
        begin
          Result := True;
          Break;
        end;
      end;
    finally
      split.Free;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function HasTooLongLine(Text: String; const MaxChars: Integer = 42): Boolean;
var
  PosEnter : Integer;
  EnterLen : Integer;
begin
  Result   := False;
  EnterLen := UTF8Length(sLineBreak);
  PosEnter := UTF8Pos(sLineBreak, Text);
  while PosEnter > 0 do
  begin
    if PosEnter-1 > MaxChars then
    begin
      Result := True;
      Exit;
    end;
    Text     := UTF8Copy(Text, PosEnter + EnterLen, UTF8Length(Text)-PosEnter);
    PosEnter := UTF8Pos(sLineBreak, Text);
  end;
  Result := UTF8Length(Text) > MaxChars;
end;

// -----------------------------------------------------------------------------

function SmartLineAdjust(Text: String; const ChrsPerLine: Integer; const BreakChar: String = sLineBreak): String;
var
  i : Integer;
  s : TStringList;
begin
  Result := Text;
  if Text.IsEmpty or (UTF8Length(Text) <= ChrsPerLine) then Exit;

  Text := RemoveUnnecessarySpaces(Text, BreakChar);

  // try to break dialogs: only a text that starts with a dash and has another
  // one after a space ("- Yes. - No."), not every hyphen ("Co-starring" or
  // "well-known" aren't dialogs)
  if String(ReplaceRegExpr('^(\{[^}]*\})+', Text, '', False)).StartsWith('-') and
    ExecRegExpr('\s(\{[^}]*\})*-', Text) then
  begin
    s := TStringList.Create;
    try
      s.SkipLastLineBreak := True;
      s.Text := ReplaceRegExpr('\s+((\{[^}]*\})*-)', Text, #10 + '$1', True);
      Result := '';
      for i := 0 to s.Count-1 do
        if not Trim(s[i]).IsEmpty then
        begin
          if Result = '' then
            Result := Trim(s[i])
          else
            Result := Result + BreakChar + Trim(s[i]);
        end;

      Result := RemoveUnnecessarySpaces(Result, BreakChar);
    finally
      s.Free;
    end;
  end
  else
    Result := UWSystem.StrUtils.WrapText(Text, ChrsPerLine);
end;

// -----------------------------------------------------------------------------

function AutoBreakSubtitle(Text: String; const ChrsPerLine: Integer; const BreakChar: String = sLineBreak; const UnbreakBefore: Boolean = True): String;
begin
  if UnbreakBefore then Text := UnbreakSubtitles(Text, BreakChar, True);
  Result := SmartLineAdjust(Text, ChrsPerLine, BreakChar);
end;

// -----------------------------------------------------------------------------

function UnbreakSubtitles(const Text: String; const BreakChar: String = sLineBreak; const UnbreakDialog: Boolean = False): String;
var
  AllLines : Array of String;
  Line : Integer = 0;
begin
  if Pos(BreakChar, Text) = 0 then
    Exit(Text);

  if (Pos('-', Text) = 0) or UnbreakDialog then
    Exit(ReplaceString(Text, BreakChar, ' '));

  AllLines := Text.Split([BreakChar]);
  Result := AllLines[0];

 for Line := 1 to High(AllLines) do
   if UTF8LeftStr(AllLines[Line], 1)= '-' then
     Result := Result + BreakChar + AllLines[Line]
   else
     Result := Result + ' ' + AllLines[Line];
end;

// -----------------------------------------------------------------------------

function UnbreakSubtitlesIfLessThanChars(const Text: String; const MaxChars: Integer; const BreakChar: String = sLineBreak): String;
var
  x: Integer;
begin
  x := UTF8Pos(BreakChar, Text);
  if (x > 0) and (not Text.StartsWith('-')) and (UTF8Length(ReplaceRegExpr('{(.*?)}', UnbreakSubtitles(Text, BreakChar), '', True)) <= MaxChars) and (not Copy(Text, x+BreakChar.Length).StartsWith('-')) then
    Result := UnbreakSubtitles(Text, BreakChar)
  else
    Result := Text;
end;

// -----------------------------------------------------------------------------

//LeadCharsPrimary - the main characters that needs to me removed. Only its FIRST occurence is removed
//LeadCharsSecondary - some other characters that shall be removed, like leading sapces. All leading occurences are removed
function RemoveLeadingChar(const Text: String; const LeadCharsPrimary: array of String; const LeadCharsSecondary: array of String): String;
var
  IsLeadChar : Boolean = False;
  CharIndex : integer = 1;
  LeadIndex : integer = 0;
  LastLead : integer = 0;
  LeadChar : String = '';
  IsPrimary : Boolean = False;
  PrimaryFound : Boolean = False;
begin
  Result := Text;
  if Length(LeadCharsPrimary) = 0 then exit;
  if (Text = '') then exit;
  for CharIndex:= 1 to UTF8Length(Result) do
  begin
    IsLeadChar := False;
    for LeadIndex := 0 to (high (LeadCharsPrimary) + Length(LeadCharsSecondary)) do
    begin
      IsPrimary := (LeadIndex < Length(LeadCharsPrimary));
      LeadChar := SysUtils.BoolToStr(IsPrimary,LeadCharsPrimary[LeadIndex],LeadCharsSecondary[LeadIndex - Length(LeadCharsPrimary)]);
      if (LeadChar = UTF8Copy(Result,CharIndex,1)) then
      begin
        IsLeadChar := True;
        if (IsPrimary = True) and (PrimaryFound = True) then begin IsLeadChar := False; break; end;
        inc(LastLead);
        if (IsPrimary = True) then PrimaryFound := True;
      end; //LeadChar
    end; //for LeadIndex
    if (IsLeadChar = False) then break;
  end; //for CharIndex
  if (LastLead < 1) then exit;
  Result := UTF8Copy(Result,LastLead + 1,MaxInt);
end;

// -----------------------------------------------------------------------------

function DivideLines(Text: String; const InitialTime, FinalTime: Cardinal; const AddDots: Boolean = False; const ChrsPerLine: Integer = 43; const Gap: Integer = 833; const BreakChar: String = sLineBreak; const Ellipsis: String = '...'): String;
var
  s: TStringList;
  i, startt, endt, duration, N: Integer;
  str: String;
  TotalTime: Integer;
  GapReal: Integer;
begin
  Result := '';
  s := TStringList.Create;
  try
    s.SkipLastLineBreak := True;
    SplitRegExpr('\'+BreakChar, Text, s);
    if s.Count <= 1 then
    begin
      Text := AutoBreakSubtitle(Text, ChrsPerLine, BreakChar, False);
      SplitRegExpr('\'+BreakChar, Text, s);
      if s.Count <= 1 then Exit;
    end;

    N := s.Count;
    if N = 0 then Exit;

    TotalTime := Integer(FinalTime) - Integer(InitialTime);
    if TotalTime < 0 then TotalTime := 0;

    if N = 1 then
    begin
      duration := TotalTime;
      GapReal := 0;
    end
    else
    begin
      // with Cardinal, an entry shorter than the gaps gave a negative
      // duration that wrapped around: parts of hours. Now, without room for
      // the gaps, the parts go one after the other
      duration := (TotalTime - (N - 1) * Gap) div N;
      if duration < 1 then
      begin
        duration := Max(1, TotalTime div N);
        GapReal  := 0;
      end
      else
        GapReal := (TotalTime - N * duration) div (N - 1);
    end;

    startt := InitialTime;

    for i := 0 to N - 1 do
    begin
      if i = N - 1 then
        endt := FinalTime
      else
        endt := startt + duration;

      str := s[i];
      if AddDots and (i = 0) and not AnsiEndsText(',', str) and not AnsiEndsText('.', str) then
        str := str + Ellipsis
      else if AddDots and (i > 0) then
        str := Ellipsis + str;

      Result := Result + Format('%d||%d||%s||', [startt, endt, str]);

      if i < N - 1 then
        startt := endt + GapReal;
    end;
  finally
    s.Free;
  end;
end;

// -----------------------------------------------------------------------------

function DivideLinesAtPosition(Text: String; const InitialTime, FinalTime, Position: Cardinal; const Gap: Integer = 833): String;
var
  sl : TStringList;
  i, ft, duration : Cardinal;
begin
  Result := '';
  sl := TStringList.Create;
  try
    if (Position = 0) or (Position >= UTF8Length(Text)) then Exit;

    sl.Add(UTF8Copy(Text, 1, Position).Trim);
    sl.Add(UTF8Copy(Text, Position+1, UTF8Length(Text)-Position).Trim);

    duration := (FinalTime - InitialTime) div sl.Count;
    ft       := InitialTime + duration;

    Result := Format('%d||%d||%s||', [InitialTime, ft, sl[0]]);

    for i := 1 to sl.Count - 1 do
    begin
      ft := ft + Gap;
      Result := Format('%s%d||%d||%s||', [Result, ft + 1, ft + duration, sl[i]]);
      ft := ft + duration;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function ReverseText(Text: String): String;
begin
  // TODO: Fix tags, etc
  Result := UTF8ReverseString(Text);
end;

// -----------------------------------------------------------------------------

function FixRTLPunctuation(const Text: String; const Delimiter: String = sLineBreak): String;
const
  SpecialChars = '.,:;''()-?!+=*&$^%#@~`" /';

var
  Posit : Integer;
  A,B   : String;

  function FixSubString(const Sub: String): String;
  var
    Prefix : String;
    Suffix : String;
    Temp   : String;
    P,I    : Integer;
  begin
    Temp   := Sub;
    Prefix := '';
    Suffix := '';
    I      := 1;
    if Temp = '' then
    begin
      Result := '';
      exit;
    end;

    P := UTF8Pos(Temp[i], SpecialChars);
    while P <> 0 do
    begin
      Prefix := Prefix + Temp[i];
      Temp   := UTF8Copy(Temp, 2, UTF8Length(Temp)-2);
      if Temp = '' then
        P := 0
      else
        P := UTF8Pos(Temp[i], SpecialChars);
    end;
    if Suffix = ' -' then Suffix := '- ';

    I := UTF8Length(Temp);
    if Temp = '' then
      P := 0
    else
      P := UTF8Pos(Temp[i], SpecialChars);
    while P <> 0 do
    begin
      Suffix := Suffix + Temp[I];
      Temp   := UTF8Copy(Temp, 1, UTF8Length(Temp));
      i      := UTF8Length(Temp);
      if Temp = '' then
        P := 0
      else
        P := UTF8Pos(Temp[i], SpecialChars);
      end;
    if Prefix = '- ' then Prefix := ' -';

    Result := Suffix + Temp + Prefix;
  end;
begin
  A := Text;
  B := '';
  Posit := UTF8Pos(Delimiter, A);
  while Posit > 0 do
  begin
    B     := B + FixSubString(UTF8Copy(A, 1, Posit-1)) + Delimiter;
    A     := Copy(A, Posit + UTF8Length(Delimiter));
    Posit := UTF8Pos(Delimiter, A);
  end;
  B := B + FixSubString(A);
  Result := B;
end;

// -----------------------------------------------------------------------------

function IsHearingImpaired(const Text: String; const ARoundBrackets: Boolean = True): Boolean;
begin
  // <...> are tags (<i>, <b>...), not hearing impaired text
  if (ARoundBrackets and (Pos('(', Text) > 0) and (Pos(')', Text) > Pos('(', Text))) or
    ((Pos('[', Text) > 0) and (Pos(']', Text) > Pos('[', Text))) or
    (StringCount('♪', Text) > 1) or (StringCount('♫', Text) > 1) then
    Result := True
  else
    Result := False;
end;

// -----------------------------------------------------------------------------

function FixHearingImpaired(const Text: String; const Enter: String = sLineBreak; const ARoundBrackets: Boolean = True): String;

  // Función auxiliar interna para limpiar rangos [...] (...)
  procedure RemoveRange(var Line: String; const OpenChar, CloseChar: String);
  var
    P1, P2: Integer;
  begin
    repeat
      P1 := UTF8Pos(OpenChar, Line);
      if P1 = 0 then Break;

      P2 := UTF8Pos(CloseChar, Line, P1 + 1);
      if P2 = 0 then Break;

      // Detectar si hay dos puntos después del cierre (ej: "[Música]:")
      if (UTF8Length(Line) > P2) and (UTF8Copy(Line, P2 + 1, 1) = ':') then
        UTF8Delete(Line, P1, P2 - P1 + 2)
      else
        UTF8Delete(Line, P1, P2 - P1 + 1);
    until False;
  end;

var
  sl: TStringList;
  i: Integer;
  Line: String;
begin
  Result := '';
  if Text = '' then Exit;

  sl := TStringList.Create;
  try
    // 1. NORMALIZACIÓN DE ENTER
    sl.LineBreak := Enter;
    sl.Text := Text;

    // 2. PROCESAMIENTO
    for i := sl.Count-1 downto 0 do
    begin
      Line := sl[i];

      // Limpieza de etiquetas y símbolos
      if ARoundBrackets then RemoveRange(Line, '(', ')');
      RemoveRange(Line, '[', ']');
      Line := StringReplace(Line, '♪', '', [rfReplaceAll]);
      Line := StringReplace(Line, '♫', '', [rfReplaceAll]);

      // Limpiar espacios dobles residuales
      while Pos('  ', Line) > 0 do
        Line := StringReplace(Line, '  ', ' ', [rfReplaceAll]);

      Line := Trim(Line);

      // CASO A: Si la línea quedó vacía o es solo un guión suelto -> Borrar
      if (Line = '') or (Line = '-') then
      begin
        sl.Delete(i);
        Continue;
      end;

      // CASO B: Si quedó un guión pegado al texto (error de OCR/Rip) -> Separar
      // Ej: "-Hola" -> "- Hola"
      if (UTF8Copy(Line, 1, 1) = '-') and (UTF8Length(Line) > 1) and (UTF8Copy(Line, 2, 1) <> ' ') then
      begin
         UTF8Insert(' ', Line, 2);
      end;

      sl[i] := Line;
    end;

    // 3. CASO C: REGLA DEL HABLANTE SOLITARIO
    // Si tras borrar las líneas de ruidos solo queda 1 línea, y esa línea
    // tiene guión de diálogo, debemos quitarlo.
    if sl.Count = 1 then
    begin
      Line := sl[0];
      if (UTF8Length(Line) > 0) and (UTF8Copy(Line, 1, 1) = '-') then
      begin
        UTF8Delete(Line, 1, 1); // Borrar guión
        sl[0] := Trim(Line);    // Quitar espacio sobrante inicial
      end;
    end;

    // 4. RECONSTRUCCIÓN
    Result := sl.Text.Trim;

    // Si el usuario pidió un 'Enter' específico diferente al del sistema,
    // restauramos ese formato en el resultado final.
    if (Enter <> sLineBreak) then
      Result := StringReplace(Result, sLineBreak, Enter, [rfReplaceAll]);
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function HasRepeatedChar(const Text, RepeatableChars: String): Boolean;
begin
  // work with whole UTF-8 characters (before it compared bytes with char
  // indexes, so nothing was found in lines with accents, ¡, ¿...)
  Result := FixRepeatedChar(Text, RepeatableChars) <> Text;
end;

// -----------------------------------------------------------------------------

function FixRepeatedChar(Text: String; const RepeatableChars: String): String;
var
  p, Len: PtrInt;
  c, Prev, Prev2: String;
begin
  Result := '';
  Prev   := '';
  Prev2  := '';
  p := 1;
  while p <= Length(Text) do
  begin
    Len := UTF8CodepointSize(@Text[p]);
    if Len < 1 then Len := 1;
    c := Copy(Text, p, Len);
    Inc(p, Len);

    // skip a repeated char of the list, except the '//' of an url ('://')
    if (c = Prev) and (Pos(c, RepeatableChars) > 0) and
      not ((c = '/') and (Prev2 = ':')) then
      Continue;

    Result := Result + c;
    Prev2  := Prev;
    Prev   := c;
  end;
end;

// -----------------------------------------------------------------------------

function FixIncompleteOpenedHyphen(const Text: String): String;
var
  sl: TStringList;
  i, c: Integer;
begin
  Result := Text;
  if Result.IsEmpty or (Pos('-', Text) = 0) then Exit;

  sl := TStringList.Create;
  try
    sl.SkipLastLineBreak := True;
    sl.Text := Text;
    c := sl.Count;

    for i := sl.Count-1 downto 0 do
      if sl[i].Trim = '-' then
        sl.Delete(i);

    if c <> sl.Count then
      Result := sl.Text;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function SpacingOfOpeningHyphen(const Text: String; const AddSpace: Boolean): String;
var
  sl, slt : TStringList;
  i, x : Integer;
  s : String;
begin
  Result := Text;
  if Result.IsEmpty or (Result.Length < 3) then Exit;

  sl := TStringList.Create;
  try
    slt := TStringList.Create;
    try
      sl.SkipLastLineBreak := True;
      slt.SkipLastLineBreak := True;
      sl.Text  := ReplaceRegExpr('\{.*?\}', Text, '', True); // text without tags
      slt.Text := Text; // normal text

      for i := 0 to sl.Count-1 do
        if sl[i].StartsWith('-') then
        begin
          s := slt[i];
          x := Pos('-', s)+1;
          if AddSpace then
          begin
            if s[x] <> ' ' then
              Insert(' ', s, x);
          end
          else
          begin
            while s[x] = ' ' do //if s[x] = ' ' then
              Delete(s, x, 1);
          end;
          slt[i] := s;
        end;

        Result := slt.Text;
    finally
      slt.Free;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function FixInterrobang(Text: String): String;
begin
  Result := Text.Replace('!?', '?!', [rfReplaceAll]);
end;

// -----------------------------------------------------------------------------

function RemoveSpacesWithinCustomBrackets(const Text: String; const OpenBracket, CloseBracket: String): String;
var
  x, b1, b2, l: Integer;
  s : String;
begin
  Result := Text;

  x := 1;
  while x > 0 do
  begin
    b1 := UTF8Pos(OpenBracket, Result, x);
    b2 := UTF8Pos(CloseBracket, Result, b1);

    if (b1 = 0) or (b2 = 0) then Exit;

    x := b2+1;
    b1 += 1;

    l := b2-b1;
    s := UTF8Copy(Result, b1, l);
    UTF8Delete(Result, b1, l);
    UTF8Insert(s.Trim, Result, b1);
  end;
end;

// -----------------------------------------------------------------------------

function RemoveSpacesWithinBrackets(const Text: String): String;
begin
  Result := RemoveSpacesWithinCustomBrackets(Text, '[', ']');
  Result := RemoveSpacesWithinCustomBrackets(Result, '(', ')');
end;

// -----------------------------------------------------------------------------

function IsTagStart(const Text: String; const Index: Integer; out AEnd: Integer): Boolean;
var
  i: Integer;
begin
  // <i>, </font>, <font color="..">, {\an8}, {\pos(10,20)}: not brackets
  Result := False;
  AEnd   := 0;
  if Index >= Length(Text) then Exit;

  if Text[Index] = '<' then
  begin
    i := Index+1;
    if Text[i] = '/' then Inc(i);
    if (i > Length(Text)) or not (Text[i] in ['a'..'z', 'A'..'Z']) then Exit;
    while (i <= Length(Text)) and not (Text[i] in ['<', '>', #10, #13]) do Inc(i);
    Result := (i <= Length(Text)) and (Text[i] = '>');
  end
  else if (Text[Index] = '{') and (Text[Index+1] = '\') then
  begin
    i := Index+2;
    while (i <= Length(Text)) and not (Text[i] in ['{', '}', #10, #13]) do Inc(i);
    Result := (i <= Length(Text)) and (Text[i] = '}');
  end;

  if Result then AEnd := i;
end;

// -----------------------------------------------------------------------------

function IsWordByte(const C: Char): Boolean;
begin
  // UTF-8 bytes of non ascii chars are taken as letters (á, ñ, ü...)
  Result := C in ['a'..'z', 'A'..'Z', '0'..'9', #128..#255];
end;

// -----------------------------------------------------------------------------

function QuoteOpensAfter(const APrev: String): Boolean;
const
  OpenAfter: array[0..15] of String = ('', ' ', #9, #10, #13, '(', '[', '-', '>',
    '—', '–', '¿', '¡', '“', '‘', '«');
var
  k: Integer;
begin
  // a quote after these chars opens, otherwise it closes
  for k := 0 to High(OpenAfter) do
    if APrev = OpenAfter[k] then Exit(True);
  Result := (APrev = '„') or (APrev = '‚');
end;

// -----------------------------------------------------------------------------

function LastUTF8Char(const AText: String; const AEnd: Integer): String;
var
  p: Integer;
begin
  // the whole utf-8 char ending at AEnd
  p := AEnd;
  while (p > 1) and (AText[p] in [#128..#191]) do Dec(p);
  if (p < 1) or (AEnd < 1) then
    Result := ''
  else
    Result := Copy(AText, p, AEnd-p+1);
end;

// -----------------------------------------------------------------------------

function SmartQuoteChar(const ATextBefore: String; const AQuote: Char; const AStyle: Integer): String;
var
  st: TQuoteStyle;
  i, x: Integer;
  prev: String;

  function CountOf(const ASub: String): Integer;
  var
    p: Integer;
  begin
    Result := 0;
    p := Pos(ASub, ATextBefore);
    while p > 0 do
    begin
      Inc(Result);
      p := PosEx(ASub, ATextBefore, p+Length(ASub));
    end;
  end;

begin
  // the quote to type after ATextBefore (smart quotes while typing), straight
  // inside a tag (<font color="red">)
  Result := AQuote;
  if (AStyle <= 0) or (AStyle > High(QuoteStyles)) then Exit;
  i := 1;
  while i <= Length(ATextBefore) do
  begin
    if IsTagStart(ATextBefore, i, x) then
      i := x+1
    else if (ATextBefore[i] = '<') and (i < Length(ATextBefore)) and (ATextBefore[i+1] in ['a'..'z', 'A'..'Z', '/']) and
      (Pos('>', Copy(ATextBefore, i, MaxInt)) = 0) then
      Exit // an open tag
    else if (ATextBefore[i] = '{') and (i < Length(ATextBefore)) and (ATextBefore[i+1] = '') and
      (Pos('}', Copy(ATextBefore, i, MaxInt)) = 0) then
      Exit
    else
      Inc(i);
  end;

  st   := QuoteStyles[AStyle];
  prev := LastUTF8Char(ATextBefore, Length(ATextBefore));
  if AQuote = '"' then
  begin
    if QuoteOpensAfter(prev) then Result := st.DOpen else Result := st.DClose;
  end
  else if (prev <> '') and IsWordByte(prev[1]) then
  begin
    // ends an open single quote (‚go‘), or don't, dogs'
    if (st.SOpen <> st.SClose) and (CountOf(st.SOpen) > CountOf(st.SClose)) then
      Result := st.SClose
    else
      Result := '’';
  end
  else if QuoteOpensAfter(prev) then
    Result := st.SOpen
  else
    Result := st.SClose;
end;

// -----------------------------------------------------------------------------

function StraightToCurlyQuotes(const Text: String; const AStyle: Integer = 1): String;
var
  i, x, l: Integer;
  prev: String;
  st: TQuoteStyle;
  OpenSingles: Integer;

  function PrevChar(const AIndex: Integer): String;
  var
    p: Integer;
  begin
    // the whole utf-8 char before AIndex
    p := AIndex-1;
    while (p > 1) and (Text[p] in [#128..#191]) do Dec(p);
    if p < 1 then
      Result := ''
    else
      Result := Copy(Text, p, AIndex-p);
  end;

  function IsOpening(const AIndex: Integer): Boolean;
  var
    p, e, t: Integer;
  begin
    // by position, so it works when the quote starts in an entry and ends in
    // another one. The tags before it don't count: "<i>Hello</i>" closed
    // with an opening one (the > of the tag opened it)
    p := AIndex;
    prev := PrevChar(p);
    while (prev = '>') or (prev = '}') do
    begin
      e := p-1;
      while (e > 1) and not (Text[e] in ['<', '{']) do Dec(e);
      if (Text[e] in ['<', '{']) and IsTagStart(Text, e, t) and (t = p-1) then
      begin
        p := e;
        prev := PrevChar(p);
      end
      else
        Break;
    end;
    Result := QuoteOpensAfter(prev);
    // nothing to quote after it (the end, a space, punctuation): it closes,
    // also after a dash that would open it ("Wait-", "I was—"). Not a dot
    // after it: "...yes" is quoted
    if Result and ((AIndex = l) or (Text[AIndex+1] in [' ', #9, #10, #13, ',', ';', ':', '!', '?', ')', ']'])) then
      Result := False;
  end;

  function IsElision(const AFrom: Integer): Boolean;
  const
    // words that start with an apostrophe ('em, 'cause...), the start of a
    // quote otherwise
    Elisions: array[0..21] of String = ('em', 'til', 'till', 'cause', 'cos',
      'coz', 'bout', 'round', 'n', 'twas', 'tis', 'twere', 'tween', 'neath',
      'nother', 'kay', 'sup', 'scuse', 'fraid', 'member', 'cept', 'nuff');
  var
    k, e: Integer;
    w: String;
  begin
    k := AFrom;
    while (k <= l) and IsWordByte(Text[k]) do Inc(k);
    w := LowerCase(Copy(Text, AFrom, k-AFrom));
    // '90s, '06
    if (w <> '') and (w[1] in ['0'..'9']) then Exit(True);
    for e := 0 to High(Elisions) do
      if w = Elisions[e] then Exit(True);
    Result := False;
  end;

  function HasClosingSingle(const AFrom: Integer): Boolean;
  var
    k: Integer;
  begin
    // a ' ending a word or after punctuation, not an apostrophe (don't)
    Result := False;
    for k := AFrom to l do
      if (Text[k] = '''') and (k > 1) and (IsWordByte(Text[k-1]) or (Text[k-1] in ['.', ',', '!', '?', ';', ':'])) and
        ((k = l) or not IsWordByte(Text[k+1])) then
        Exit(True);
  end;

begin
  if (AStyle <= 0) or (AStyle > High(QuoteStyles)) then
    st := QuoteStyles[1]
  else
    st := QuoteStyles[AStyle];
  Result := '';
  OpenSingles := 0;
  l := Length(Text);
  i := 1;
  while i <= l do
  begin
    // tags as they are, <font color="red">
    if IsTagStart(Text, i, x) then
    begin
      Result += Copy(Text, i, x-i+1);
      i := x+1;
      Continue;
    end;

    if Text[i] = '"' then
    begin
      if IsOpening(i) then
        Result += st.DOpen
      else
        Result += st.DClose;
    end
    else if Text[i] = '''' then
    begin
      if (i > 1) and IsWordByte(Text[i-1]) then
      begin
        // ends a quote (‚go‘) or don't, dogs'
        if (OpenSingles > 0) and ((i = l) or not IsWordByte(Text[i+1])) then
        begin
          Result += st.SClose;
          Dec(OpenSingles);
        end
        else
          Result += '’';
      end
      else if (i < l) and IsWordByte(Text[i+1]) and IsOpening(i) then
      begin
        // starts a quote or an elision ('em, '90s). Without its closing one
        // in this entry it is a quote too, that ends in another entry
        // ('Why has my reason... in a line and the rest in the next ones),
        // unless the word is an elision: before it was always '’'
        if HasClosingSingle(i+2) or not IsElision(i+1) then
        begin
          Result += st.SOpen;
          Inc(OpenSingles);
        end
        else
          Result += '’';
      end
      else if IsOpening(i) then
        Result += ''''
      else
        Result += st.SClose; // after punctuation
    end
    else
      Result += Text[i];
    Inc(i);
  end;
end;

// -----------------------------------------------------------------------------

function CurlyToStraightQuotes(const Text: String): String;
begin
  Result := StringsReplace(Text, ['«'#$C2#$A0, #$C2#$A0'»', '‹'#$C2#$A0, #$C2#$A0'›', '«', '»', '“', '”', '„', '‟', '‹', '›', '‘', '’', '‚', '‛'],
    ['"', '"', '''', '''', '"', '"', '"', '"', '"', '"', '''', '''', '''', '''', '''', ''''], [rfReplaceAll]);
end;

// -----------------------------------------------------------------------------

function FixBrackets(const Text: String): String;
var
  BPos: array of Integer; // ( ) [ ] out of tags
  Stack: array of Integer;
  i, x, k, sp: Integer;
  sl: TStringList;
  s: String;
  Changed: Boolean;

  function IsOpen(const C: Char): Boolean;
  begin
    Result := C in ['(', '['];
  end;

  function CloseOf(const C: Char): Char;
  begin
    if C in ['(', ')'] then Result := ')' else Result := ']';
  end;

  function OpenOf(const C: Char): Char;
  begin
    if C in ['(', ')'] then Result := '(' else Result := '[';
  end;

begin
  // only () and [], < and { can be tags
  Result := Text;
  BPos := NIL;
  i := 1;
  while i <= Length(Result) do
  begin
    if IsTagStart(Result, i, x) then
      i := x
    else if Result[i] in ['(', ')', '[', ']'] then
    begin
      SetLength(BPos, Length(BPos)+1);
      BPos[High(BPos)] := i;
    end;
    Inc(i);
  end;
  if BPos = NIL then Exit;

  Stack := NIL;
  SetLength(Stack, Length(BPos));
  sp := 0;
  k  := 0;
  while k <= High(BPos) do
  begin
    i := BPos[k];
    if IsOpen(Result[i]) then
    begin
      Stack[sp] := i;
      Inc(sp);
    end
    else if sp > 0 then
    begin
      // mismatched, (groans] -> (groans)
      Dec(sp);
      if CloseOf(Result[Stack[sp]]) <> Result[i] then
        Result[i] := CloseOf(Result[Stack[sp]]);
    end
    else if (k < High(BPos)) and IsOpen(Result[BPos[k+1]]) and
      ((k+1 = High(BPos)) or IsOpen(Result[BPos[k+2]])) then
    begin
      // switched, ]groans[ -> [groans]
      Result[BPos[k+1]] := CloseOf(Result[i]);
      Result[i] := OpenOf(Result[i]);
      Inc(k);
    end;
    Inc(k);
  end;

  // empty, () or [ ]
  Changed := False;
  sl := TStringList.Create;
  try
    sl.Text := Result;
    for i := sl.Count-1 downto 0 do
    begin
      s := ReplaceRegExpr('[\(\[]\s*[\)\]]', sl[i], '', False);
      if s <> sl[i] then
      begin
        Changed := True;
        s := Trim(ReplaceRegExpr('\s{2,}', s, ' ', False));
        if (s = '') or (s = '-') then
          sl.Delete(i)
        else
          sl[i] := s;
      end;
    end;
    if Changed then
      Result := TrimRight(sl.Text);
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function HasBracketErrors(const Text: String): Boolean;
var
  Stack: String;
  i, x: Integer;
  c: Char;
begin
  // unbalanced, switched, mismatched or empty (), [], {}, <>, valid tags apart
  Result := False;
  Stack  := '';
  i := 1;
  while i <= Length(Text) do
  begin
    c := Text[i];
    if IsTagStart(Text, i, x) then
      i := x
    else if c in ['(', '[', '{', '<'] then
      Stack += c
    else if c in [')', ']', '}', '>'] then
    begin
      if (Stack = '') or (Pos(Stack[Length(Stack)] + c, '()[]{}<>') = 0) then Exit(True);
      if (i > 1) and (Text[i-1] = Stack[Length(Stack)]) then Exit(True); // empty
      Delete(Stack, Length(Stack), 1);
    end;
    Inc(i);
  end;
  Result := Stack <> '';
end;

// -----------------------------------------------------------------------------

{ DrawASSText }

// -----------------------------------------------------------------------------

function BGRHex2Color(Value: String): TColor;
begin
  Result := 0;

  if Value <> '' then
    Result := LCLIntf.RGB(StrToInt('$'+Copy(Value, 5, 2)),
                  StrToInt('$'+Copy(Value, 3, 2)),
                  StrToInt('$'+Copy(Value, 1, 2)));
end;

// -----------------------------------------------------------------------------

procedure DrawASSText(const ACanvas: TCanvas; const ARect: TRect; Text: String);

  function CloseTag(const ATag: String): String;
  begin
    Result := Concat('0', ATag);
  end;

  function GetTagValue(const ATag: String; out TagID: String): String;
  var
    p, px: Integer;
  begin
    Result := '';
    TagID  := '';

    // color
    p := UTF8Pos('&', ATag);
    px := UTF8Pos('&', ATag, p+1);
    if (p > 0) and (px > 0) then
    begin
      TagID := 'c';
      Result := UTF8Copy(ATag, p + 1, px - p - 1);
      if (Result <> '') and (Result[1] in ['H', 'h']) then
        System.Delete(Result, 1, 1);
      if Length(Result) > 6 then // &HAABBGGRR&, ignore alpha
        Result := Copy(Result, Length(Result)-5, 6);
      Exit;
    end;
    // font name
    p := UTF8Pos('fn', ATag);
    if (p > 0) then
    begin
      TagID := 'fn';
      Result := UTF8Copy(ATag, p + 2, MaxInt);
      Exit;
    end;
    // font size
    p := UTF8Pos('fs', ATag);
    if (p > 0) then
    begin
      TagID := 'fs';
      Result := UTF8Copy(ATag, p + 2, MaxInt);
      Exit;
    end;
    // font encoding
    p := UTF8Pos('fe', ATag);
    if (p > 0) then
    begin
      TagID := 'fe';
      Result := UTF8Copy(ATag, p + 2, MaxInt);
      Exit;
    end;
  end;

var
  x, y, idx, p,
  CharWidth,
  MaxCharHeight   : Integer;
  CurrChar        : String;
  Block           : String;
  Tags            : TStringArray;
  i               : Integer;
  PrevFontColour  : TColor;
  NeedBreak       : Boolean;

  procedure ApplyTag(const Tag: String);
  var
    TagTmp, TagTmpX : String;
    TagValue, TagID : String;
  begin
    TagTmp  := UTF8Copy(Tag, 2, 1);
    TagTmpX := UTF8RightStr(Tag, 1);
    if Length(Tag) = 3 then
    begin
      // Starting tags
      if TagTmpX = '1' then
      begin
        if TagTmp = boldTag then
          ACanvas.Font.Style := ACanvas.Font.Style + [TFontStyle.fsBold]
        else if TagTmp = italicTag then
          ACanvas.Font.Style := ACanvas.Font.Style + [TFontStyle.fsItalic]
        else if TagTmp = underlineTag then
          ACanvas.Font.Style := ACanvas.Font.Style + [TFontStyle.fsUnderline]
        else if TagTmp = strikeoutTag then
          ACanvas.Font.Style := ACanvas.Font.Style + [TFontStyle.fsStrikeout]
      end;
      // Closing tags
      if TagTmpX = '0' then
      begin
        if TagTmp = boldTag then
          ACanvas.Font.Style := ACanvas.Font.Style - [TFontStyle.fsBold]
        else if TagTmp = italicTag then
          ACanvas.Font.Style := ACanvas.Font.Style - [TFontStyle.fsItalic]
        else if TagTmp = UnderlineTag then
          ACanvas.Font.Style := ACanvas.Font.Style - [TFontStyle.fsUnderline]
        else if TagTmp = strikeoutTag then
          ACanvas.Font.Style := ACanvas.Font.Style - [TFontStyle.fsStrikeout]
      end;
    end
    else
    // Tags with values
    begin
      if TagTmp = colorTag then
        ACanvas.Font.Color := PrevFontColour;

      TagValue := GetTagValue(Tag, TagID);
      if TagValue <> '' then
      begin
        if TagID = colorTag then
        begin
          PrevFontColour := ACanvas.Font.Color;
          try
            ACanvas.Font.Color := BGRHex2Color(TagValue);
          except
          end;
        end;
      end;
    end;
  end;

begin
  if IsRightToLeftByUCC(Text) then
    Text := ReverseText(Text);

  NeedBreak        := False;
  PrevFontColour   := ACanvas.Font.Color;
  x                := ARect.Left;
  y                := ARect.Top;
  idx              := 1;

  MaxCharHeight := ACanvas.TextHeight('Aj');

  while idx <= UTF8Length(Text) do
  begin
    CurrChar := UTF8Copy(Text, idx, 1);
    // Only an ASS override block ("{\...}") is a tag. Any other text between
    // braces, or a "{" without its closing "}", is drawn as normal text.
    if UTF8CompareStr(CurrChar, startTag) = 0 then
    begin
      p := UTF8Pos(endTag, Text, idx + 1);
      if p > 0 then
      begin
        Block := UTF8Copy(Text, idx + 1, p - idx - 1);
        if (Block <> '') and (Block[1] = '\') then
        begin
          // a block can hold several tags: {\b1\i1\c&H0000FF&}
          Tags := Block.Split(['\']);
          for i := 0 to High(Tags) do
            if Tags[i] <> '' then
              ApplyTag('\' + Tags[i]);

          idx := p + 1;
          Continue;
        end;
      end;
    end;

    // Enter char?
    if CurrChar = #10 then
    begin
      Inc(y, MaxCharHeight);
      x := ARect.Left;
    end
    // Draw the character if it's not a ctrl char
    else if (CurrChar >= #32) then
    begin
      CharWidth := ACanvas.TextWidth(CurrChar);

      if (x + CharWidth > ARect.Right) then // too long line!!
        NeedBreak := True;

      if not NeedBreak and (y < ARect.Bottom) then
      begin
        ACanvas.Brush.Style := bsClear;
        ACanvas.TextOut(x, y, CurrChar);
      end;

      x := x + CharWidth;
      NeedBreak := False;
    end;
    Inc(idx);
  end;
end;

// -----------------------------------------------------------------------------

end.
