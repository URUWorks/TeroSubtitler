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

unit SAMI;

// -----------------------------------------------------------------------------
// SAMI (Synchronized Accessible Media Interchange, Microsoft), .smi
//
// HTML-like: each <SYNC Start=ms> shows its <P Class=..> until the next SYNC;
// a SYNC with only &nbsp; clears the screen. A file can have several
// languages, one class each (<P Class=ENUSCC>, <P Class=ESESCC>): the first
// one of the file is read.
// -----------------------------------------------------------------------------

interface

uses
  Classes, SysUtils, UWSubtitleAPI, UWSubtitleAPI.Formats;

type

  { TUWSAMI }

  TUWSAMI = class(TUWSubtitleCustomFormat)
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

// -----------------------------------------------------------------------------

implementation

uses
  StrUtils, LazUTF8, UWSubtitleAPI.Tags, UWSubtitleAPI.Utils, UWSystem.StrUtils,
  UWSystem.SysUtils;

type
  TSAMISync = record
    Start : Integer;
    Body  : String;
  end;

const
  // the last entry has no SYNC after it to end it
  SAMILastDuration = 2000;

  // names of the entities of Latin-1, from U+00A0
  Latin1Names: array[160..255] of String = (
    'nbsp', 'iexcl', 'cent', 'pound', 'curren', 'yen', 'brvbar', 'sect',
    'uml', 'copy', 'ordf', 'laquo', 'not', 'shy', 'reg', 'macr',
    'deg', 'plusmn', 'sup2', 'sup3', 'acute', 'micro', 'para', 'middot',
    'cedil', 'sup1', 'ordm', 'raquo', 'frac14', 'frac12', 'frac34', 'iquest',
    'Agrave', 'Aacute', 'Acirc', 'Atilde', 'Auml', 'Aring', 'AElig', 'Ccedil',
    'Egrave', 'Eacute', 'Ecirc', 'Euml', 'Igrave', 'Iacute', 'Icirc', 'Iuml',
    'ETH', 'Ntilde', 'Ograve', 'Oacute', 'Ocirc', 'Otilde', 'Ouml', 'times',
    'Oslash', 'Ugrave', 'Uacute', 'Ucirc', 'Uuml', 'Yacute', 'THORN', 'szlig',
    'agrave', 'aacute', 'acirc', 'atilde', 'auml', 'aring', 'aelig', 'ccedil',
    'egrave', 'eacute', 'ecirc', 'euml', 'igrave', 'iacute', 'icirc', 'iuml',
    'eth', 'ntilde', 'ograve', 'oacute', 'ocirc', 'otilde', 'ouml', 'divide',
    'oslash', 'ugrave', 'uacute', 'ucirc', 'uuml', 'yacute', 'thorn', 'yuml');

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

// &amp; &#233; &#xE9; &eacute; ... -> UTF-8. An unknown entity stays as it is.
function SAMIDecodeEntities(const S: String): String;
var
  i, j, Code: Integer;
  E, R: String;
begin
  Result := '';
  i := 1;
  while i <= Length(S) do
  begin
    if S[i] = '&' then
    begin
      j := i + 1;
      while (j <= Length(S)) and (j - i <= 10) and (S[j] <> ';') and (S[j] <> '&') and (S[j] <> ' ') do Inc(j);
      if (j <= Length(S)) and (S[j] = ';') then
      begin
        E := Copy(S, i + 1, j - i - 1);
        R := #0;
        if (E <> '') and (E[1] = '#') then
        begin
          if (Length(E) > 1) and (E[2] in ['x', 'X']) then
            Code := StrToIntDef('$' + Copy(E, 3, MaxInt), -1)
          else
            Code := StrToIntDef(Copy(E, 2, MaxInt), -1);
          if Code > 0 then R := UnicodeToUTF8(Code);
        end
        else if E = 'amp' then R := '&'
        else if E = 'lt' then R := '<'
        else if E = 'gt' then R := '>'
        else if E = 'quot' then R := '"'
        else if E = 'apos' then R := ''''
        else if LowerCase(E) = 'nbsp' then R := ' '
        else
          for Code := Low(Latin1Names) to High(Latin1Names) do
            if Latin1Names[Code] = E then
            begin
              R := UnicodeToUTF8(Code);
              Break;
            end;

        if R <> #0 then
        begin
          Result := Result + R;
          i := j + 1;
          Continue;
        end;
      end;
    end;
    Result := Result + S[i];
    Inc(i);
  end;
end;

// -----------------------------------------------------------------------------

// '&', '<' and '>' of the text, but not the ones of the TS tags ({\c&BBGGRR&})
function SAMIEscape(const S: String): String;
var
  i, j: Integer;
begin
  Result := '';
  i := 1;
  while i <= Length(S) do
  begin
    if (S[i] = '{') and (i < Length(S)) and (S[i+1] = '\') then
    begin
      j := PosEx('}', S, i);
      if j > 0 then
      begin
        Result := Result + Copy(S, i, j - i + 1);
        i := j + 1;
        Continue;
      end;
    end;
    case S[i] of
      '&': Result := Result + '&amp;';
      '<': Result := Result + '&lt;';
      '>': Result := Result + '&gt;';
    else
      Result := Result + S[i];
    end;
    Inc(i);
  end;
end;

// -----------------------------------------------------------------------------

// value of an attribute in a tag ('<SYNC Start=1000 End="2000">'), '' if not
function SAMITagAttr(const ATag, AName: String): String;
var
  L: String;
  p, q: Integer;
begin
  Result := '';
  L := LowerCase(ATag);
  p := Pos(LowerCase(AName), L);
  while p > 0 do
  begin
    // whole name: preceded by a space and followed by '='
    q := p + Length(AName);
    while (q <= Length(L)) and (L[q] = ' ') do Inc(q);
    if (p > 1) and (L[p-1] in [' ', #9, #10, #13]) and (q <= Length(L)) and (L[q] = '=') then
    begin
      Inc(q);
      while (q <= Length(L)) and (L[q] = ' ') do Inc(q);
      if (q <= Length(L)) and (L[q] in ['"', '''']) then
      begin
        p := PosEx(ATag[q], ATag, q + 1);
        if p = 0 then p := Length(ATag);
        Exit(Copy(ATag, q + 1, p - q - 1));
      end;
      p := q;
      while (p <= Length(ATag)) and not (ATag[p] in [' ', #9, #10, #13, '>']) do Inc(p);
      Exit(Copy(ATag, q, p - q));
    end;
    p := PosEx(LowerCase(AName), L, p + 1);
  end;
end;

// -----------------------------------------------------------------------------

// The HTML of a <P> -> text with TS tags: line breaks of the source are spaces,
// <br> is a line break, b/i/u/s/font are kept and the other tags are removed
function SAMIToText(const AHTML: String): String;
var
  S, Tag, LTag: String;
  i, j: Integer;
  L: TStringList;
begin
  S := '';
  i := 1;
  while i <= Length(AHTML) do
  begin
    if AHTML[i] = '<' then
    begin
      j := PosEx('>', AHTML, i);
      if j = 0 then j := Length(AHTML);
      Tag := Copy(AHTML, i, j - i + 1);
      LTag := LowerCase(Tag);
      if (Copy(LTag, 1, 3) = '<br') then
        S := S + #10
      else if (LTag = '<b>') or (LTag = '</b>') or (LTag = '<i>') or (LTag = '</i>') or
        (LTag = '<u>') or (LTag = '</u>') or (LTag = '<s>') or (LTag = '</s>') then
        S := S + LTag
      else if (Copy(LTag, 1, 5) = '<font') or (LTag = '</font>') then
        S := S + Tag;
      i := j + 1;
      Continue;
    end;
    if AHTML[i] in [#9, #10, #13] then
      S := S + ' '
    else
      S := S + AHTML[i];
    Inc(i);
  end;

  // the tags before the entities, so '&lt;i&gt;' stays as text
  S := HTMLTagsToTS(S);
  S := SAMIDecodeEntities(S);

  L := TStringList.Create;
  try
    L.Text := S;
    Result := '';
    for i := 0 to L.Count-1 do
    begin
      if i > 0 then Result := Result + LineEnding;
      Result := Result + Trim(DelSpace1(L[i]));
    end;
  finally
    L.Free;
  end;
  Result := Trim(Result);
end;

// -----------------------------------------------------------------------------

// language of the subtitle -> class and lang of SAMI: 'es-UY' -> ESUYCC, es-UY
procedure SAMILanguage(const ALang: String; out AClass, ALangCode: String);
var
  L: String;
begin
  L := Trim(ALang);
  if L = '' then L := 'en-US';
  if Pos('-', L) = 0 then
  begin
    // the region of the most common ones
    if SameText(L, 'en') then L := 'en-US'
    else if SameText(L, 'es') then L := 'es-ES'
    else if SameText(L, 'pt') then L := 'pt-BR'
    else if SameText(L, 'fr') then L := 'fr-FR'
    else if SameText(L, 'de') then L := 'de-DE'
    else if SameText(L, 'it') then L := 'it-IT';
  end;
  ALangCode := L;
  AClass := UpperCase(ReplaceString(L, '-', '')) + 'CC';
end;

// -----------------------------------------------------------------------------

{ TUWSAMI }

// -----------------------------------------------------------------------------

function TUWSAMI.Name: String;
begin
  Result := IndexToName(Integer(Format));
end;

// -----------------------------------------------------------------------------

function TUWSAMI.Format: TUWSubtitleFormats;
begin
  Result := TUWSubtitleFormats.sfSAMI;
end;

// -----------------------------------------------------------------------------

function TUWSAMI.Extension: String;
begin
  Result := '*.smi;*.sami';
end;

// -----------------------------------------------------------------------------

function TUWSAMI.IsTimeBased: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWSAMI.HasStyleSupport: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWSAMI.IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean;
begin
  Result := Pos('<sami', LowerCase(SubtitleFile[Row])) > 0;
end;

// -----------------------------------------------------------------------------

function TUWSAMI.LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
var
  Src, LSrc, Tag, Body, PClass, PTag, FirstClass, Txt, Lang: String;
  p, q, e, Start, NextStart, k: Integer;
  Syncs: array of TSAMISync;
  Item: TUWSubtitleItem;

  // the <P> of the class ACls in the HTML of a SYNC ('' = the first one)
  function ParagraphOf(const AHTML, ACls: String; out AFoundClass, ATag: String): String;
  var
    LH: String;
    a, b, c: Integer;
  begin
    Result := '';
    AFoundClass := '';
    ATag := '';
    LH := LowerCase(AHTML);
    a := Pos('<p', LH);
    if a = 0 then Exit(AHTML); // text without <P>
    while a > 0 do
    begin
      if (a + 2 <= Length(LH)) and not (LH[a+2] in [' ', '>', #9, #10, #13]) then
      begin
        a := PosEx('<p', LH, a + 2);
        Continue;
      end;
      b := PosEx('>', LH, a);
      if b = 0 then Exit;
      ATag := Copy(AHTML, a, b - a + 1);
      AFoundClass := SAMITagAttr(ATag, 'class');
      c := PosEx('<p', LH, b);
      while (c > 0) and (c + 2 <= Length(LH)) and not (LH[c+2] in [' ', '>', #9, #10, #13]) do
        c := PosEx('<p', LH, c + 2);
      if c = 0 then c := Length(LH) + 1;
      if (ACls = '') or SameText(AFoundClass, ACls) then
      begin
        Result := Copy(AHTML, b + 1, c - b - 1);
        // </P> and what follows it
        a := Pos('</p>', LowerCase(Result));
        if a > 0 then SetLength(Result, a - 1);
        Exit;
      end;
      a := c;
      if a > Length(LH) then Break;
    end;
    AFoundClass := '';
    ATag := '';
  end;

begin
  Result := False;
  Src := SubtitleFile.Text;
  LSrc := LowerCase(Src);

  // language of the first class of the style: .ENUSCC { Name: English; lang: en-US; }
  p := Pos('lang:', LSrc);
  if p > 0 then
  begin
    q := p + 5;
    e := q;
    while (e <= Length(Src)) and not (Src[e] in [';', '}', #10, #13]) do Inc(e);
    Lang := Trim(Copy(Src, q, e - q));
    if Lang <> '' then Subtitles.FormatProperties^.TimedText.Language := Lang;
  end;

  // every SYNC with what it has until the next one (or </BODY>)
  Syncs := NIL;
  p := Pos('<sync', LSrc);
  while p > 0 do
  begin
    q := PosEx('>', LSrc, p);
    if q = 0 then Break;
    Tag := Copy(Src, p, q - p + 1);
    e := PosEx('<sync', LSrc, q);
    if e = 0 then
    begin
      e := PosEx('</body', LSrc, q);
      if e = 0 then e := Length(Src) + 1;
    end;
    Body := Copy(Src, q + 1, e - q - 1);
    k := Pos('</sync', LowerCase(Body));
    if k > 0 then SetLength(Body, k - 1);

    Start := StrToIntDef(Trim(SAMITagAttr(Tag, 'start')), -1);
    if Start >= 0 then
    begin
      SetLength(Syncs, Length(Syncs) + 1);
      Syncs[High(Syncs)].Start := Start;
      Syncs[High(Syncs)].Body := Body;
    end;
    p := PosEx('<sync', LSrc, q);
  end;

  // the first class that has text
  FirstClass := '';
  for k := 0 to High(Syncs) do
  begin
    Txt := ParagraphOf(Syncs[k].Body, '', PClass, PTag);
    if (PClass <> '') and (SAMIToText(Txt) <> '') then
    begin
      FirstClass := PClass;
      Break;
    end;
  end;

  for k := 0 to High(Syncs) do
  begin
    Txt := SAMIToText(ParagraphOf(Syncs[k].Body, FirstClass, PClass, PTag));
    if Txt = '' then Continue; // &nbsp;: clears the screen

    if k < High(Syncs) then
      NextStart := Syncs[k+1].Start
    else
      NextStart := Syncs[k].Start + SAMILastDuration;

    ClearSubtitleItem(Item);
    Item.InitialTime := Syncs[k].Start;
    Item.FinalTime   := NextStart;
    Item.Text        := Txt;
    // Style="text-align: left" of the <P>, as it is written
    PTag := LowerCase(DelSpace(PTag));
    if Pos('text-align:left', PTag) > 0 then
      Item.Align := shaLeft
    else if Pos('text-align:right', PTag) > 0 then
      Item.Align := shaRight;
    Subtitles.Add(Item, NIL);
  end;

  Result := Subtitles.Count > 0;
end;

// -----------------------------------------------------------------------------

function TUWSAMI.SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean;
var
  i: Integer;
  Cls, Lang, Txt, Align: String;
begin
  Result := False;
  SAMILanguage(TimedTextLanguage(Subtitles), Cls, Lang);

  StringList.Clear;
  StringList.Add('<SAMI>');
  StringList.Add('<HEAD>');
  StringList.Add('<TITLE></TITLE>');
  StringList.Add('<SAMIParam>');
  StringList.Add('  Metrics {time:ms;}');
  StringList.Add('  Spec {MSFT:1.0;}');
  StringList.Add('</SAMIParam>');
  StringList.Add('<STYLE TYPE="text/css">');
  StringList.Add('<!--');
  StringList.Add('  P { font-family: Arial; font-weight: normal; color: white; background-color: black; text-align: center; }');
  StringList.Add('  .' + Cls + ' { Name: ' + Lang + '; lang: ' + Lang + '; SAMIType: CC; }');
  StringList.Add('-->');
  StringList.Add('</STYLE>');
  StringList.Add('</HEAD>');
  StringList.Add('<BODY>');

  for i := FromItem to ToItem do
  begin
    Txt := iff(SubtitleMode = smText, Subtitles.Text[i], Subtitles.Translation[i]);
    // the text escaped before the tags, so '<' of the text isn't a tag
    Txt := TSTagsToHTML(SAMIEscape(Txt), True);
    Txt := ReplaceString(ReplaceString(Txt, #13#10, #10), #13, #10);
    Txt := ReplaceString(Txt, #10, '<br>');

    case Subtitles[i].Align of
      shaLeft  : Align := ' Style="text-align: left"';
      shaRight : Align := ' Style="text-align: right"';
    else
      Align := '';
    end;

    StringList.Add(SysUtils.Format('<SYNC Start=%d><P Class=%s%s>%s</P></SYNC>', [Subtitles.InitialTime[i], Cls, Align, Txt]));
    // the screen is cleared at the end, unless the next one starts there
    if (i = ToItem) or (Subtitles.InitialTime[i+1] > Subtitles.FinalTime[i]) then
      StringList.Add(SysUtils.Format('<SYNC Start=%d><P Class=%s>&nbsp;</P></SYNC>', [Subtitles.FinalTime[i], Cls]));
  end;

  StringList.Add('</BODY>');
  StringList.Add('</SAMI>');

  try
    if not FileName.IsEmpty then
      StringList.SaveToFile(FileName, Encoding);
    Result := True;
  except
  end;
end;

// -----------------------------------------------------------------------------

end.
