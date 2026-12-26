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

unit UWSubtitleAPI.Tags;

// -----------------------------------------------------------------------------

interface

uses
  SysUtils;

{ Tags Helpers }

function RemoveTSTags(const Text: String): String;
function EscapeNonTagBraces(const Text: String): String;
function SplitTSTags(const Text: String; const RemoveOther: Boolean = False): String;
function TSTagsToHTML(const Text: String; const RemoveOther: Boolean = False): String;
function HTMLTagsToTS(const Text: String): String;
function TSTagsToMicroDVD(const Text: String): String;
function MicroDVDTagsToTS(const Text: String): String;
function TSTagsToXML(const Text: String): String;
function XMLTagsToTS(const Text: String): String;
function MacDVDTagsToTS(const Text: String): String;
function TSToMacDVDTags(const Text: String): String;
function TSTagsToSoftNI(const Text: String): String;
function SoftNITagsToTS(const Text: String): String;
function STLTagsToTS(const Text: String): String;
function TSTagsToSTL(const Text: String): String;

// -----------------------------------------------------------------------------

implementation

uses Classes, UWSystem.StrUtils, UWSystem.SysUtils, UWSubtitleAPI.Utils, RegExpr;

// -----------------------------------------------------------------------------

{ Tags Helpers }

//------------------------------------------------------------------------------

function RemoveTSTags(const Text: String): String;
var
  pIn, pEnd, pOut, pStart, pTag: PChar;
  InTag: Boolean;
  Len: Integer;
begin
  Len := Length(Text);
  if (Len = 0) or (Pos('{\', Text) = 0) then Exit(Text);

  SetLength(Result, Len);
  pIn    := PChar(Text);
  pEnd   := pIn + Len;
  pOut   := PChar(Result);
  pStart := pOut;
  pTag   := nil;
  InTag  := False;

  while pIn < pEnd do
  begin
    if not InTag then
    begin
      if (pIn^ = '{') and (pIn + 1 < pEnd) and ((pIn + 1)^ = '\') then
      begin
        InTag := True;
        pTag  := pIn;
        Inc(pIn); // salta tambien la '\'
      end
      else
      begin
        pOut^ := pIn^;
        Inc(pOut);
      end;
    end
    else if pIn^ = '}' then
      InTag := False;

    Inc(pIn);
  end;

  // Tag sin cerrar: se devuelve su texto (cabe: pOut <= posicion de pTag)
  if InTag then
  begin
    Move(pTag^, pOut^, pEnd - pTag);
    Inc(pOut, pEnd - pTag);
  end;

  SetLength(Result, pOut - pStart);
end;

//------------------------------------------------------------------------------

function EscapeNonTagBraces(const Text: String): String;
var
  i, p: Integer;
begin
  // For text sent to libass (mpv): a {...} block that is not an override
  // block is a comment in ASS and is hidden, so escape its braces as \{ \}
  // to show them. Override blocks ({\...}) are kept as they are.
  Result := '';
  i := 1;
  while i <= Length(Text) do
  begin
    if Text[i] = '{' then
    begin
      p := Pos('}', Text, i+1);
      if (p > 0) and (p > i+1) and (Text[i+1] = '\') then
      begin
        Result := Result + Copy(Text, i, p-i+1);
        i := p + 1;
        Continue;
      end;
      Result := Result + '\{';
    end
    else if Text[i] = '}' then
      Result := Result + '\}'
    else
      Result := Result + Text[i];
    Inc(i);
  end;
end;

//------------------------------------------------------------------------------

// ASS writes several tags in one block, {\b1\i1\pos(10,20)}, and the functions
// below look for each one in its own: {\b1}{\i1}{\pos(10,20)}. RemoveOther also
// removes the tags that are not bold, italic, underline, strikeout or color
function SplitTSTags(const Text: String; const RemoveOther: Boolean = False): String;

  function SplitBlock(const Block: String): String;
  var
    i, Start, Depth: Integer;
    Tag: String;
    Found: Boolean;
  begin
    Result := '';
    Found  := False;
    Start  := 1;
    Depth  := 0;
    for i := 2 to Length(Block)+1 do
    begin
      if i <= Length(Block) then
      begin
        // a tag goes up to the next one, but \t(\i1) is only one
        if Block[i] = '(' then Inc(Depth)
        else if (Block[i] = ')') and (Depth > 0) then Dec(Depth);
        if (Block[i] <> '\') or (Depth > 0) then Continue;
      end;

      Tag   := Trim(Copy(Block, Start, i-Start));
      Start := i;
      if ((Length(Tag) = 3) and (Tag[2] in ['b', 'i', 'u', 's']) and (Tag[3] in ['0', '1'])) or
        (Tag = '\c') or ((Length(Tag) = 10) and Tag.StartsWith('\c&') and Tag.EndsWith('&')) then
        Found := True
      else if RemoveOther then
        Continue;
      Result := Result + '{' + Tag + '}';
    end;
    // nothing to convert: the same block
    if not Found and not RemoveOther then Result := '{' + Block + '}';
  end;

var
  a, b, n, Last: Integer;
begin
  a := Pos('{\', Text);
  if a = 0 then Exit(Text);

  Result := '';
  Last   := 1;
  while a > 0 do
  begin
    b := Pos('}', Text, a);
    if b = 0 then Break; // not closed, it's text
    n := Pos('{\', Text, a+1);
    if (n > 0) and (n < b) then // the same, the block is the next one
    begin
      a := n;
      Continue;
    end;
    Result := Result + Copy(Text, Last, a-Last) + SplitBlock(Copy(Text, a+1, b-a-1));
    Last   := b+1;
    a      := Pos('{\', Text, Last);
  end;
  Result := Result + Copy(Text, Last, MaxInt);
end;

//------------------------------------------------------------------------------

function ReplaceHTMLTagColor(const Text: String): String;
var
  a, b, x : Integer;
  c, s : String;
begin
  Result := Text;
  x := 1;
  repeat
    a := Pos('{\c&', Result, x);
    if a > 0 then
    begin
      x := a+1;
      b := Pos('&}', Result, x);
      if b > a then
      begin
        c := Copy(Result, a+4, 6);
        if c.Length = 6 then
        begin
          s := Format('%s%s%s', [Copy(c, 5, 2), Copy(c, 3, 2), Copy(c, 1, 2)]);
          Result := Result.Remove(a+3, 6);
          Result := Result.Insert(a+3, s);
        end;
      end;
    end;
  until a = 0;
end;

//------------------------------------------------------------------------------

function TSTagsToHTML(const Text: String; const RemoveOther: Boolean = False): String;
begin
  Result := SplitTSTags(Text, RemoveOther);
  if Result.IsEmpty then Exit;

  Result := ReplaceHTMLTagColor(Result);
  Result := ReplaceRegExpr('\{\\c&(.*?|var)\&}', Result, '<font color="#$1">', True);
  Result := ReplaceString(Result, '{\c}', '</font>');
  Result := ReplaceString(Result, '{\b1}', '<b>');
  Result := ReplaceString(Result, '{\i1}', '<i>');
  Result := ReplaceString(Result, '{\u1}', '<u>');
  Result := ReplaceString(Result, '{\s1}', '<s>');
  Result := ReplaceString(Result, '{\b0}', '</b>');
  Result := ReplaceString(Result, '{\i0}', '</i>');
  Result := ReplaceString(Result, '{\u0}', '</u>');
  Result := ReplaceString(Result, '{\s0}', '</s>');
end;

// -----------------------------------------------------------------------------

// color of a <font> tag: a name or hex, with or without the '#' -> BGR of the
// TS tag, '' if it can't be read
function HTMLColorToBGR(const AColor: String): String;
var
  s: String;
begin
  s := Trim(AColor);
  if (s <> '') and (s[1] = '#') then Delete(s, 1, 1);

  Result := TTMLColorToBGR(s); // yellow, rgb(255,255,0)
  if Result = '' then
  begin
    if Length(s) = 3 then // #ff0
      s := s[1] + s[1] + s[2] + s[2] + s[3] + s[3];
    Result := TTMLColorToBGR('#' + s);
  end;
end;

// -----------------------------------------------------------------------------

// <font ...> -> {\c&BBGGRR&} and its </font> -> {\c}. The color can be anywhere
// in the tag, with any quotes or none: <font face="Arial" color=yellow>.
// A tag without color has no equivalent and is removed, and one with a color
// that can't be read is kept as it is, so it isn't lost when saving
function HTMLFontTagsToTS(const Text: String): String;
var
  Tags, Attr : TRegExpr;
  Closing    : TStringList; // what to write for the </font> of each open tag
  Color      : String;
  Last       : Integer;
begin
  if Pos('font', LowerCase(Text)) = 0 then Exit(Text);

  Result  := '';
  Last    := 1;
  Closing := TStringList.Create;
  Tags    := TRegExpr.Create('(?i)<(/?)font(\s[^<>]*)?>');
  Attr    := TRegExpr.Create('(?i)\scolor\s*=\s*("[^"]*"|''[^'']*''|[^\s"'']+)');
  try
    if Tags.Exec(Text) then
      repeat
        Result := Result + Copy(Text, Last, Tags.MatchPos[0] - Last);
        Last   := Tags.MatchPos[0] + Tags.MatchLen[0];

        if Tags.Match[1] <> '' then
        begin
          if Closing.Count > 0 then
          begin
            Result := Result + Closing[Closing.Count-1];
            Closing.Delete(Closing.Count-1);
          end;
        end
        else if not Attr.Exec(Tags.Match[2]) then
          Closing.Add('')
        else
        begin
          Color := HTMLColorToBGR(Attr.Match[1].Trim(['"', '''']));
          if Color <> '' then
          begin
            Result := Result + '{\c&' + Color + '&}';
            Closing.Add('{\c}');
          end
          else
          begin
            Result := Result + Tags.Match[0];
            Closing.Add('</font>');
          end;
        end;
      until not Tags.ExecNext;
    Result := Result + Copy(Text, Last, MaxInt);
  finally
    Attr.Free;
    Tags.Free;
    Closing.Free;
  end;
end;

// -----------------------------------------------------------------------------

function HTMLTagsToTS(const Text: String): String;
begin
  Result := HTMLFontTagsToTS(Text);
  if Result.IsEmpty then Exit;
  Result := ReplaceString(Result, '<b>', '{\b1}');
  Result := ReplaceString(Result, '<i>', '{\i1}');
  Result := ReplaceString(Result, '<u>', '{\u1}');
  Result := ReplaceString(Result, '<s>', '{\s1}');
  Result := ReplaceString(Result, '</b>', '{\b0}');
  Result := ReplaceString(Result, '</i>', '{\i0}');
  Result := ReplaceString(Result, '</u>', '{\u0}');
  Result := ReplaceString(Result, '</s>', '{\s0}');
end;

// -----------------------------------------------------------------------------

function TSTagsToMicroDVD(const Text: String): String;
begin
  Result := Text;
  if Result.IsEmpty then Exit;

  Result := ReplaceString(Result, '{\i1}', '{y:i}', True, True);
  Result := ReplaceString(Result, '{\i0}', '', True, True);
  Result := ReplaceString(Result, '{\b1}', '{y:b}', True, True);
  Result := ReplaceString(Result, '{\b0}', '', True, True);
  Result := ReplaceString(Result, '{\u1}', '{y:u}', True, True);
  Result := ReplaceString(Result, '{\u0}', '', True, True);
  Result := ReplaceString(Result, '{\s1}', '{y:s}', True, True);
  Result := ReplaceString(Result, '{\s0}', '', True, True);
  Result := ReplaceRegExpr('\{\\c&([^&]+)&\ a}', Result, '{c:$$$1}', True);
  Result := ReplaceRegExpr('\{\\[^}]*\}', Result, '', True);
end;

// -----------------------------------------------------------------------------

function MicroDVDTagsToTS(const Text: String): String;
begin
  Result := Text;
  if Result.IsEmpty then Exit;

  Result := ReplaceString(Result, '{y:i}', '{\i1}', True, True);
  Result := ReplaceString(Result, '{y:b}', '{\b1}', True, True);
  Result := ReplaceString(Result, '{y:u}', '{\u1}', True, True);
  Result := ReplaceString(Result, '{y:s}', '{\s1}', True, True);
  Result := ReplaceRegExpr('\{[cC]:[\$]?([^}]+|var)\}', Result, '{\\c&$1&}', True);
end;

// -----------------------------------------------------------------------------

function TSTagsToXML(const Text: String): String;
begin
  Result := Text;
  if Result.IsEmpty then Exit;

  Result := ReplaceRegExpr('\{\\b1}(.*?)\{\\b0}', Result, '<span style="bold">$1</span>', True);
  Result := ReplaceRegExpr('\{\\i1}(.*?)\{\\i0}', Result, '<span style="italic">$1</span>', True);
  Result := ReplaceRegExpr('\{\\u1}(.*?)\{\\u0}', Result, '<span style="underline">$1</span>', True);
  Result := ReplaceRegExpr('\{\\s1}(.*?)\{\\s0}', Result, '<span style="strikeout">$1</span>', True);
  Result := ReplaceRegExpr('{(.*?)}', Result, '', True);
end;

// -----------------------------------------------------------------------------

function XMLTagsToTS(const Text: String): String;
const
  unknowTagExpr = '(?i)<span[^>]*style="[^"]*">(.*?)</span>';
begin
  Result := Text;
  if Result.IsEmpty then Exit;

  Result := ReplaceRegExpr('<span\s+[^>]*(style|tts:fontWeight)="[^"]*bold[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\b1}$2{\\b0}', True); //ReplaceRegExpr('<span\s+[^>]*style="[^"]*bold[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\b1}$1{\\b0}', True); //ReplaceRegExpr('<span (s|.*S)tyle="bold">(.*?)<\/span>', Result, '{\\b1}$2{\\b0}', True);
  Result := ReplaceRegExpr('<span\s+[^>]*(style|tts:fontStyle)="[^"]*italic[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\i1}$2{\\i0}', True); //ReplaceRegExpr('<span\s+[^>]*style="[^"]*italic[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\i1}$1{\\i0}', True); //ReplaceRegExpr('<span (s|.*S)tyle="italic">(.*?)<\/span>', Result, '{\\i1}$2{\\i0}', True);
  Result := ReplaceRegExpr('<span\s+[^>]*(style|tts:textDecoration)="[^"]*underline[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\u1}$2{\\u0}', True); //ReplaceRegExpr('<span\s+[^>]*style="[^"]*underline[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\u1}$1{\\u0}', True); //ReplaceRegExpr('<span (s|.*S)tyle="underline">(.*?)<\/span>', Result, '{\\u1}$2{\\u0}', True);
  Result := ReplaceRegExpr('<span\s+[^>]*(style|tts:textDecoration)="[^"]*(line-?through|lineThrough|strikeout)[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\s1}$3{\\s0}', True); //ReplaceRegExpr('<span\s+[^>]*style="[^"]*strikeout[^"]*"[^>]*>(.*?)<\/span>', Result, '{\\s1}$1{\\s0}', True); //ReplaceRegExpr('<span (s|.*S)tyle="strikeout">(.*?)<\/span>', Result, '{\\s1}$2{\\s0}', True);
  // unsupported tags for now
  repeat
    Result := ReplaceRegExpr(unknowTagExpr, Result, '$1', True);
  until not ExecRegExpr(unknowTagExpr, Result);
end;

// -----------------------------------------------------------------------------

function MacDVDTagsToTS(const Text: String): String;
begin
  Result := Text;
  if Result.IsEmpty then Exit;

  Result := ReplaceRegExpr('\^B(.*?)\^B', Result, '{\\b1}$1{\\b0}', True);
  Result := ReplaceRegExpr('\^I(.*?)\^I', Result, '{\\i1}$1{\\i0}', True);
  Result := ReplaceRegExpr('\^U(.*?)\^U', Result, '{\\u1}$1{\\u0}', True);
  Result := ReplaceRegExpr('\^S(.*?)\^S', Result, '{\\s1}$1{\\s0}', True);
end;

// -----------------------------------------------------------------------------

function TSToMacDVDTags(const Text: String): String;
begin
  Result := Text;
  if Result.IsEmpty then Exit;

  Result := ReplaceRegExpr('\{\\b1\}(.*?)\{\\b0\}', Result, '\^B$1\^B', True);
  Result := ReplaceRegExpr('\{\\i1\}(.*?)\{\\i0\}', Result, '\^I$1\^I', True);
  Result := ReplaceRegExpr('\{\\u1\}(.*?)\{\\u0\}', Result, '\^U$1\^U', True);
  Result := ReplaceRegExpr('\{\\s1\}(.*?)\{\\s0\}', Result, '\^S$1\^S', True);
end;

// -----------------------------------------------------------------------------

function TSTagsToSoftNI(const Text: String): String;
var
  S: String;
begin
  S := Text;
  if S = '' then Exit('');

  // Restaurar cursivas a formato SoftNI
  S := StringReplace(S, '{\i1}', '[', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\i0}', ']', [rfReplaceAll, rfIgnoreCase]);

  // Restaurar colores internos al formato de control SoftNI (<CO#>)
  S := StringReplace(S, '{\c&HFFFFFF&}', '<CO1>', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\c&H00FFFF&}', '<CO2>', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\c&HFFFF00&}', '<CO3>', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\c&H00FF00&}', '<CO4>', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\c&HFF00FF&}', '<CO5>', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\c&H0000FF&}', '<CO6>', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\c&HFF0000&}', '<CO7>', [rfReplaceAll, rfIgnoreCase]);

  // Restaurar el reset de color
  S := StringReplace(S, '{\c}', '<CO>', [rfReplaceAll, rfIgnoreCase]);

  // Limpiar etiquetas internas no soportadas por SoftNI
  S := StringReplace(S, '{\b1}', '', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\b0}', '', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\u1}', '', [rfReplaceAll, rfIgnoreCase]);
  S := StringReplace(S, '{\u0}', '', [rfReplaceAll, rfIgnoreCase]);

  Result := S;
end;

// -----------------------------------------------------------------------------

function SoftNITagsToTS(const Text: String): String;
var
  S: String;
begin
  S := Text;
  if S = '' then Exit('');

  // Convertir cursivas de SoftNI
  S := StringReplace(S, '[', '{\i1}', [rfReplaceAll]);
  S := StringReplace(S, ']', '{\i0}', [rfReplaceAll]);

  // Convertir colores de SoftNI a formato interno
  S := StringReplace(S, '<CO1>', '{\c&HFFFFFF&}', [rfReplaceAll, rfIgnoreCase]); // Blanco
  S := StringReplace(S, '<CO2>', '{\c&H00FFFF&}', [rfReplaceAll, rfIgnoreCase]); // Amarillo
  S := StringReplace(S, '<CO3>', '{\c&HFFFF00&}', [rfReplaceAll, rfIgnoreCase]); // Cian
  S := StringReplace(S, '<CO4>', '{\c&H00FF00&}', [rfReplaceAll, rfIgnoreCase]); // Verde
  S := StringReplace(S, '<CO5>', '{\c&HFF00FF&}', [rfReplaceAll, rfIgnoreCase]); // Magenta
  S := StringReplace(S, '<CO6>', '{\c&H0000FF&}', [rfReplaceAll, rfIgnoreCase]); // Rojo
  S := StringReplace(S, '<CO7>', '{\c&HFF0000&}', [rfReplaceAll, rfIgnoreCase]); // Azul

  // Etiqueta de cierre de color de SoftNI (<CO>) se traduce a reset de color en ASS
  S := StringReplace(S, '<CO>', '{\c}', [rfReplaceAll, rfIgnoreCase]);

  Result := S;
end;

// -----------------------------------------------------------------------------

function STLTagsToTS(const Text: String): String;

  function ReplaceTag(const sText, Tag: String): String;
  var
    StartTag : Boolean;
    sTag     : String;
  begin
    Result   := sText;
    StartTag := True;
    sTag     := '^' + Tag.ToUpper;

    while Pos(sTag, UpperCase(Result)) > 0 do
    begin
      if StartTag then
        Result := StringReplace(Result, sTag, '{\' + Tag + '1}', [rfIgnoreCase])
      else
        Result := StringReplace(Result, sTag, '{\' + Tag + '0}', [rfIgnoreCase]);

      StartTag := not StartTag;
    end;
  end;

begin
  Result := ReplaceTag(Text, 'b');
  Result := ReplaceTag(Result, 'i');
  Result := ReplaceTag(Result, 'u');
end;

// -----------------------------------------------------------------------------

function TSTagsToSTL(const Text: String): String;
begin
  Result := Text;
  Result := Result.Replace('{\b0}', '^B', [rfReplaceAll]);
  Result := Result.Replace('{\b1}', '^B', [rfReplaceAll]);
  Result := Result.Replace('{\i0}', '^I', [rfReplaceAll]);
  Result := Result.Replace('{\i1}', '^I', [rfReplaceAll]);
  Result := Result.Replace('{\u0}', '^U', [rfReplaceAll]);
  Result := Result.Replace('{\u1}', '^U', [rfReplaceAll]);
  Result := RemoveTSTags(Result);
end;

// -----------------------------------------------------------------------------

end.
