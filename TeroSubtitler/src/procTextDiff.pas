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

unit procTextDiff;

// The words that change between two texts (the review with AI shows them
// marked, before and after). The texts are cut in words, spaces and signs,
// and the longest common sequence of them is what stays: the rest was
// removed (in the first text) or added (in the second)

// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  SysUtils;

type

  TTextDiffToken = record
    Text    : String;
    Changed : Boolean; // removed (first text) or added (second text)
  end;

  TTextDiffTokens = array of TTextDiffToken;

// the tokens of ABefore and AAfter, with the ones that change marked
procedure TextDiff(const ABefore, AAfter: String; out ABeforeTokens, AAfterTokens: TTextDiffTokens);
// the text cut in words (letters and digits, UTF-8 included), runs of spaces
// and single signs
function TextDiffSplit(const S: String): TStringArray;

// -----------------------------------------------------------------------------

implementation

// -----------------------------------------------------------------------------

function TextDiffSplit(const S: String): TStringArray;
type
  TKind = (kWord, kSpace, kSign);

  // the bytes of the UTF-8 character at S[i]
  function CharLen(const i: Integer): Integer;
  begin
    case S[i] of
      #$C0..#$DF: Result := 2;
      #$E0..#$EF: Result := 3;
      #$F0..#$F7: Result := 4;
    else
      Result := 1;
    end;
    if i + Result - 1 > Length(S) then Result := Length(S) - i + 1;
  end;

  function KindOf(const i: Integer): TKind;
  begin
    case S[i] of
      'a'..'z', 'A'..'Z', '0'..'9', '_': Result := kWord;
      ' ', #9: Result := kSpace;
      #$C2:
        // U+00A0..U+00BF: no-break space, ¡ ¿ « » and other signs
        if (i < Length(S)) and (S[i+1] = #$A0) then
          Result := kSpace
        else if (i < Length(S)) and (S[i+1] in [#$A1..#$BF]) then
          Result := kSign
        else
          Result := kWord;
      #$E2:
        // U+2000..U+206F: dashes, curly quotes, ellipsis...
        if (i < Length(S)) and (S[i+1] in [#$80, #$81]) then
          Result := kSign
        else
          Result := kWord;
      #$C3..#$DF, #$E0, #$E1, #$E3..#$F7: Result := kWord; // letters, in most texts
    else
      Result := kSign;
    end;
  end;

var
  i, Start, n: Integer;
  k: TKind;
begin
  Result := NIL;
  n := 0;
  i := 1;
  while i <= Length(S) do
  begin
    Start := i;
    k := KindOf(i);
    Inc(i, CharLen(i));
    if k <> kSign then
      while (i <= Length(S)) and (KindOf(i) = k) do Inc(i, CharLen(i));
    if n = Length(Result) then SetLength(Result, n*2 + 8);
    Result[n] := Copy(S, Start, i - Start);
    Inc(n);
  end;
  SetLength(Result, n);
end;

// -----------------------------------------------------------------------------

procedure TextDiff(const ABefore, AAfter: String; out ABeforeTokens, AAfterTokens: TTextDiffTokens);
var
  A, B: TStringArray;
  L: array of array of Integer;
  i, j: Integer;
begin
  A := TextDiffSplit(ABefore);
  B := TextDiffSplit(AAfter);
  SetLength(ABeforeTokens, Length(A));
  SetLength(AAfterTokens, Length(B));
  for i := 0 to High(A) do
  begin
    ABeforeTokens[i].Text := A[i];
    ABeforeTokens[i].Changed := True;
  end;
  for j := 0 to High(B) do
  begin
    AAfterTokens[j].Text := B[j];
    AAfterTokens[j].Changed := True;
  end;

  // L[i][j]: the longest common sequence of A[i..] and B[j..] (a subtitle
  // has a few dozen tokens)
  SetLength(L, Length(A)+1, Length(B)+1);
  for i := High(A) downto 0 do
    for j := High(B) downto 0 do
      if A[i] = B[j] then
        L[i][j] := L[i+1][j+1] + 1
      else if L[i+1][j] >= L[i][j+1] then
        L[i][j] := L[i+1][j]
      else
        L[i][j] := L[i][j+1];

  i := 0;
  j := 0;
  while (i < Length(A)) and (j < Length(B)) do
    if A[i] = B[j] then
    begin
      ABeforeTokens[i].Changed := False;
      AAfterTokens[j].Changed := False;
      Inc(i);
      Inc(j);
    end
    else if L[i+1][j] >= L[i][j+1] then
      Inc(i)
    else
      Inc(j);

  // a space between two changed words is shown changed too, so a change of
  // several words is read as one
  for i := 1 to High(ABeforeTokens)-1 do
    if not ABeforeTokens[i].Changed and (Trim(ABeforeTokens[i].Text) = '') and
      ABeforeTokens[i-1].Changed and ABeforeTokens[i+1].Changed then
      ABeforeTokens[i].Changed := True;
  for j := 1 to High(AAfterTokens)-1 do
    if not AAfterTokens[j].Changed and (Trim(AAfterTokens[j].Text) = '') and
      AAfterTokens[j-1].Changed and AAfterTokens[j+1].Changed then
      AAfterTokens[j].Changed := True;
end;

// -----------------------------------------------------------------------------

end.
