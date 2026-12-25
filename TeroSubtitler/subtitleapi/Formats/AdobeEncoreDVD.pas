{*
 * URUWorks Subtitle API
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License"); you may
 * not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 * http://www.mozilla.org/MPL/2.0.html
 *
 * Software distributed under the License is distributed on an
 * "AS IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 * implied. See the License for the specific language governing
 * rights and limitations under the License.
 *
 * Copyright (C) 2001-2026 URUWorks, uruworks@gmail.com.
 *}

unit AdobeEncoreDVD;

// -----------------------------------------------------------------------------

interface

uses
  SysUtils, UWSubtitleAPI, UWSystem.TimeUtils, UWSystem.SysUtils,
  UWSubtitleAPI.Formats;

type

  { TUWAdobeEncoreDVD }

  TUWAdobeEncoreDVD = class(TUWSubtitleCustomFormat)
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

uses Math, UWSubtitleAPI.Tags, UWSystem.StrUtils;

const
  ATimeFormat = 'hh:mm:ss:ff';

// -----------------------------------------------------------------------------

function IsValidEncorePrefix(const APrefix: String): Boolean;
var
  P: String;
  Idx: Integer;
begin
  P := Trim(APrefix);

  // Si no hay nada antes es válido (Encore estándar)
  if P = '' then Exit(True);

  // Si contiene la marca BOM (U+FEFF) la quitamos. Antes Pos('', P) con
  // cadena vacía: siempre 0, código muerto.
  Idx := Pos(#$EF#$BB#$BF, P);
  if Idx > 0 then
    P := Trim(Copy(P, Idx + 3, MaxInt));

  Result := (P = '') or IsInteger(P);
end;

// -----------------------------------------------------------------------------

function TryParseEncoreLine(const S: String; out NormLine: String): Boolean;
var
  i, j: Integer;
  TC1, TC2: String;
  Prefix: String;
begin
  Result := False;
  if Length(S) < 23 then Exit;

  for i := 1 to Length(S) - 22 do
  begin
    if (S[i+2] = ':') and (S[i+5] = ':') and (S[i+8] in [':', ';']) then
    begin
      TC1 := Copy(S, i, 11);
      if TimeInFormat(TC1, ATimeFormat) then
      begin

        Prefix := Copy(S, 1, i - 1);
        if not IsValidEncorePrefix(Prefix) then
          Continue;

        j := i + 11;
        while (j <= Length(S)) and (S[j] in [' ', #9]) do Inc(j);

        if (Length(S) - j + 1 >= 11) then
        begin
          TC2 := Copy(S, j, 11);
          if TimeInFormat(TC2, ATimeFormat) then
          begin
            NormLine := TC1 + ' ' + TC2;
            j := j + 11;

            while (j <= Length(S)) and (S[j] in [' ', #9]) do Inc(j);

            if j <= Length(S) then
              NormLine := NormLine + ' ' + Copy(S, j, MaxInt)
            else
              NormLine := NormLine + ' ';

            Exit(True);
          end;
        end;
      end;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.Name: String;
begin
  Result := IndexToName(Integer(Format));
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.Format: TUWSubtitleFormats;
begin
  Result := TUWSubtitleFormats.sfAdobeEncoreDVD;
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.Extension: String;
begin
  Result := '*.txt';
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.IsTimeBased: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.HasStyleSupport: Boolean;
begin
  Result := False;
end;

// -----------------------------------------------------------------------------

// Other formats with two timecodes at the start of the line, that Encore
// (spaces or tabs, text on the same line) also accepts. Formats are tried in
// order and Encore is before them, so they were detected as Encore.

// Mac DVD Studio Pro: "hh:mm:ss:ff<tab>hh:mm:ss:ff<tab>text"
function IsMacDVDStudioProLine(const S: String): Boolean;
begin
  Result := TimeInFormat(Copy(S, 1, 11), ATimeFormat) and
            TimeInFormat(Copy(S, 13, 11), ATimeFormat) and
            (Pos(#9, S) = 12) and (StringCount(#9, S) = 2);
end;

// FAB Subtitler: "hh:mm:ss:ff  hh:mm:ss:ff" alone, the text in the next lines
function IsFABSubtitlerLine(const S: String): Boolean;
begin
  Result := TimeInFormat(Copy(S, 1, 11), ATimeFormat) and
            TimeInFormat(Copy(S, 14, 11), ATimeFormat) and
            (Pos('  ', S) = 12) and (Length(TrimRight(S)) = 24);
end;

// DVD Subtitle System: "hh:mm:ss:zz hh:mm:ss:zz text//text", with hundredths
// of a second. One line can't tell it from Encore: the file can, by a value
// of 30 or more (no frame rate has so many frames) or a "//" line break.
function IsDVDSubtitleSystemFile(const SubtitleFile: TUWStringList): Boolean;
const
  MaxRows = 1000;
var
  i, p: Integer;
  S, Txt: String;
begin
  Result := False;
  for i := 0 to Min(SubtitleFile.Count, MaxRows) - 1 do
  begin
    S := SubtitleFile[i];
    if not (TimeInFormat(Copy(S, 1, 11), 'hh:mm:ss:zz') and
            TimeInFormat(Copy(S, 13, 11), 'hh:mm:ss:zz') and
            (Pos(' ', S, 12) = 12) and (Pos(' ', S, 24) = 24)) then
      Continue;

    if (StrToIntDef(Copy(S, 10, 2), 0) >= 30) or (StrToIntDef(Copy(S, 22, 2), 0) >= 30) then
      Exit(True);

    // "//" not of an address (http://)
    Txt := Copy(S, 25, MaxInt);
    p := Pos('//', Txt);
    while p > 0 do
    begin
      if (p = 1) or (Txt[p-1] <> ':') then
        Exit(True);
      p := Pos('//', Txt, p + 2);
    end;
  end;
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean;
var
  NormLine: String;
begin
  if (Row < 0) or (Row >= SubtitleFile.Count) then
    Exit(False);

  if IsMacDVDStudioProLine(SubtitleFile[Row]) or IsFABSubtitlerLine(SubtitleFile[Row]) then
    Exit(False);

  if not TryParseEncoreLine(SubtitleFile[Row], NormLine) then
    Exit(False);

  Result := (StrToIntDef(Copy(NormLine, 10, 2), 0) < 30) and
            (StrToIntDef(Copy(NormLine, 22, 2), 0) < 30) and
            (not IsInteger(Copy(NormLine, 25, 2))) and
            not IsDVDSubtitleSystemFile(SubtitleFile);
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
var
  i           : Integer;
  InitialTime : Integer;
  FinalTime   : Integer;
  Text        : String;
  Line        : String;
  NormLine    : String;
begin
  Result := False;
  try
    i := 0;
    while i < SubtitleFile.Count do
    begin
      Line := SubtitleFile[i];

      if TryParseEncoreLine(Line, NormLine) then
      begin
        InitialTime := HHMMSSFFTimeToMS(Copy(NormLine, 1, 11), FPS);
        FinalTime   := HHMMSSFFTimeToMS(Copy(NormLine, 13, 11), FPS);
        Text        := Copy(NormLine, 25, MaxInt);

        Inc(i);
        while (i < SubtitleFile.Count) do
        begin
          Line := SubtitleFile[i];

          if TryParseEncoreLine(Line, NormLine) then
            Break;

          if Text <> '' then
            Text := Text + sLineBreak + Line
          else
            Text := Line;

          Inc(i);
        end;
        Dec(i);

        Text := TrimRight(Text);

        if (InitialTime >= 0) and (FinalTime > 0) and not Text.IsEmpty then
          Subtitles.Add(InitialTime, FinalTime, Text, '', NIL);
      end;
      Inc(i);
    end;
  finally
    if Subtitles.Count > 0 then Result := True;
  end;
end;

// -----------------------------------------------------------------------------

function TUWAdobeEncoreDVD.SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean;
var
  i: Integer;
  LineText: String;
begin
  Result  := False;

  StringList.Clear;

  for i := FromItem to ToItem do
  begin
    LineText := RemoveTSTags(iff(SubtitleMode = smText, Subtitles.Text[i], Subtitles.Translation[i]));

    // in drop frame its numbers (without ';', not read)
    StringList.Add(MSToHHMMSSFFTime(Subtitles.InitialTime[i], FPS, LabelTimecodeMode).Replace(';', ':') + ' ' +
                   MSToHHMMSSFFTime(Subtitles.FinalTime[i], FPS, LabelTimecodeMode).Replace(';', ':') + ' ' +
                   LineText);
  end;

  try
    StringList.SaveToFile(FileName, Encoding);
    Result := True;
  except
  end;
end;

// -----------------------------------------------------------------------------

end.
