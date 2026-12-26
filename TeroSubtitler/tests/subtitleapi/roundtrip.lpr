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
 *  Copyright (C) 2023-2026 URUWorks, uruworks@gmail.com.
 *}

program roundtrip;

// Tests of the SubtitleAPI without interface, for CI: every format is saved,
// detected and loaded again, and the entries must come back with the same
// times (within the precision of the format) and the same text.
// Exit code 0 when all pass. Run with -v to see every format.

{$mode ObjFPC}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, RegExpr, Interfaces,
  UWSubtitleAPI, UWSubtitleAPI.Formats, UWSubtitleAPI.TimeCode, UWSubtitleAPI.Tags,
  UWSystem.TimeUtils;

type
  TSample = record
    Ini, Fin : Integer;
    Text     : String;
  end;

const
  FPS = 25; // whole frames: 40 ms

  // times on frames of 25 fps, in hundredths too (formats with frames or
  // centiseconds keep them), over one hour (formats with hh)
  Samples: array[0..4] of TSample = (
    (Ini: 1000;    Fin: 3040;    Text: 'Hello, world.'),
    (Ini: 4000;    Fin: 6520;    Text: 'Two lines,'#10'the second one.'),
    (Ini: 7080;    Fin: 9000;    Text: 'Ñandú, café y acción'),
    (Ini: 65120;   Fin: 67000;   Text: '- Dialogue?'#10'- Yes.'),
    (Ini: 3725040; Fin: 3727960; Text: 'Over one hour')
  );
  // the gap from the 4th to the 5th entry is of almost an hour: formats that
  // count the time in turns (I-Author, 256 s) must keep it too

var
  Verbose: Boolean = False;

// -----------------------------------------------------------------------------

// the text without tags, line breaks as spaces and without repeated spaces:
// what every format must keep
function Plain(const S: String): String;
begin
  Result := ReplaceRegExpr('<[^>]*>|\{[^}]*\}', S, '', False);
  Result := StringReplace(Result, #13#10, ' ', [rfReplaceAll]);
  Result := StringReplace(Result, #13, ' ', [rfReplaceAll]);
  Result := StringReplace(Result, #10, ' ', [rfReplaceAll]);
  Result := StringReplace(Result, '|', ' ', [rfReplaceAll]);
  while Pos('  ', Result) > 0 do
    Result := StringReplace(Result, '  ', ' ', [rfReplaceAll]);
  Result := Trim(Result);
end;

// -----------------------------------------------------------------------------

// formats that by design don't keep something; what they keep is still tested
function NoFinalTime(const F: TUWSubtitleFormats): Boolean;
begin
  // karaoke lyrics: only the start of each line
  Result := F in [sfKaraokeLyricsLRC, sfKaraokeLyricsVKT];
end;

function AsciiOnly(const F: TUWSubtitleFormats): Boolean;
begin
  // binary formats of broadcast with their own code pages
  Result := F in [sfCavena890, sfCheetah, sfCheetahCaption, sfCPC600];
end;

function Precision(const F: TUWSubtitleFormats): Integer;
begin
  // the most a time can move, in ms: one frame, or what the format keeps
  case F of
    sfDKS: Result := 1000; // [hh:mm:ss]: whole seconds
  else
    Result := 1000 div FPS + 1;
  end;
end;

// -----------------------------------------------------------------------------

// Dolby Vision XML is metadata of shots, not subtitles: it is saved only from
// an XML that was opened. Its test opens fixtures/dolbyvision.xml, moves the
// cut between the first two shots, saves, opens again and compares.
function TestDolbyVision(const ATempDir: String; out AReason: String): Boolean;
var
  Src, Dst: TUWSubtitles;
  FPSInfo: TFPSInfo;
  i, Tol: Integer;
  Fixture, FileName: String;
begin
  Result := False;
  AReason := '';
  Fixture := ConcatPaths([ExtractFilePath(ParamStr(0)), 'fixtures', 'dolbyvision.xml']);
  FileName := ConcatPaths([ATempDir, 'roundtrip_dolbyvision.xml']);
  if not FileExists(Fixture) then
  begin
    AReason := 'fixture not found: ' + Fixture;
    Exit;
  end;
  FPSInfo.FPS := 24;
  FPSInfo.Mode := Default(TTimecodeMode);
  Tol := 1000 div 24 + 1;
  Src := TUWSubtitles.Create;
  Dst := TUWSubtitles.Create;
  try
    try
      if not Src.LoadFromFile(Fixture, TEncoding.UTF8, FPSInfo, sfDolbyVision) or (Src.Count <> 3) then
      begin
        AReason := Format('fixture: %d shots loaded, 3 expected', [Src.Count]);
        Exit;
      end;
      // the cut from 2 s to 2.25 s (frame 48 -> 54); the dynamic frame of shot
      // 2 (frame 58) stays in shot 2, with its offset moved
      Src.FinalTime[0]   := 2250;
      Src.InitialTime[1] := 2250;
      if not Src.SaveToFile(FileName, FPSInfo, TEncoding.UTF8, sfDolbyVision, smText) then
      begin
        AReason := 'save failed';
        Exit;
      end;
      if Dst.GetFormatFromFile(FileName) <> sfDolbyVision then
      begin
        AReason := 'not detected';
        Exit;
      end;
      if not Dst.LoadFromFile(FileName, TEncoding.UTF8, FPSInfo, sfDolbyVision) then
      begin
        AReason := 'load failed';
        Exit;
      end;
    except
      on E: Exception do
      begin
        AReason := E.ClassName + ': ' + E.Message;
        Exit;
      end;
    end;

    if Dst.Count <> Src.Count then
    begin
      AReason := Format('%d shots loaded, %d saved', [Dst.Count, Src.Count]);
      Exit;
    end;
    for i := 0 to Src.Count-1 do
    begin
      if (Abs(Dst.InitialTime[i] - Src.InitialTime[i]) > Tol) or
         (Abs(Dst.FinalTime[i] - Src.FinalTime[i]) > Tol) then
      begin
        AReason := Format('shot %d: %d-%d, saved %d-%d', [i+1, Dst.InitialTime[i],
          Dst.FinalTime[i], Src.InitialTime[i], Src.FinalTime[i]]);
        Exit;
      end;
      // "Shot 2 [1 dynamic frames]": the metadata of each shot is kept
      if Dst.Text[i] <> Src.Text[i] then
      begin
        AReason := Format('shot %d: "%s", saved "%s"', [i+1, Dst.Text[i], Src.Text[i]]);
        Exit;
      end;
    end;
    Result := True;
  finally
    Src.Free;
    Dst.Free;
    if FileExists(FileName) then DeleteFile(FileName);
  end;
end;

// -----------------------------------------------------------------------------

function TestFormat(const F: TUWSubtitleFormats; const ATempDir: String; out AReason: String): Boolean;
var
  Src, Dst: TUWSubtitles;
  FPSInfo: TFPSInfo;
  i, Tol: Integer;
  FileName, a, b: String;
  Detected: TUWSubtitleFormats;
begin
  if F = sfDolbyVision then
    Exit(TestDolbyVision(ATempDir, AReason));

  Result := False;
  AReason := '';
  FPSInfo.FPS := FPS;
  FPSInfo.Mode := Default(TTimecodeMode);
  Tol := Precision(F);
  Src := TUWSubtitles.Create;
  Dst := TUWSubtitles.Create;
  try
    // the first extension of the format: '*.vtt;*.webvtt' -> '.vtt'
    a := Src.FormatExtensions(F);
    if Pos(';', a) > 0 then a := Copy(a, 1, Pos(';', a)-1);
    a := StringReplace(a, '*', '', []);
    FileName := ConcatPaths([ATempDir, 'roundtrip_' + FormatToName(F, True) + a]);

    Src.FrameRate := FPS;
    for i := 0 to High(Samples) do
      if AsciiOnly(F) and (i = 2) then
        Src.Add(Samples[i].Ini, Samples[i].Fin, 'Nandu, cafe y accion', '')
      else
        Src.Add(Samples[i].Ini, Samples[i].Fin, StringReplace(Samples[i].Text, #10, LineEnding, [rfReplaceAll]), '');

    try
      if not Src.SaveToFile(FileName, FPSInfo, TEncoding.UTF8, F, smText) then
      begin
        AReason := 'save failed';
        Exit;
      end;
    except
      on E: Exception do
      begin
        AReason := 'save raised ' + E.ClassName + ': ' + E.Message;
        Exit;
      end;
    end;

    // detected by its content
    try
      Detected := Dst.GetFormatFromFile(FileName);
    except
      Detected := sfInvalid;
    end;

    try
      if not Dst.LoadFromFile(FileName, TEncoding.UTF8, FPSInfo, F) then
      begin
        AReason := 'load failed';
        Exit;
      end;
    except
      on E: Exception do
      begin
        AReason := 'load raised ' + E.ClassName + ': ' + E.Message;
        Exit;
      end;
    end;

    if Dst.Count <> Src.Count then
    begin
      AReason := Format('%d entries loaded, %d saved', [Dst.Count, Src.Count]);
      Exit;
    end;

    for i := 0 to Src.Count-1 do
    begin
      if Abs(Dst.InitialTime[i] - Src.InitialTime[i]) > Tol then
      begin
        AReason := Format('entry %d: start %d, saved %d', [i+1, Dst.InitialTime[i], Src.InitialTime[i]]);
        Exit;
      end;
      if not NoFinalTime(F) and (Abs(Dst.FinalTime[i] - Src.FinalTime[i]) > Tol) then
      begin
        AReason := Format('entry %d: end %d, saved %d', [i+1, Dst.FinalTime[i], Src.FinalTime[i]]);
        Exit;
      end;
      a := Plain(Src.Text[i]);
      b := Plain(Dst.Text[i]);
      if a <> b then
      begin
        AReason := Format('entry %d: text "%s", saved "%s"', [i+1, b, a]);
        Exit;
      end;
    end;

    if Detected <> F then
      AReason := 'not detected (' + FormatToName(Detected) + '), loads with its format';
    Result := True;
  finally
    Src.Free;
    Dst.Free;
    if FileExists(FileName) then DeleteFile(FileName);
  end;
end;

// -----------------------------------------------------------------------------

// the <font> tags of SubRip and the other formats with HTML tags: the color is
// read however it is written, and the text around it doesn't change
function TestFontTags(out AReason: String): Boolean;
const
  Tests: array[0..14] of array[0..1] of String = (
    ('<font color="#FFFF00">a</font>',                 '{\c&00FFFF&}a{\c}'),
    ('<font color="FFFF00">a</font>',                  '{\c&00FFFF&}a{\c}'),
    ('<font color=#FFFF00>a</font>',                   '{\c&00FFFF&}a{\c}'),
    ('<font color=''#FFFF00''>a</font>',               '{\c&00FFFF&}a{\c}'),
    ('<FONT COLOR="#FF0">a</FONT>',                    '{\c&00FFFF&}a{\c}'),
    ('<font color="yellow">a</font>',                  '{\c&00FFFF&}a{\c}'),
    ('<font color="white">a</font>',                   '{\c&FFFFFF&}a{\c}'),
    ('This is <font color="red">RED</font>.',          'This is {\c&0000FF&}RED{\c}.'),
    ('<font color="#FFFF00" face="Arial">a</font>',    '{\c&00FFFF&}a{\c}'),
    ('<font face="Arial" size="20" color=blue>a</font>', '{\c&FF0000&}a{\c}'),
    // without color: removed with its </font>, not the one of the color
    ('<font face="Arial">a</font>',                    'a'),
    ('<font size="8">a <font color="red">b</font> c</font>', 'a {\c&0000FF&}b{\c} c'),
    // not a color, or not a tag: the same text
    ('<font color="unknown">a</font>',                 '<font color="unknown">a</font>'),
    ('a < b, <font',                                   'a < b, <font'),
    ('Ñ <font color="lime">é</font> ñ',                'Ñ {\c&00FF00&}é{\c} ñ')
  );
var
  i: Integer;
  s: String;
begin
  AReason := '';
  for i := 0 to High(Tests) do
  begin
    s := HTMLTagsToTS(Tests[i][0]);
    if s <> Tests[i][1] then
    begin
      AReason := Format('%s: "%s", expected "%s"', [Tests[i][0], s, Tests[i][1]]);
      Exit(False);
    end;
  end;
  Result := True;
end;

// -----------------------------------------------------------------------------

// the tags of ASS when saving as SubRip: several can be in one block, and the
// ones that SubRip doesn't have are removed. In a file that was not ASS they
// are kept
function TestOverrideTags(const ATempDir: String; out AReason: String): Boolean;
const
  Tests: array[0..8] of array[0..2] of String = ( // text, from ASS, from others
    ('{\i1}a{\i0} b',                 '<i>a</i> b',             '<i>a</i> b'),
    ('{\b1\i1}a{\b0\i0} b',           '<b><i>a</b></i> b',      '<b><i>a</b></i> b'),
    ('{\i1\pos(10,20)}a',            '<i>a',                   '<i>{\pos(10,20)}a'),
    ('{\an8\i1}a',                   '<i>a',                   '{\an8}<i>a'),
    ('{\bord2\c&00FFFF&}a{\c}',      '<font color="#FFFF00">a</font>', '{\bord2}<font color="#FFFF00">a</font>'),
    ('{\fad(200,200)}a',             'a',                      '{\fad(200,200)}a'),
    ('{\k20}a{\k30}b',               'ab',                     '{\k20}a{\k30}b'),
    // the ones of an animation are not of the text
    ('{\t(0,500,\c&00FFFF&\i1)}a',   'a',                      '{\t(0,500,\c&00FFFF&\i1)}a'),
    // not tags: the same text
    ('{a} {\i1 {\b1}b {\i1',          '{a} {\i1 <b>b {\i1',      '{a} {\i1 <b>b {\i1')
  );
var
  Src, Dst: TUWSubtitles;
  Lines   : TStringList;
  FPSInfo : TFPSInfo;
  FileName: String;
  i       : Integer;

  // text of each entry of the SRT file: number, times, text and a blank line
  function Check(const AColumn: Integer): Boolean;
  var
    i: Integer;
  begin
    Lines.LoadFromFile(FileName + '.srt');
    for i := 0 to High(Tests) do
      if (Lines.Count <= i*4+2) or (Lines[i*4+2] <> Tests[i][AColumn]) then
      begin
        AReason := Format('%s, expected "%s", saved: %s', [Tests[i][0], Tests[i][AColumn], Lines.CommaText]);
        Exit(False);
      end;
    Result := True;
  end;

begin
  AReason  := '';
  Result   := False;
  FileName := ConcatPaths([ATempDir, 'tags']);
  FPSInfo.FPS  := FPS;
  FPSInfo.Mode := Default(TTimecodeMode);
  Src   := TUWSubtitles.Create;
  Dst   := TUWSubtitles.Create;
  Lines := TStringList.Create;
  try
    for i := 0 to High(Tests) do
      Src.Add(1000 + i*2000, 2000 + i*2000, Tests[i][0], '');

    Src.SaveToFile(FileName + '.ass', FPSInfo, TEncoding.UTF8, sfAdvancedSubStationAlpha, smText);
    Dst.LoadFromFile(FileName + '.ass', TEncoding.UTF8, FPSInfo, sfAdvancedSubStationAlpha);
    Dst.SaveToFile(FileName + '.srt', FPSInfo, TEncoding.UTF8, sfSubRip, smText);
    if not Check(1) then Exit;

    Src.SaveToFile(FileName + '.srt', FPSInfo, TEncoding.UTF8, sfSubRip, smText);
    Result := Check(2);
  finally
    Src.Free;
    Dst.Free;
    Lines.Free;
    DeleteFile(FileName + '.ass');
    DeleteFile(FileName + '.srt');
  end;
end;

// -----------------------------------------------------------------------------

var
  F: TUWSubtitleFormats;
  Reason, TempDir: String;
  Failed, Passed, Warned, i: Integer;
  Known: TStringList;
begin
  Verbose := (ParamCount > 0) and (ParamStr(1) = '-v');
  TempDir := ConcatPaths([GetTempDir(False), 'tero-roundtrip']);
  ForceDirectories(TempDir);

  // formats that fail today, by name: listed so CI catches new regressions;
  // remove a line once its format is fixed
  Known := TStringList.Create;
  try
    if FileExists(ConcatPaths([ExtractFilePath(ParamStr(0)), 'known-failures.txt'])) then
      Known.LoadFromFile(ConcatPaths([ExtractFilePath(ParamStr(0)), 'known-failures.txt']));
    // "Name  # why": only the name; lines of comments and empty ones out
    for i := Known.Count-1 downto 0 do
    begin
      if Pos('#', Known[i]) > 0 then
        Known[i] := Copy(Known[i], 1, Pos('#', Known[i])-1);
      Known[i] := Trim(Known[i]);
      if Known[i] = '' then Known.Delete(i);
    end;

    Failed := 0;
    Passed := 0;
    Warned := 0;
    for F := Succ(sfInvalid) to High(TUWSubtitleFormats) do
    begin
      if TestFormat(F, TempDir, Reason) then
      begin
        Inc(Passed);
        if Reason <> '' then
        begin
          Inc(Warned);
          WriteLn('WARN  ', FormatToName(F), ': ', Reason);
        end
        else if Verbose then
          WriteLn('ok    ', FormatToName(F));
      end
      else if Known.IndexOf(FormatToName(F)) >= 0 then
        WriteLn('known ', FormatToName(F), ': ', Reason)
      else
      begin
        Inc(Failed);
        WriteLn('FAIL  ', FormatToName(F), ': ', Reason);
      end;
    end;
  finally
    Known.Free;
  end;

  if not TestFontTags(Reason) then
  begin
    Inc(Failed);
    WriteLn('FAIL  <font> tags: ', Reason);
  end
  else if Verbose then
    WriteLn('ok    <font> tags');

  if not TestOverrideTags(TempDir, Reason) then
  begin
    Inc(Failed);
    WriteLn('FAIL  tags of ASS in SubRip: ', Reason);
  end
  else if Verbose then
    WriteLn('ok    tags of ASS in SubRip');

  WriteLn(Format('%d formats passed (%d with warnings), %d failed', [Passed, Warned, Failed]));
  if Failed > 0 then Halt(1);
end.
