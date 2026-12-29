program audiosync;

// Tests of the automatic synchronization with the audio (procAudioSync):
// a synthetic dialogue (syllables of a voice with pauses) over music and
// noise, its entries moved and stretched by known amounts, and the sync has
// to find them again. Exit code 1 if any case fails.
//
//   fpc -Fu../../src audiosync.lpr && ./audiosync

{$mode ObjFPC}{$H+}

uses
  SysUtils, Math, procAudioSync;

const
  Rate     = 16000;
  Minutes  = 25;

type
  TSeg = record S, E: Integer; end; // ms

var
  Samples  : array of SmallInt;
  Segs     : array of TSeg;
  Truth    : TAudioSyncIntervals;
  Speech   : TSpeechArray;
  Failures : Integer = 0;

// -----------------------------------------------------------------------------

procedure AddSample(const AIndex: Integer; const AValue: Double);
var
  v: Double;
begin
  v := Samples[AIndex] + AValue * 32767;
  if v > 32767 then v := 32767;
  if v < -32768 then v := -32768;
  Samples[AIndex] := Round(v);
end;

// -----------------------------------------------------------------------------

// a voice: harmonics of a pitch with formants, in syllables of 120..260 ms
procedure SynthVoice(const AStart, AStop: Integer; const ALevel: Double);
var
  t, syl, sylEnd, i, h: Integer;
  f0, env, v, ph, f1, f2: Double;
begin
  t := AStart;
  while t < AStop do
  begin
    syl := 120 + Random(140);
    sylEnd := Min(AStop, t + syl);
    f0 := 100 + Random(150);
    f1 := 400 + Random(500);
    f2 := 1200 + Random(1200);
    for i := t * Rate div 1000 to sylEnd * Rate div 1000 - 1 do
    begin
      ph := (i - t * Rate div 1000) / ((sylEnd - t) * Rate / 1000);
      env := Sqr(Sin(Pi * ph));
      v := 0;
      for h := 1 to 25 do
        if h * f0 < 4000 then
          v := v + Sin(2 * Pi * h * f0 * i / Rate) *
            (Exp(-Sqr((h*f0 - f1) / 200)) + 0.6 * Exp(-Sqr((h*f0 - f2) / 300)) + 0.05);
      AddSample(i, ALevel * env * v / 3);
    end;
    // a short pause between syllables, sometimes a longer one between words
    t := sylEnd + 10 + Random(40);
    if Random(5) = 0 then Inc(t, 80 + Random(120));
  end;
end;

// -----------------------------------------------------------------------------

procedure BuildAudio;
var
  n, i, t, d, k: Integer;
  chord, chordStart: Integer;
  f: array[0..2] of Double;
  musicLevel: Double;
begin
  RandSeed := 1234;
  n := Minutes * 60 * Rate;
  SetLength(Samples, n);
  for i := 0 to n-1 do Samples[i] := 0;

  // music all the way (chords that change every 2 s, louder in some parts)
  // and some noise
  chordStart := 0;
  chord := -1;
  for i := 0 to n-1 do
  begin
    if (i - chordStart >= 2 * Rate) or (chord < 0) then
    begin
      chordStart := i;
      Inc(chord);
      f[0] := 110 * Power(2, Random(12) / 12);
      f[1] := f[0] * 1.26;
      f[2] := f[0] * 1.5;
    end;
    if (i div (90 * Rate)) mod 4 = 3 then musicLevel := 0.25 else musicLevel := 0.04;
    AddSample(i, musicLevel * (Sin(2*Pi*f[0]*i/Rate) + Sin(2*Pi*f[1]*i/Rate) + Sin(2*Pi*f[2]*i/Rate)) / 3
      + 0.003 * (Random - 0.5));
  end;

  // the dialogue
  SetLength(Segs, 0);
  t := 3000;
  while t < (Minutes * 60 - 10) * 1000 do
  begin
    d := 700 + Random(3500);
    SetLength(Segs, Length(Segs) + 1);
    Segs[High(Segs)].S := t;
    Segs[High(Segs)].E := t + d;
    SynthVoice(t, t + d, 0.35 + Random * 0.3);
    t := t + d + 250 + Random(6000);
  end;

  // the entries: a bit before and after the voice, some lines not
  // subtitled (songs, etc.)
  SetLength(Truth, 0);
  for i := 0 to High(Segs) do
  begin
    if Random(20) = 0 then Continue;
    k := Length(Truth);
    SetLength(Truth, k + 1);
    Truth[k].InitialTime := Segs[i].S - Random(40); // on the voice, a frame before at most
    Truth[k].FinalTime   := Segs[i].E + 200 + Random(500);
  end;
end;

// -----------------------------------------------------------------------------

procedure RunCase(const AName: String; const ARatio: Double; const AOffset: Integer; const AMaxOffset: Integer = 60000);
var
  subs: TAudioSyncIntervals;
  res: TAudioSyncResult;
  i: Integer;
  ok: Boolean;
  t0: QWord;
begin
  // the entries out of sync: true = given * ARatio + AOffset
  SetLength(subs, Length(Truth));
  for i := 0 to High(Truth) do
  begin
    subs[i].InitialTime := Round((Truth[i].InitialTime - AOffset) / ARatio);
    subs[i].FinalTime   := Round((Truth[i].FinalTime - AOffset) / ARatio);
  end;
  t0 := GetTickCount64;
  res := FindAudioSync(Speech, subs, AMaxOffset, True);
  ok := res.Found and SameValue(res.Ratio, ARatio, 1e-6) and (Abs(res.OffsetMs - AOffset) <= 80);
  if not ok then Inc(Failures);
  WriteLn(Format('%-34s %s  offset %7d ms (expected %7d)  ratio %.5f (expected %.5f)  z %.1f  same speed z %.1f  agree %.0f%%  %d ms',
    [AName, BoolToStr(ok, 'OK  ', 'FAIL'), res.OffsetMs, AOffset, res.Ratio, ARatio,
     res.Confidence, res.SameSpeedConfidence, res.Agreement * 100, GetTickCount64 - t0]));
end;

// -----------------------------------------------------------------------------

procedure LongFilm;
const
  Len = 190 * 60 * 1000; // ms
var
  sp: TSpeechArray;
  subs: TAudioSyncIntervals;
  t, d, i, j, n: Integer;
  r: Double;
  res: TAudioSyncResult;
  ok: Boolean;
begin
  RandSeed := 77;
  SetLength(sp, Len div AudioSyncFrameMs);
  for i := 0 to High(sp) do sp[i] := 0;
  SetLength(subs, 0);
  n := 0;
  r := 25 / 23.976; // a PAL subtitle for the film, 2.2 s late
  t := 5000;
  while t < Len - 20000 do
  begin
    d := 700 + Random(3500);
    for j := t div AudioSyncFrameMs to (t + d) div AudioSyncFrameMs do sp[j] := 1;
    SetLength(subs, n + 1);
    subs[n].InitialTime := Round((t - 2200) / r);
    subs[n].FinalTime   := Round((t + d + 400 - 2200) / r);
    Inc(n);
    t := t + d + 250 + Random(6000);
  end;
  for i := 0 to High(sp) do
    if Random(10) = 0 then sp[i] := 1 - sp[i];

  res := FindAudioSync(sp, subs, 60000, True);
  ok := res.Found and SameValue(res.Ratio, r, 1e-6) and (Abs(res.OffsetMs - 2200) <= 40);
  if not ok then Inc(Failures);
  WriteLn(Format('%-34s %s  offset %7d ms (expected %7d)  ratio %.5f (expected %.5f)  z %.1f',
    ['Long film, 25 -> 23.976 fps, +2.2 s', BoolToStr(ok, 'OK  ', 'FAIL'), res.OffsetMs, 2200, res.Ratio, r, res.Confidence]));
end;

// -----------------------------------------------------------------------------

var
  t0: QWord;
  res: TAudioSyncResult;
  rnd: TAudioSyncIntervals;
  i: Integer;
begin
  BuildAudio;
  t0 := GetTickCount64;
  Speech := DetectSpeechFromSamples(Samples, Rate);
  WriteLn(Format('%d min of audio, %d entries, voice detection %d ms', [Minutes, Length(Truth), GetTickCount64 - t0]));

  RunCase('In sync', 1, 0);
  RunCase('Late 2.5 s', 1, 2500);
  RunCase('Early 12.34 s', 1, -12340);
  RunCase('Late 47.8 s', 1, 47800);
  RunCase('25 -> 23.976 fps, +1 s', 25 / 23.976, 1000);
  RunCase('23.976 -> 25 fps, -3.2 s', 23.976 / 25, -3200);
  RunCase('24 -> 23.976 fps', 24 / 23.976, 0);
  RunCase('23.976 -> 24 fps, +0.7 s', 23.976 / 24, 700);
  RunCase('25 -> 24 fps, -20 s', 25 / 24, -20000);
  RunCase('Late 3 min (max 5 min)', 1, 180000, 300000);

  // a long film (3 h 10 min): the correlation goes in frames of 20 ms, the
  // voice given directly (with 10 % of the frames wrong)
  LongFilm;

  // entries that have nothing to do with the audio: low confidence
  RandSeed := 99;
  SetLength(rnd, Length(Truth));
  for i := 0 to High(rnd) do
  begin
    rnd[i].InitialTime := Random(Minutes * 60000);
    rnd[i].FinalTime   := rnd[i].InitialTime + 1000 + Random(3000);
  end;
  res := FindAudioSync(Speech, rnd, 60000, True);
  if AudioSyncConfidenceLevel(res) = 0 then
    WriteLn(Format('%-34s OK    z %.1f (low)', ['Random entries', res.Confidence]))
  else
  begin
    Inc(Failures);
    WriteLn(Format('%-34s FAIL  z %.1f (should be low)', ['Random entries', res.Confidence]));
  end;

  if Failures > 0 then
  begin
    WriteLn(Failures, ' failed');
    Halt(1);
  end;
  WriteLn('All passed');
end.
