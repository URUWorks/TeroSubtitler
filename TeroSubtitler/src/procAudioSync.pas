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

unit procAudioSync;

// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math;

// Automatic synchronization of the subtitles with the audio, without
// transcribing it (as ffsubsync does):
//
// 1. Where there is voice in the audio, frame by frame (10 ms): the energy of
//    the band of the voice against the noise floor around it (a simple
//    voice activity detection, DetectSpeechFromWave).
// 2. Where there is an entry, in the same frames.
// 3. The delay that makes both match the most, by cross correlation (FFT):
//    every frame where both have voice or both don't adds, every frame where
//    only one has voice subtracts.
// 4. The same with the entries stretched to the usual differences of frame
//    rate (a subtitle of 25 fps for a video of 23.976...), the best one wins.
//
// The new time of each entry is Time * Ratio + Offset (the times of the
// media, without the video offset of Tero).

const
  AudioSyncFrameMs = 10; // the frames of the voice detection

type

  TSpeechArray = array of Single; // 0 (no voice) .. 1 (voice), one per frame

  TAudioSyncInterval = record
    InitialTime,
    FinalTime  : Integer; // ms
  end;
  TAudioSyncIntervals = array of TAudioSyncInterval;

  { TAudioSyncResult }

  TAudioSyncResult = record
    Found      : Boolean;
    OffsetMs   : Integer; // new = Round(old * Ratio) + OffsetMs
    Ratio      : Double;  // 1 = same speed
    FromFPS,              // the change of frame rate of Ratio (0 if none)
    ToFPS      : Double;
    Confidence : Double;  // how much the best match stands out (z-score)
    Agreement  : Double;  // 0..1, the frames that match with the best delay
    // with the same speed, to tell how much the change of fps adds
    SameSpeedOffsetMs   : Integer;
    SameSpeedConfidence : Double;
  end;

  // APercent 0..100 of the step; ACancel to stop
  TAudioSyncProgressCB = procedure(const APercent: Integer; var ACancel: Boolean);

// the voice of a wave file (PCM 16 bits, any rate and channels, as the one of
// ffmpeg -ar 16000 -ac 1 -c:a pcm_s16le). False if it can't be read or it was
// cancelled
function DetectSpeechFromWave(const AFileName: String; out ASpeech: TSpeechArray; const ACB: TAudioSyncProgressCB = NIL): Boolean;

// the same from samples already in memory (mono, ASampleRate), used by the
// tests
function DetectSpeechFromSamples(const ASamples: array of SmallInt; const ASampleRate: Integer): TSpeechArray;

// the best delay (and speed if ADetectFPS) for the entries AIntervals (media
// times, ms) against the voice. AMaxOffsetMs limits the delay searched
function FindAudioSync(const ASpeech: TSpeechArray; const AIntervals: TAudioSyncIntervals; const AMaxOffsetMs: Integer; const ADetectFPS: Boolean; const ACB: TAudioSyncProgressCB = NIL): TAudioSyncResult;

// the time ATime (media time, ms) with the result applied
function AudioSyncTime(const ATime: Integer; const AResult: TAudioSyncResult): Integer;

// how sure it is: 2 = high, 1 = medium, 0 = low (probably wrong)
function AudioSyncConfidenceLevel(const AResult: TAudioSyncResult): Integer;

// -----------------------------------------------------------------------------

implementation

type
  TDoubleArray = array of Double;

  { TSpeechDetector }

  // the frames of the voice from the samples, given in pieces of any size
  TSpeechDetector = class
  private
    FSampleRate   : Integer;
    FFrameSize    : Integer;
    FFrameCount   : Integer; // samples in the current frame
    FFrameSum     : Double;
    FEnergy       : TDoubleArray; // dB of each frame
    FCount        : Integer;
    // biquads: high pass (~200 Hz) and low pass (~3500 Hz), the band of the voice
    hb0, hb1, hb2, ha1, ha2 : Double;
    lb0, lb1, lb2, la1, la2 : Double;
    hx1, hx2, hy1, hy2      : Double;
    lx1, lx2, ly1, ly2      : Double;
    procedure AddEnergy(const AValue: Double);
  public
    constructor Create(const ASampleRate: Integer);
    procedure AddSample(const AValue: Double); inline;
    function GetSpeech: TSpeechArray;
  end;

// -----------------------------------------------------------------------------

procedure BiquadCoefficients(const AHighPass: Boolean; const AFreq, ASampleRate: Double; out b0, b1, b2, a1, a2: Double);
var
  w, cs, alpha, a0: Double;
begin
  // RBJ audio EQ cookbook, Q = 1/sqrt(2)
  w     := 2 * Pi * Min(AFreq, ASampleRate * 0.45) / ASampleRate;
  cs    := Cos(w);
  alpha := Sin(w) / (2 * 0.7071);
  a0    := 1 + alpha;
  if AHighPass then
  begin
    b0 := ((1 + cs) / 2) / a0;
    b1 := -(1 + cs) / a0;
    b2 := b0;
  end
  else
  begin
    b0 := ((1 - cs) / 2) / a0;
    b1 := (1 - cs) / a0;
    b2 := b0;
  end;
  a1 := (-2 * cs) / a0;
  a2 := (1 - alpha) / a0;
end;

// -----------------------------------------------------------------------------

{ TSpeechDetector }

// -----------------------------------------------------------------------------

constructor TSpeechDetector.Create(const ASampleRate: Integer);
begin
  FSampleRate := Max(ASampleRate, 8000);
  FFrameSize  := Max(1, (FSampleRate * AudioSyncFrameMs) div 1000);
  FFrameCount := 0;
  FFrameSum   := 0;
  FCount      := 0;
  SetLength(FEnergy, 0);
  BiquadCoefficients(True, 200, FSampleRate, hb0, hb1, hb2, ha1, ha2);
  BiquadCoefficients(False, 3500, FSampleRate, lb0, lb1, lb2, la1, la2);
  hx1 := 0; hx2 := 0; hy1 := 0; hy2 := 0;
  lx1 := 0; lx2 := 0; ly1 := 0; ly2 := 0;
end;

// -----------------------------------------------------------------------------

procedure TSpeechDetector.AddEnergy(const AValue: Double);
begin
  if FCount >= Length(FEnergy) then
    SetLength(FEnergy, Max(1024, Length(FEnergy) * 2));
  FEnergy[FCount] := AValue;
  Inc(FCount);
end;

// -----------------------------------------------------------------------------

procedure TSpeechDetector.AddSample(const AValue: Double);
var
  h, l: Double;
begin
  h := hb0*AValue + hb1*hx1 + hb2*hx2 - ha1*hy1 - ha2*hy2;
  hx2 := hx1; hx1 := AValue; hy2 := hy1; hy1 := h;
  l := lb0*h + lb1*lx1 + lb2*lx2 - la1*ly1 - la2*ly2;
  lx2 := lx1; lx1 := h; ly2 := ly1; ly1 := l;
  // denormals of a long silence
  if Abs(hy1) < 1e-20 then hy1 := 0;
  if Abs(ly1) < 1e-20 then ly1 := 0;

  FFrameSum := FFrameSum + l*l;
  Inc(FFrameCount);
  if FFrameCount = FFrameSize then
  begin
    AddEnergy(10 * Log10(FFrameSum / FFrameSize + 1e-10));
    FFrameSum   := 0;
    FFrameCount := 0;
  end;
end;

// -----------------------------------------------------------------------------

// the minimum of A in a window of ARadius at each side (van Herk/Gil-Werman)
function SlidingMin(const A: TDoubleArray; const ACount, ARadius: Integer): TDoubleArray;
var
  w, i, j, n, s, e: Integer;
  g, h: TDoubleArray;
begin
  Result := NIL;
  SetLength(Result, ACount);
  if ACount = 0 then Exit;
  w := 2 * ARadius + 1;
  // the array padded with ARadius at each side (+Inf), blocks of w
  n := ACount + 2 * ARadius;
  n := ((n + w - 1) div w) * w;
  SetLength(g, n);
  SetLength(h, n);
  for i := 0 to n-1 do
  begin
    j := i - ARadius;
    if (j >= 0) and (j < ACount) then
      g[i] := A[j]
    else
      g[i] := Infinity;
    h[i] := g[i];
  end;
  i := 0;
  while i < n do
  begin
    for j := i+1 to i+w-1 do
      if g[j-1] < g[j] then g[j] := g[j-1];
    for j := i+w-2 downto i do
      if h[j+1] < h[j] then h[j] := h[j+1];
    Inc(i, w);
  end;
  // window [i, i+w-1] of the padded array = centered on i of A
  for i := 0 to ACount-1 do
  begin
    s := i;
    e := i + w - 1;
    Result[i] := Min(h[s], g[e]);
  end;
end;

// -----------------------------------------------------------------------------

// moving average of A (a window of ARadius at each side)
function MovingAverage(const A: TSpeechArray; const ARadius: Integer): TSpeechArray;
var
  i, n, lo, hi: Integer;
  sum: Double;
begin
  n := Length(A);
  Result := NIL;
  SetLength(Result, n);
  if n = 0 then Exit;
  sum := 0;
  lo := 0;
  hi := -1;
  for i := 0 to n-1 do
  begin
    while hi < Min(n-1, i + ARadius) do
    begin
      Inc(hi);
      sum := sum + A[hi];
    end;
    while lo < i - ARadius do
    begin
      sum := sum - A[lo];
      Inc(lo);
    end;
    Result[i] := sum / (hi - lo + 1);
  end;
end;

// -----------------------------------------------------------------------------

procedure SortDoubles(var A: TDoubleArray; L, R: Integer);
var
  i, j: Integer;
  p, t: Double;
begin
  while L < R do
  begin
    i := L;
    j := R;
    p := A[(L + R) div 2];
    repeat
      while A[i] < p do Inc(i);
      while A[j] > p do Dec(j);
      if i <= j then
      begin
        t := A[i]; A[i] := A[j]; A[j] := t;
        Inc(i);
        Dec(j);
      end;
    until i > j;
    // the smaller part by recursion, the other one in the loop
    if (j - L) < (R - i) then
    begin
      if L < j then SortDoubles(A, L, j);
      L := i;
    end
    else
    begin
      if i < R then SortDoubles(A, i, R);
      R := j;
    end;
  end;
end;

// -----------------------------------------------------------------------------

function TSpeechDetector.GetSpeech: TSpeechArray;
const
  AboveFloorDb = 9;   // the voice is this much above the noise floor around it
  SlopeDb      = 3;   // the softness of the decision
  RangeDb      = 45;  // nothing more than this below the loud parts is voice
  FloorRadius  = 150; // frames (1.5 s at each side)
  CloseRadius  = 15;  // gaps of up to 300 ms between words are voice
var
  i, n: Integer;
  smooth, floor, sorted, tmp: TDoubleArray;
  loud, x: Double;
  s: TSpeechArray;
begin
  // the last part of a frame
  if FFrameCount > FFrameSize div 2 then
    AddEnergy(10 * Log10(FFrameSum / FFrameCount + 1e-10));
  FFrameCount := 0;
  FFrameSum   := 0;

  n := FCount;
  Result := NIL;
  if n = 0 then Exit;

  // the energy smoothed over 50 ms
  s := NIL;
  SetLength(s, n);
  for i := 0 to n-1 do s[i] := FEnergy[i];
  s := MovingAverage(s, 2);
  smooth := NIL;
  SetLength(smooth, n);
  for i := 0 to n-1 do smooth[i] := s[i];

  // the noise floor: its minimum around
  floor := SlidingMin(smooth, n, FloorRadius);

  // the loud parts of the whole audio: the 98 percentile (of a sample of
  // the frames, enough and faster than sorting them all)
  sorted := NIL;
  SetLength(sorted, Min(n, 20000));
  for i := 0 to High(sorted) do
    sorted[i] := smooth[Int64(i) * n div Length(sorted)];
  SortDoubles(sorted, 0, High(sorted));
  loud := sorted[Trunc(High(sorted) * 0.98)];

  for i := 0 to n-1 do
  begin
    if smooth[i] < loud - RangeDb then
      s[i] := 0
    else
    begin
      x := (smooth[i] - floor[i] - AboveFloorDb) / SlopeDb;
      if x > 30 then
        s[i] := 1
      else if x < -30 then
        s[i] := 0
      else
        s[i] := 1 / (1 + Exp(-x));
    end;
  end;

  // closing: the short pauses between words are voice too (as in the
  // entries), max then min
  tmp := NIL;
  SetLength(tmp, n);
  for i := 0 to n-1 do tmp[i] := -s[i];
  tmp := SlidingMin(tmp, n, CloseRadius); // -max
  for i := 0 to n-1 do tmp[i] := -tmp[i];
  tmp := SlidingMin(tmp, n, CloseRadius);

  SetLength(Result, n);
  for i := 0 to n-1 do Result[i] := tmp[i];
  SetLength(FEnergy, 0);
end;

// -----------------------------------------------------------------------------

function DetectSpeechFromSamples(const ASamples: array of SmallInt; const ASampleRate: Integer): TSpeechArray;
var
  d: TSpeechDetector;
  i: Integer;
begin
  d := TSpeechDetector.Create(ASampleRate);
  try
    for i := 0 to High(ASamples) do
      d.AddSample(ASamples[i] / 32768);
    Result := d.GetSpeech;
  finally
    d.Free;
  end;
end;

// -----------------------------------------------------------------------------

function DetectSpeechFromWave(const AFileName: String; out ASpeech: TSpeechArray; const ACB: TAudioSyncProgressCB = NIL): Boolean;
var
  fs: TFileStream;
  d: TSpeechDetector;
  id: array[0..3] of AnsiChar;
  size, dataSize, dataLeft, total: Int64;
  chunk: LongWord;
  fmtTag, channels, bits: Word;
  rate: LongWord;
  buf: array of SmallInt;
  i, j, k, n, got: Integer;
  sum: Double;
  cancel, hasFmt: Boolean;
  lastPct: Integer;
begin
  Result := False;
  ASpeech := NIL;
  if not FileExists(AFileName) then Exit;

  fs := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    // RIFF....WAVE
    if fs.Read(id, 4) <> 4 then Exit;
    if id <> 'RIFF' then Exit;
    fs.ReadDWord;
    if (fs.Read(id, 4) <> 4) or (id <> 'WAVE') then Exit;

    hasFmt   := False;
    channels := 1;
    bits     := 16;
    rate     := 16000;
    fmtTag   := 1;
    dataSize := -1;
    while fs.Position + 8 <= fs.Size do
    begin
      fs.Read(id, 4);
      chunk := LEtoN(fs.ReadDWord);
      if id = 'fmt ' then
      begin
        fmtTag   := LEtoN(fs.ReadWord);
        channels := LEtoN(fs.ReadWord);
        rate     := LEtoN(fs.ReadDWord);
        fs.ReadDWord; // bytes per second
        fs.ReadWord;  // block align
        bits     := LEtoN(fs.ReadWord);
        fs.Seek(Int64(chunk) - 16 + (chunk and 1), soCurrent);
        hasFmt := True;
      end
      else if id = 'data' then
      begin
        dataSize := chunk;
        // ffmpeg writing to a pipe or cut: the size isn't known, up to the end
        if (dataSize = 0) or (dataSize = $FFFFFFFF) or (fs.Position + dataSize > fs.Size) then
          dataSize := fs.Size - fs.Position;
        Break;
      end
      else
        fs.Seek(Int64(chunk) + (chunk and 1), soCurrent);
    end;

    // PCM (or extensible) 16 bits only, the one we extract
    if not hasFmt or (dataSize <= 0) or (bits <> 16) or (channels = 0) or
      not ((fmtTag = 1) or (fmtTag = $FFFE)) then Exit;

    d := TSpeechDetector.Create(rate);
    try
      SetLength(buf, 65536 * channels);
      total    := dataSize;
      dataLeft := dataSize;
      cancel   := False;
      lastPct  := -1;
      while dataLeft > 0 do
      begin
        size := Min(dataLeft, Int64(Length(buf)) * 2);
        got  := fs.Read(buf[0], size);
        if got <= 0 then Break;
        Dec(dataLeft, got);
        n := got div (2 * channels);
        k := 0;
        for i := 0 to n-1 do
        begin
          if channels = 1 then
            d.AddSample(SmallInt(LEtoN(buf[k])) / 32768)
          else
          begin
            sum := 0;
            for j := 0 to channels-1 do
              sum := sum + SmallInt(LEtoN(buf[k+j]));
            d.AddSample(sum / (32768 * channels));
          end;
          Inc(k, channels);
        end;

        if Assigned(ACB) and (total > 0) and (lastPct <> (total - dataLeft) * 100 div total) then
        begin
          lastPct := (total - dataLeft) * 100 div total;
          ACB(lastPct, cancel);
          if cancel then Exit;
        end;
      end;
      ASpeech := d.GetSpeech;
      Result  := Length(ASpeech) > 0;
    finally
      d.Free;
    end;
  finally
    fs.Free;
  end;
end;

// -----------------------------------------------------------------------------

{ FFT }

// -----------------------------------------------------------------------------

type

  { TFFT }

  // radix 2 in place, of N (a power of 2) complex values
  TFFT = class
  private
    FN    : Integer;
    FCos,
    FSin  : TDoubleArray;
    FBits : Integer;
  public
    constructor Create(const AN: Integer);
    procedure Transform(var Re, Im: TDoubleArray; const AInverse: Boolean);
    property N: Integer read FN;
  end;

constructor TFFT.Create(const AN: Integer);
var
  i: Integer;
begin
  FN := AN;
  FBits := 0;
  while (1 shl FBits) < FN do Inc(FBits);
  SetLength(FCos, FN div 2);
  SetLength(FSin, FN div 2);
  for i := 0 to FN div 2 - 1 do
  begin
    FCos[i] := Cos(2 * Pi * i / FN);
    FSin[i] := Sin(2 * Pi * i / FN);
  end;
end;

procedure TFFT.Transform(var Re, Im: TDoubleArray; const AInverse: Boolean);
var
  i, j, k, m, half, step, tw: Integer;
  tr, ti, wr, wi, sgn: Double;
begin
  // bit reversal
  j := 0;
  for i := 0 to FN - 2 do
  begin
    if i < j then
    begin
      tr := Re[i]; Re[i] := Re[j]; Re[j] := tr;
      ti := Im[i]; Im[i] := Im[j]; Im[j] := ti;
    end;
    k := FN shr 1;
    while (k > 0) and (j and k <> 0) do
    begin
      j := j xor k;
      k := k shr 1;
    end;
    j := j or k;
  end;

  if AInverse then sgn := 1 else sgn := -1;
  m := 2;
  while m <= FN do
  begin
    half := m shr 1;
    step := FN div m;
    i := 0;
    while i < FN do
    begin
      tw := 0;
      for k := i to i + half - 1 do
      begin
        wr := FCos[tw];
        wi := sgn * FSin[tw];
        j  := k + half;
        tr := Re[j] * wr - Im[j] * wi;
        ti := Re[j] * wi + Im[j] * wr;
        Re[j] := Re[k] - tr;
        Im[j] := Im[k] - ti;
        Re[k] := Re[k] + tr;
        Im[k] := Im[k] + ti;
        Inc(tw, step);
      end;
      Inc(i, m);
    end;
    m := m shl 1;
  end;

  if AInverse then
    for i := 0 to FN - 1 do
    begin
      Re[i] := Re[i] / FN;
      Im[i] := Im[i] / FN;
    end;
end;

// -----------------------------------------------------------------------------

{ Sync }

// -----------------------------------------------------------------------------

type
  TFPSChange = record
    FromFPS, ToFPS: Double;
  end;

const
  // the subtitle was made for FromFPS, the video is ToFPS (24/23.976 is also
  // 30/29.97). The usual ones: NTSC film, PAL speed-up
  FPSChanges: array[0..6] of TFPSChange = (
    (FromFPS: 0;      ToFPS: 0),
    (FromFPS: 24;     ToFPS: 23.976),
    (FromFPS: 23.976; ToFPS: 24),
    (FromFPS: 25;     ToFPS: 24),
    (FromFPS: 24;     ToFPS: 25),
    (FromFPS: 25;     ToFPS: 23.976),
    (FromFPS: 23.976; ToFPS: 25)
  );

  // a change of speed must match clearly better than the same speed
  FPSChangeMinGain = 1.03;

// -----------------------------------------------------------------------------

function FPSRatio(const AIndex: Integer): Double;
begin
  if FPSChanges[AIndex].ToFPS = 0 then
    Result := 1
  else
    Result := FPSChanges[AIndex].FromFPS / FPSChanges[AIndex].ToFPS;
end;

// -----------------------------------------------------------------------------

function AudioSyncTime(const ATime: Integer; const AResult: TAudioSyncResult): Integer;
begin
  if not AResult.Found then
    Result := ATime
  else
    Result := Round(ATime * AResult.Ratio) + AResult.OffsetMs;
end;

// -----------------------------------------------------------------------------

function AudioSyncConfidenceLevel(const AResult: TAudioSyncResult): Integer;
begin
  if not AResult.Found or (AResult.Confidence < 5) then
    Result := 0
  else if AResult.Confidence < 7 then
    Result := 1
  else
    Result := 2;
end;

// -----------------------------------------------------------------------------

// the correlation of the whole entries centers them on the voice: as they
// last more than it (the reading time), they end up early. Their starts
// tell it better: the voice starts there, with no voice just before. The
// best delay near ACoarseMs (frames of 10 ms) for the starts
function RefineByStarts(const ASpeech: TSpeechArray; const AIntervals: TAudioSyncIntervals; const ARatio: Double; const ACoarseMs: Integer; const ARadius: Integer = 50): Integer;
const
  W = 30; // 300 ms before and after each start
var
  P: array of Double;
  n, i, f, st, best, coarse: Integer;
  score, bestScore: Double;

  function Sum(const A, B: Integer): Double; // speech of the frames A..B-1
  begin
    Result := P[EnsureRange(B, 0, n)] - P[EnsureRange(A, 0, n)];
  end;

begin
  Result := ACoarseMs;
  n := Length(ASpeech);
  SetLength(P, n + 1);
  P[0] := 0;
  for i := 0 to n-1 do P[i+1] := P[i] + (2 * ASpeech[i] - 1);

  coarse := Round(ACoarseMs / AudioSyncFrameMs);
  best := coarse;
  bestScore := -Infinity;
  for f := coarse - ARadius to coarse + ARadius do
  begin
    score := 0;
    for i := 0 to High(AIntervals) do
    begin
      if AIntervals[i].FinalTime <= AIntervals[i].InitialTime then Continue;
      st := Round(AIntervals[i].InitialTime * ARatio / AudioSyncFrameMs) + f;
      if (st - W < 0) or (st + W > n) then Continue;
      score := score + Sum(st, st + W) - Sum(st - W, st);
    end;
    // the nearest to the coarse one when equal
    if (score > bestScore) or ((score = bestScore) and (Abs(f - coarse) < Abs(best - coarse))) then
    begin
      bestScore := score;
      best := f;
    end;
  end;
  Result := best * AudioSyncFrameMs;
end;

// -----------------------------------------------------------------------------

// 0 (the same speed), 1 (24 -> 23.976) or 2 (23.976 -> 24): the delays of
// the first and the second half of the entries, apart
function NearSpeedByDrift(const ASpeech: TSpeechArray; const AIntervals: TAudioSyncIntervals; const ALagMs: Integer): Integer;
var
  a, b: TAudioSyncIntervals;
  h, lagA, lagB: Integer;
  midA, midB, est: Double;
begin
  Result := 0;
  h := Length(AIntervals) div 2;
  if h < 10 then Exit;
  a := Copy(AIntervals, 0, h);
  b := Copy(AIntervals, h, Length(AIntervals) - h);
  midA := (a[0].InitialTime + a[High(a)].FinalTime) / 2;
  midB := (b[0].InitialTime + b[High(b)].FinalTime) / 2;
  if midB - midA < 60000 then Exit; // too short to tell
  // up to 3 s of drift each
  lagA := RefineByStarts(ASpeech, a, 1, ALagMs, 300);
  lagB := RefineByStarts(ASpeech, b, 1, ALagMs, 300);
  // the speed measured: the times of the second half go further
  est := 1 + (lagB - lagA) / (midB - midA);
  if Abs(est - FPSRatio(1)) < Abs(est - 1) then
    Result := 1
  else if Abs(est - FPSRatio(2)) < Abs(est - 1) then
    Result := 2;
end;

// -----------------------------------------------------------------------------

function FindAudioSync(const ASpeech: TSpeechArray; const AIntervals: TAudioSyncIntervals; const AMaxOffsetMs: Integer; const ADetectFPS: Boolean; const ACB: TAudioSyncProgressCB = NIL): TAudioSyncResult;
type
  TCandidate = record
    Valid      : Boolean;
    Lag        : Integer; // frames
    Rho        : Double;  // normalized correlation
    Z          : Double;
  end;
var
  fft         : TFFT;
  ARe, AIm, BRe, BIm : TDoubleArray;
  frameMs, decim, nA, nB, maxB, N, i, j, k, c, maxLag, lag, bestLag, s, e, cnt : Integer;
  lastEnd, mean, normA, normB, v, best, sum, sum2, sd, r : Double;
  cand        : array of TCandidate;
  inSub       : array of Boolean;
  cancel      : Boolean;
  bestIdx, steps, stepDone : Integer;
  agree, total: Integer;
begin
  Result := Default(TAudioSyncResult);
  Result.Ratio := 1;
  if (Length(ASpeech) = 0) or (Length(AIntervals) = 0) then Exit;

  lastEnd := 0;
  for i := 0 to High(AIntervals) do
    if AIntervals[i].FinalTime > lastEnd then lastEnd := AIntervals[i].FinalTime;
  if lastEnd <= 0 then Exit;

  // the length of the FFT: the voice + the longest entries (stretched) + the
  // delay searched. Frames of 20 ms or more if it gets too long (a film of
  // more than 2 h), the delay doesn't need more precision than that
  decim := 1;
  repeat
    frameMs := AudioSyncFrameMs * decim;
    nA   := (Length(ASpeech) + decim - 1) div decim;
    maxB := Ceil(lastEnd * (25 / 23.976) / frameMs) + 2;
    N := 1;
    while N < nA + maxB + AMaxOffsetMs div frameMs do N := N shl 1;
    if N > (1 shl 21) then decim := decim * 2;
  until (N <= (1 shl 21)) or (decim >= 16);

  maxLag := Min(AMaxOffsetMs div frameMs, N div 2 - 1);

  cancel := False;
  if ADetectFPS then steps := Length(FPSChanges) + 1 else steps := 2;
  stepDone := 0;

  fft := TFFT.Create(N);
  try
    // the voice: from 0..1 to -1..1, without its mean (so the lags where the
    // entries go out of the audio don't win or lose by that)
    SetLength(ARe, N);
    SetLength(AIm, N);
    for i := 0 to nA-1 do
    begin
      v := 0;
      cnt := 0;
      for j := i*decim to Min(High(ASpeech), i*decim + decim - 1) do
      begin
        v := v + ASpeech[j];
        Inc(cnt);
      end;
      ARe[i] := 2 * (v / Max(cnt, 1)) - 1;
    end;
    mean := 0;
    for i := 0 to nA-1 do mean := mean + ARe[i];
    mean := mean / nA;
    normA := 0;
    for i := 0 to nA-1 do
    begin
      ARe[i] := ARe[i] - mean;
      normA := normA + Sqr(ARe[i]);
    end;
    normA := Sqrt(normA);
    if normA = 0 then Exit; // silence
    fft.Transform(ARe, AIm, False);
    Inc(stepDone);
    if Assigned(ACB) then
    begin
      ACB(stepDone * 100 div steps, cancel);
      if cancel then Exit;
    end;

    SetLength(cand, Length(FPSChanges));
    SetLength(BRe, N);
    SetLength(BIm, N);
    for c := 0 to High(FPSChanges) do
    begin
      cand[c].Valid := False;
      if (c > 0) and not ADetectFPS then Continue;
      r := FPSRatio(c);

      // the entries: 1 inside, -1 outside, without the mean
      nB := Ceil(lastEnd * r / frameMs) + 2;
      FillChar(BRe[0], N * SizeOf(Double), 0);
      FillChar(BIm[0], N * SizeOf(Double), 0);
      for i := 0 to nB-1 do BRe[i] := -1;
      for i := 0 to High(AIntervals) do
      begin
        if AIntervals[i].FinalTime <= AIntervals[i].InitialTime then Continue;
        s := Max(0, Round(AIntervals[i].InitialTime * r / frameMs));
        e := Min(nB, Round(AIntervals[i].FinalTime * r / frameMs));
        for j := s to e-1 do BRe[j] := 1;
      end;
      mean := 0;
      for i := 0 to nB-1 do mean := mean + BRe[i];
      mean := mean / nB;
      normB := 0;
      for i := 0 to nB-1 do
      begin
        BRe[i] := BRe[i] - mean;
        normB := normB + Sqr(BRe[i]);
      end;
      normB := Sqrt(normB);
      if normB = 0 then Continue; // all entries or none

      fft.Transform(BRe, BIm, False);
      // A * conj(B)
      for i := 0 to N-1 do
      begin
        v       := ARe[i] * BRe[i] + AIm[i] * BIm[i];
        BIm[i]  := AIm[i] * BRe[i] - ARe[i] * BIm[i];
        BRe[i]  := v;
      end;
      fft.Transform(BRe, BIm, True);

      // BRe[lag mod N] = sum of A[j + lag] * B[j]: the entry at t is the
      // voice at t + lag
      best := -Infinity;
      bestLag := 0;
      sum  := 0;
      sum2 := 0;
      for lag := -maxLag to maxLag do
      begin
        if lag < 0 then k := N + lag else k := lag;
        v := BRe[k];
        sum  := sum + v;
        sum2 := sum2 + v*v;
        if v > best then
        begin
          best := v;
          bestLag := lag;
        end;
      end;
      cnt  := 2 * maxLag + 1;
      mean := sum / cnt;
      sd   := Sqrt(Max(0, sum2 / cnt - mean * mean));

      cand[c].Valid := True;
      cand[c].Lag   := bestLag;
      cand[c].Rho   := best / (normA * normB);
      if sd > 0 then
        cand[c].Z := (best - mean) / sd
      else
        cand[c].Z := 0;

      Inc(stepDone);
      if Assigned(ACB) then
      begin
        ACB(stepDone * 100 div steps, cancel);
        if cancel then Exit;
      end;
    end;
  finally
    fft.Free;
  end;

  if not cand[0].Valid then Exit;

  // the best speed: another one only if it matches clearly better
  bestIdx := 0;
  for c := 1 to High(cand) do
    if cand[c].Valid and (cand[c].Rho > cand[0].Rho * FPSChangeMinGain) and
      (cand[c].Rho > cand[bestIdx].Rho) then
      bestIdx := c;

  // 24 and 23.976 (0.1 %) are too near to tell them apart like that in less
  // than an hour or so: the drift from the first half of the entries to the
  // second one tells it
  if ADetectFPS and (bestIdx = 0) then
    bestIdx := NearSpeedByDrift(ASpeech, AIntervals, cand[0].Lag * frameMs);

  with Result do
  begin
    Found      := True;
    Ratio      := FPSRatio(bestIdx);
    OffsetMs   := RefineByStarts(ASpeech, AIntervals, Ratio, cand[bestIdx].Lag * frameMs);
    FromFPS    := FPSChanges[bestIdx].FromFPS;
    ToFPS      := FPSChanges[bestIdx].ToFPS;
    Confidence := cand[bestIdx].Z;
    SameSpeedOffsetMs   := cand[0].Lag * frameMs;
    SameSpeedConfidence := cand[0].Z;
  end;

  // the frames that match (voice and entry, or neither), from the first
  // entry to the last one, with the result applied
  SetLength(inSub, Length(ASpeech));
  for i := 0 to High(inSub) do inSub[i] := False;
  s := MaxInt;
  e := -1;
  for i := 0 to High(AIntervals) do
  begin
    if AIntervals[i].FinalTime <= AIntervals[i].InitialTime then Continue;
    j := AudioSyncTime(AIntervals[i].InitialTime, Result) div AudioSyncFrameMs;
    k := AudioSyncTime(AIntervals[i].FinalTime, Result) div AudioSyncFrameMs;
    j := Max(0, j);
    k := Min(Length(ASpeech), k);
    if j < s then s := j;
    if k > e then e := k;
    for lag := j to k-1 do inSub[lag] := True;
  end;
  agree := 0;
  total := 0;
  for i := Max(0, s) to Min(High(ASpeech), e-1) do
  begin
    Inc(total);
    if (ASpeech[i] >= 0.5) = inSub[i] then Inc(agree);
  end;
  if total > 0 then
    Result.Agreement := agree / total;
end;

// -----------------------------------------------------------------------------

end.
