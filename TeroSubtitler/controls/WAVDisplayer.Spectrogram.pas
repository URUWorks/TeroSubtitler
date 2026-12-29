{*
 *  URUWorks Waveform Displayer Control
 *
 *  Copyright (C) 2021-2026 URUWorks, uruworks@gmail.com.
 *
 *  This Program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2, or (at your option)
 *  any later version.
 *
 *  This Program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 *  GNU General Public License for more details.
 *}

unit WAVDisplayer.Spectrogram;

// Spectrogram of the audio of the timeline.
//
// It's made while the wave file is read to make the peaks (the .wav is
// deleted after it's loaded), and saved next to the .peak, in a
// ".spectrogram" file (the .peak keeps its format, older versions read it).
//
// The audio is mixed to mono and taken to ~22 kHz, a column is made every
// 20 ms (a Hann window of ~23 ms, FFT of 512 points) and its power is
// grouped in SpectrogramBins bands of the mel scale (up to 11 kHz, where the
// voice is). Each value is a byte: 0..255 = -120..0 dBFS.

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Math;

const
  SpectrogramBins       = 128;   // bands of each column (0 = the lowest)
  SpectrogramColsPerSec = 50;    // a column every 20 ms
  SpectrogramMaxFreq    = 11025; // Hz
  SpectrogramRangeDB    = 120;   // a byte = -SpectrogramRangeDB..0 dBFS

type

  { TSpectrogramData }

  TSpectrogramData = record
    Cols       : Cardinal;
    Bins       : Word;
    SampleRate : Cardinal; // of the (decimated) samples of the columns
    Hop        : Cardinal; // samples between two columns (column c is centered at c * Hop)
    MaxFreq    : Cardinal; // Hz of the top of the highest band
    Data       : array of Byte; // Cols * Bins, column after column
  end;

  { TSpectrogramBuilder }

  TSpectrogramBuilder = class
  private
    FDecimation : Integer; // input samples averaged into one
    FDecCount   : Integer;
    FDecSum     : Single;
    FSampleRate : Integer; // after the decimation
    FFFTSize    : Integer;
    FLog2Size   : Integer;
    FHop        : Integer;
    FRing       : array of Single; // the last FFFTSize samples
    FRingPos    : Integer;
    FTotal      : Int64;           // decimated samples, including the padding at the start
    FInput      : Int64;           // decimated samples of the audio
    FNextEmit   : Int64;
    FWindow     : array of Single;
    FFrameA,
    FFrameB     : array of Single;
    FPending    : Integer;         // frames waiting in FFrameA/FFrameB
    FRe, FIm    : array of Single;
    FPowA,
    FPowB       : array of Single;
    FCosTab,
    FSinTab     : array of Single;
    FBitRev     : array of Integer;
    FBandLo,
    FBandHi     : array of Integer; // FFT bins of each band (FBandLo > FBandHi: interpolated)
    FBandPos    : array of Single;  // fractional FFT bin of the center of each band
    FPowerNorm  : Double;
    FData       : array of Byte;
    FCols       : Cardinal;
    procedure PrepareTables;
    procedure PushSample(const AValue: Single);
    procedure CopyFrame(var AFrame: array of Single);
    procedure ProcessFrames;
    procedure StoreColumn(const APower: array of Single);
  public
    constructor Create(const ASampleRate: Cardinal; const AEstimatedSamples: Int64 = 0);
    // a sample (mono, -1..1) of the audio, at the sample rate of Create
    procedure Feed(const AValue: Single); inline;
    procedure Finish(out AResult: TSpectrogramData);
  end;

procedure ClearSpectrogram(var AData: TSpectrogramData);
function SpectrogramLoaded(const AData: TSpectrogramData): Boolean;
function SaveSpectrogramFile(const AFileName: String; const AData: TSpectrogramData): Boolean;
function LoadSpectrogramFile(const AFileName: String; out AData: TSpectrogramData): Boolean;
// the value (byte) of the loudest part of the spectrogram (99.9%), to show it
// with its own range: a quiet recording looks the same as a loud one
function SpectrogramTopValue(const AData: TSpectrogramData): Integer;

// -----------------------------------------------------------------------------

implementation

const
  SpecFileID  : AnsiString = 'TeroSpec';
  SpecFileVer : Cardinal   = 1;

// -----------------------------------------------------------------------------

function HzToMel(const AHz: Double): Double;
begin
  Result := 2595.0 * Log10(1.0 + AHz / 700.0);
end;

// -----------------------------------------------------------------------------

function MelToHz(const AMel: Double): Double;
begin
  Result := 700.0 * (Power(10.0, AMel / 2595.0) - 1.0);
end;

// -----------------------------------------------------------------------------

procedure ClearSpectrogram(var AData: TSpectrogramData);
begin
  AData.Cols       := 0;
  AData.Bins       := 0;
  AData.SampleRate := 0;
  AData.Hop        := 0;
  AData.MaxFreq    := 0;
  AData.Data       := NIL;
end;

// -----------------------------------------------------------------------------

function SpectrogramLoaded(const AData: TSpectrogramData): Boolean;
begin
  Result := (AData.Cols > 0) and (AData.Bins > 0) and (AData.Hop > 0) and
    (AData.SampleRate > 0) and (Int64(Length(AData.Data)) >= Int64(AData.Cols) * AData.Bins);
end;

// -----------------------------------------------------------------------------

function SaveSpectrogramFile(const AFileName: String; const AData: TSpectrogramData): Boolean;
var
  fs : TFileStream;
begin
  Result := False;
  if not SpectrogramLoaded(AData) then Exit;
  try
    fs := TFileStream.Create(AFileName, fmCreate);
    try
      fs.WriteBuffer(SpecFileID[1], Length(SpecFileID));
      fs.WriteBuffer(SpecFileVer, SizeOf(SpecFileVer));
      fs.WriteBuffer(AData.Cols, SizeOf(AData.Cols));
      fs.WriteBuffer(AData.Bins, SizeOf(AData.Bins));
      fs.WriteBuffer(AData.SampleRate, SizeOf(AData.SampleRate));
      fs.WriteBuffer(AData.Hop, SizeOf(AData.Hop));
      fs.WriteBuffer(AData.MaxFreq, SizeOf(AData.MaxFreq));
      fs.WriteBuffer(AData.Data[0], Int64(AData.Cols) * AData.Bins);
      Result := True;
    finally
      fs.Free;
    end;
  except
    Result := False;
  end;
  // half written (disk full...): not left to be read later
  if not Result and FileExists(AFileName) then
    DeleteFile(AFileName);
end;

// -----------------------------------------------------------------------------

function LoadSpectrogramFile(const AFileName: String; out AData: TSpectrogramData): Boolean;
var
  fs     : TFileStream;
  ID     : AnsiString = '';
  Ver    : Cardinal;
  HdrSize: Integer;
begin
  Result := False;
  ClearSpectrogram(AData);
  if not FileExists(AFileName) then Exit;
  try
    fs := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
    try
      HdrSize := Length(SpecFileID) + SizeOf(Ver) + SizeOf(AData.Cols) +
        SizeOf(AData.Bins) + SizeOf(AData.SampleRate) + SizeOf(AData.Hop) +
        SizeOf(AData.MaxFreq);
      if fs.Size <= HdrSize then Exit;

      SetLength(ID, Length(SpecFileID));
      fs.ReadBuffer(ID[1], Length(SpecFileID));
      fs.ReadBuffer(Ver, SizeOf(Ver));
      fs.ReadBuffer(AData.Cols, SizeOf(AData.Cols));
      fs.ReadBuffer(AData.Bins, SizeOf(AData.Bins));
      fs.ReadBuffer(AData.SampleRate, SizeOf(AData.SampleRate));
      fs.ReadBuffer(AData.Hop, SizeOf(AData.Hop));
      fs.ReadBuffer(AData.MaxFreq, SizeOf(AData.MaxFreq));

      // a damaged file must not make us allocate a huge table
      if (ID <> SpecFileID) or (Ver <> SpecFileVer) or (AData.Cols = 0) or
         (AData.Bins = 0) or (AData.Bins > 1024) or (AData.Hop = 0) or
         (AData.SampleRate = 0) or
         (Int64(AData.Cols) * AData.Bins <> fs.Size - HdrSize) then
      begin
        ClearSpectrogram(AData);
        Exit;
      end;

      SetLength(AData.Data, Int64(AData.Cols) * AData.Bins);
      fs.ReadBuffer(AData.Data[0], Length(AData.Data));
      Result := True;
    finally
      fs.Free;
    end;
  except
    ClearSpectrogram(AData);
    Result := False;
  end;
end;

// -----------------------------------------------------------------------------

function SpectrogramTopValue(const AData: TSpectrogramData): Integer;
var
  Hist  : array[0..255] of Int64;
  i     : Int64;
  Total : Int64;
  Acc   : Int64;
  Step  : Int64;
begin
  Result := 255;
  if not SpectrogramLoaded(AData) then Exit;

  FillChar(Hist, SizeOf(Hist), 0);
  Total := Int64(AData.Cols) * AData.Bins;
  // a sample of the values is enough (long videos)
  Step := Max(1, Total div 2000000);
  i := 0;
  while i < Total do
  begin
    Inc(Hist[AData.Data[i]]);
    Inc(i, Step);
  end;

  Total := 0;
  for Result := 0 to 255 do Inc(Total, Hist[Result]);
  Acc := 0;
  for Result := 255 downto 0 do
  begin
    Inc(Acc, Hist[Result]);
    if Acc * 1000 >= Total then Break;
  end;
  // silence (or nearly): keep a usable range
  Result := Max(Result, 60);
end;

// -----------------------------------------------------------------------------

{ TSpectrogramBuilder }

// -----------------------------------------------------------------------------

constructor TSpectrogramBuilder.Create(const ASampleRate: Cardinal; const AEstimatedSamples: Int64 = 0);
var
  i : Integer;
begin
  inherited Create;

  FDecimation := Max(1, Round(Max(ASampleRate, 1) / 22050));
  FSampleRate := Max(1, Integer(ASampleRate) div FDecimation);
  // ~23 ms of window at 22 kHz, 32 ms at 16 kHz
  FFFTSize  := 512;
  FLog2Size := 9;
  while (FFFTSize > 128) and (FFFTSize * 1000 div FSampleRate > 40) do
  begin
    FFFTSize := FFFTSize div 2;
    Dec(FLog2Size);
  end;
  FHop := Max(1, Round(FSampleRate / SpectrogramColsPerSec));

  SetLength(FRing, FFFTSize);
  FillChar(FRing[0], FFFTSize * SizeOf(Single), 0);
  FRingPos  := 0;
  // the first column is centered at the start of the audio: half a window
  // of silence before it
  FTotal    := 0;
  FInput    := 0;
  FNextEmit := FFFTSize div 2;
  FPending  := 0;
  FDecCount := 0;
  FDecSum   := 0;

  SetLength(FWindow, FFFTSize);
  FPowerNorm := 0;
  for i := 0 to FFFTSize - 1 do
  begin
    FWindow[i] := 0.5 - 0.5 * Cos(2 * Pi * i / FFFTSize);
    FPowerNorm := FPowerNorm + FWindow[i];
  end;
  // a full scale sine = 0 dB
  FPowerNorm := 4.0 / (FPowerNorm * FPowerNorm);

  SetLength(FFrameA, FFFTSize);
  SetLength(FFrameB, FFFTSize);
  SetLength(FRe, FFFTSize);
  SetLength(FIm, FFFTSize);
  SetLength(FPowA, FFFTSize div 2 + 1);
  SetLength(FPowB, FFFTSize div 2 + 1);

  PrepareTables;

  FCols := 0;
  if AEstimatedSamples > 0 then
    SetLength(FData, (AEstimatedSamples div FDecimation div FHop + 2) * SpectrogramBins);
end;

// -----------------------------------------------------------------------------

procedure TSpectrogramBuilder.PrepareTables;
var
  i, j, r   : Integer;
  MaxFreq   : Double;
  MelTop    : Double;
  BinHz     : Double;
  FLo, FHi  : Double;
begin
  SetLength(FCosTab, FFFTSize div 2);
  SetLength(FSinTab, FFFTSize div 2);
  for i := 0 to (FFFTSize div 2) - 1 do
  begin
    FCosTab[i] := Cos(2 * Pi * i / FFFTSize);
    FSinTab[i] := -Sin(2 * Pi * i / FFFTSize);
  end;

  SetLength(FBitRev, FFFTSize);
  for i := 0 to FFFTSize - 1 do
  begin
    r := 0;
    for j := 0 to FLog2Size - 1 do
      if (i and (1 shl j)) <> 0 then
        r := r or (1 shl (FLog2Size - 1 - j));
    FBitRev[i] := r;
  end;

  MaxFreq := Min(SpectrogramMaxFreq, FSampleRate / 2);
  MelTop  := HzToMel(MaxFreq);
  BinHz   := FSampleRate / FFFTSize;

  SetLength(FBandLo, SpectrogramBins);
  SetLength(FBandHi, SpectrogramBins);
  SetLength(FBandPos, SpectrogramBins);
  for i := 0 to SpectrogramBins - 1 do
  begin
    FLo := MelToHz(MelTop * i / SpectrogramBins);
    FHi := MelToHz(MelTop * (i + 1) / SpectrogramBins);
    FBandLo[i]  := Ceil(FLo / BinHz);
    FBandHi[i]  := Min(Floor(FHi / BinHz), FFFTSize div 2);
    FBandPos[i] := Min(((FLo + FHi) / 2) / BinHz, FFFTSize div 2);
  end;
end;

// -----------------------------------------------------------------------------

procedure TSpectrogramBuilder.Feed(const AValue: Single);
begin
  if FDecimation = 1 then
    PushSample(AValue)
  else
  begin
    FDecSum := FDecSum + AValue;
    Inc(FDecCount);
    if FDecCount = FDecimation then
    begin
      PushSample(FDecSum / FDecimation);
      FDecSum   := 0;
      FDecCount := 0;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TSpectrogramBuilder.PushSample(const AValue: Single);
begin
  FRing[FRingPos] := AValue;
  Inc(FRingPos);
  if FRingPos = FFFTSize then FRingPos := 0;
  Inc(FTotal);

  if FTotal = FNextEmit then
  begin
    Inc(FNextEmit, FHop);
    if FPending = 0 then
      CopyFrame(FFrameA)
    else
      CopyFrame(FFrameB);
    Inc(FPending);
    if FPending = 2 then ProcessFrames;
  end;
end;

// -----------------------------------------------------------------------------

procedure TSpectrogramBuilder.CopyFrame(var AFrame: array of Single);
var
  i, p : Integer;
begin
  // the oldest sample is at FRingPos
  p := FRingPos;
  for i := 0 to FFFTSize - 1 do
  begin
    AFrame[i] := FRing[p] * FWindow[i];
    Inc(p);
    if p = FFFTSize then p := 0;
  end;
end;

// -----------------------------------------------------------------------------

procedure TSpectrogramBuilder.ProcessFrames;
var
  i, j, k, n    : Integer;
  Len, Half     : Integer;
  TabStep       : Integer;
  wr, wi        : Single;
  tr, ti        : Single;
  zr, zi, cr, ci: Single;
  ar, ai, br, bi: Single;
begin
  n := FFFTSize;
  // two real frames in one complex FFT: A in the real part, B in the imaginary
  for i := 0 to n - 1 do
  begin
    j := FBitRev[i];
    FRe[j] := FFrameA[i];
    if FPending = 2 then
      FIm[j] := FFrameB[i]
    else
      FIm[j] := 0;
  end;

  // radix-2 FFT
  Len := 2;
  while Len <= n do
  begin
    Half    := Len div 2;
    TabStep := n div Len;
    i := 0;
    while i < n do
    begin
      for k := 0 to Half - 1 do
      begin
        wr := FCosTab[k * TabStep];
        wi := FSinTab[k * TabStep];
        j  := i + k + Half;
        tr := FRe[j] * wr - FIm[j] * wi;
        ti := FRe[j] * wi + FIm[j] * wr;
        FRe[j] := FRe[i + k] - tr;
        FIm[j] := FIm[i + k] - ti;
        FRe[i + k] := FRe[i + k] + tr;
        FIm[i + k] := FIm[i + k] + ti;
      end;
      Inc(i, Len);
    end;
    Len := Len * 2;
  end;

  // separate both spectra: A[k] = (Z[k] + conj(Z[n-k])) / 2,
  // B[k] = (Z[k] - conj(Z[n-k])) / 2i
  for k := 0 to n div 2 do
  begin
    zr := FRe[k];
    zi := FIm[k];
    cr := FRe[(n - k) and (n - 1)];
    ci := -FIm[(n - k) and (n - 1)];
    ar := (zr + cr) * 0.5;
    ai := (zi + ci) * 0.5;
    br := (zi - ci) * 0.5;
    bi := -(zr - cr) * 0.5;
    FPowA[k] := ar * ar + ai * ai;
    FPowB[k] := br * br + bi * bi;
  end;

  StoreColumn(FPowA);
  if FPending = 2 then StoreColumn(FPowB);
  FPending := 0;
end;

// -----------------------------------------------------------------------------

procedure TSpectrogramBuilder.StoreColumn(const APower: array of Single);
var
  b, k, Base : Integer;
  p, f       : Double;
  dB         : Double;
  v          : Integer;
begin
  if Int64(FCols + 1) * SpectrogramBins > Length(FData) then
    SetLength(FData, Max(Int64(Length(FData)) * 2, Int64(FCols + 64) * SpectrogramBins));

  Base := FCols * SpectrogramBins;
  for b := 0 to SpectrogramBins - 1 do
  begin
    if FBandLo[b] <= FBandHi[b] then
    begin
      // the loudest bin of the band
      p := 0;
      for k := FBandLo[b] to FBandHi[b] do
        if APower[k] > p then p := APower[k];
    end
    else
    begin
      // band narrower than a bin (the low ones): interpolated
      k := Trunc(FBandPos[b]);
      f := FBandPos[b] - k;
      if k >= High(APower) then
        p := APower[High(APower)]
      else
        p := APower[k] * (1 - f) + APower[k + 1] * f;
    end;

    dB := 10 * Log10(p * FPowerNorm + 1e-20);
    v := Round((dB + SpectrogramRangeDB) * 255 / SpectrogramRangeDB);
    if v < 0 then v := 0 else if v > 255 then v := 255;
    FData[Base + b] := v;
  end;
  Inc(FCols);
end;

// -----------------------------------------------------------------------------

procedure TSpectrogramBuilder.Finish(out AResult: TSpectrogramData);
var
  Target : Int64;
begin
  ClearSpectrogram(AResult);
  // the samples of the audio (the half window before it is not counted)
  FInput := FTotal;
  if FInput <= 0 then Exit;

  // a column for each FHop samples of the audio: the last ones need the
  // second half of their window, silence
  Target := (FInput + FHop - 1) div FHop;
  while (Int64(FCols) + FPending < Target) do
    PushSample(0);
  if FPending > 0 then ProcessFrames;

  AResult.Cols       := FCols;
  AResult.Bins       := SpectrogramBins;
  AResult.SampleRate := FSampleRate;
  AResult.Hop        := FHop;
  AResult.MaxFreq    := Round(Min(SpectrogramMaxFreq, FSampleRate / 2));
  SetLength(FData, Int64(FCols) * SpectrogramBins);
  AResult.Data := FData;
  FData := NIL;
end;

// -----------------------------------------------------------------------------

end.
