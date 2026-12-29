{*
 *  URUWorks Waveform Displayer Control
 *
 *  Copyright (C) 2021-2023 URUWorks, uruworks@gmail.com.
 *
 *  Based on the great work of:
 * -----------------------------------------------------------------------------
 *  VisualSubSync
 * -----------------------------------------------------------------------------
 *  Copyright (C) 2003 Christophe Paris
 * -----------------------------------------------------------------------------
 *  This Program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2, or (at your option)
 *  any later version.
 *
 *  This Program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with GNU Make; see the file COPYING.  If not, write to
 *  the Free Software Foundation, 675 Mass Ave, Cambridge, MA 02139, USA.
 *  http://www.gnu.org/copyleft/gpl.html
 * -----------------------------------------------------------------------------
 *}

//------------------------------------------------------------------------------

{ SceneChange }

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.DoSceneChangeListChange;
begin
  // the index under the mouse is of the old list
  SetHoverSceneChange(-1);

  // the thumbnails are drawn at the scene changes (and their row is only
  // shown if there are scene changes), redraw the wave too
  if FDrawThumbnails then
    UpdateView([uvfPageSize]);

  if Assigned(FOnSceneChangeListChange) then
    FOnSceneChangeListChange(Self);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetSceneChangeEnabled(const AValue: Boolean);
begin
  FSceneChangeEnabled := AValue;
  if IsTimeLineEnabled and (GetSceneChangeCount > 0) then
    UpdateView([uvfSubtitle]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.LoadSceneChangeFile(const AFileName: String; const ASMPTE: Boolean = False);
var
  i : Integer;
  s : TStrings;
  isSmpte : Boolean;
begin
  if FileExists(AFileName) then
  begin
    s := TStringList.Create;
    try
      s.LoadFromFile(AFileName);
      if s.Count > 0 then
      begin
        isSmpte := ASMPTE and (s[0] = '-1');
        if (s[0] = '-1') then
          s.Delete(0);

        SetLength(FSceneChangeList, s.Count);

        // the file is in video time, the timeline in entry time (+ offset)
        for i := 0 to s.Count-1 do
          if not isSmpte then
            FSceneChangeList[i] := StrToIntDef(s[i], 0) + FOffsetMs
          else
            FSceneChangeList[i] := Round(StrToIntDef(s[i], 0) * 1.001) + FOffsetMs;

        // notified once (twice started two thumbnail threads at the same
        // time, #506). SetSceneChangeEnabled only redraws: without this the
        // thumbnails were not made until Regenerate
        SetSceneChangeEnabled(FSceneChangeEnabled);
        DoSceneChangeListChange;
      end;
    finally
      s.Free;
    end;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SaveSceneChangeFile(const AFileName: String);
var
  i : Integer;
  s : TStrings;
begin
  if (Length(FSceneChangeList) = 0) or AFileName.IsEmpty then Exit;

  s := TStringList.Create;
  try
    s.BeginUpdate;
    try
      for i := Low(FSceneChangeList) to High(FSceneChangeList) do
        s.Add((FSceneChangeList[i] - FOffsetMs).ToString);

      s.SaveToFile(AFileName);
    finally
      s.EndUpdate;
    end;
  finally
    s.Free;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetSceneChangeList(const SceneChangeList: TIntegerDynArray);
begin
  if (Length(SceneChangeList) > 0) then
  begin
    SetLength(FSceneChangeList, Length(SceneChangeList));
    Move(SceneChangeList[0], FSceneChangeList[0], Length(SceneChangeList) * SizeOf(Integer));
    // notified once (twice started two thumbnail threads at the same time
    // and the new thumbnail was lost, #506). SetSceneChangeEnabled only
    // redraws: without this a shot change inserted or detected had no
    // thumbnail until Regenerate
    SetSceneChangeEnabled(FSceneChangeEnabled);
    DoSceneChangeListChange;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ClearSceneChange;
begin
  SetLength(FSceneChangeList, 0);
  UpdateView([uvfSubtitle]);
  DoSceneChangeListChange;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetSceneChangeCount: Integer;
begin
  Result := Length(FSceneChangeList);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetSceneChangeList: TIntegerDynArray;
begin
  Result := FSceneChangeList;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetSceneChangeAt(const Index: Integer): Integer;
begin
  if (Index >= Low(FSceneChangeList)) and (Index <= High(FSceneChangeList)) then
    Result := FSceneChangeList[Index]
  else
    Result := -1;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetNextSceneChangeIndex(const ATimeMS: Integer; const ABackward: Boolean = False): Integer;
begin
  Result := BinarySearch_IntArray(FSceneChangeList, ATimeMS, ABackward);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetNextSceneChange(const ATimeMS: Integer): Integer;
begin
  Result := GetSceneChangeAt(GetNextSceneChangeIndex(ATimeMS));
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetPreviousSceneChange(const ATimeMS: Integer): Integer;
begin
  Result := GetSceneChangeAt(GetNextSceneChangeIndex(ATimeMS, True));
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.FindSceneChangeIndexAt(const ATimeMS: Integer): Integer;
var
  I, Tolerance, Dist, BestDist : Integer;
begin
  // the shot change under the cursor: the closest one within a few pixels or
  // half a frame. An exact match was needed and the cursor (rounded to frames)
  // rarely falls on the ms of a detected shot change, so some of them couldn't
  // be deleted, mainly when they are one or two frames apart
  Result := -1;
  if Length(FSceneChangeList) = 0 then Exit;

  Tolerance := PixelToTime(3);
  if (FFPS > 0) then
    Tolerance := Max(Tolerance, Round(500 / FFPS));

  BestDist := MaxInt;
  I := GetNextSceneChangeIndex(ATimeMS);
  // I is the first one >= ATimeMS, I-1 the last one < ATimeMS
  if (I <= High(FSceneChangeList)) then
  begin
    Dist := FSceneChangeList[I] - ATimeMS;
    if (Dist <= Tolerance) then
    begin
      Result   := I;
      BestDist := Dist;
    end;
  end;
  if (I > 0) then
  begin
    Dist := ATimeMS - FSceneChangeList[I-1];
    if (Dist <= Tolerance) and (Dist < BestDist) then
      Result := I-1;
  end;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.SceneChangeInFrame(const ATimeMS: Integer): Boolean;
var
  I, HalfFrame : Integer;
begin
  // a shot change in the same frame as ATimeMS: within half a frame, whatever
  // the zoom (FindSceneChangeIndexAt also takes a few pixels). Insert shot
  // change is not offered there (tester list of 26/12)
  Result := False;
  if Length(FSceneChangeList) = 0 then Exit;

  if (FFPS > 0) then
    HalfFrame := Max(1, Trunc(500 / FFPS))
  else
    HalfFrame := 20;

  I := GetNextSceneChangeIndex(ATimeMS);
  // I is the first one >= ATimeMS, I-1 the last one < ATimeMS
  if (I >= 0) and (I <= High(FSceneChangeList)) and
    (FSceneChangeList[I] - ATimeMS <= HalfFrame) then
    Exit(True);
  if (I > 0) and (I-1 <= High(FSceneChangeList)) and
    (ATimeMS - FSceneChangeList[I-1] <= HalfFrame) then
    Exit(True);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.ContainsSceneChange(const AStart, AStop: Integer): Boolean;
var
  I : Integer;
begin
  if (AStart = AStop) then
    Exit(FindSceneChangeIndexAt(AStart) >= 0);

  I := GetNextSceneChangeIndex(AStart);
  Result := (I <= High(FSceneChangeList)) and (FSceneChangeList[I] <= AStop);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.CountSceneChanges(const AStart, AStop: Integer): Integer;
var
  StartIdx, StopIdx: Integer;
begin
  // the same ones as DeleteSceneChange: under the cursor, or in the selection
  if (AStart = AStop) then
  begin
    if FindSceneChangeIndexAt(AStart) >= 0 then Exit(1) else Exit(0);
  end;
  StartIdx := GetNextSceneChangeIndex(AStart);
  StopIdx  := GetNextSceneChangeIndex(AStop, True);
  if (StartIdx = -1) or (StopIdx = -1) or (StopIdx < StartIdx) then
    Result := 0
  else
    Result := StopIdx - StartIdx + 1;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.DeleteSceneChange(const AInitialTimeMS, AFinalTimeMS: Integer): TIntegerDynArray;
var
  StartIdx, StopIdx, Count, I, J: Integer;
begin
  if (AInitialTimeMS = AFinalTimeMS) then
  begin
    // only the cursor: the shot change under it
    StartIdx := FindSceneChangeIndexAt(AInitialTimeMS);
    StopIdx  := StartIdx;
  end
  else
  begin
    StartIdx := GetNextSceneChangeIndex(AInitialTimeMS);
    StopIdx  := GetNextSceneChangeIndex(AFinalTimeMS, True);
  end;
  if (StopIdx = -1) or (StartIdx = -1) or (StopIdx < StartIdx) then
  begin
    SetLength(Result, 0);
    Exit;
  end;
  Count := StopIdx - StartIdx + 1;

  SetLength(Result, Count);
  J := 0;
  for I := StartIdx to StopIdx do
  begin
    Result[J] := FSceneChangeList[I];
    Inc(J);
  end;

  for I := (StopIdx + 1) to High(FSceneChangeList) do
  begin
    FSceneChangeList[I - Count] := FSceneChangeList[I];
  end;
  SetLength(FSceneChangeList, Length(FSceneChangeList) - Count);
  UpdateView([uvfSubtitle]);
  DoSceneChangeListChange;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.InsertSceneChange(const Src: TIntegerDynArray);
var
  NewSCArray : TIntegerDynArray;
  I, J, K : Integer;
begin
  I := 0;
  J := 0;
  K := 0;
  SetLength(NewSCArray, Length(FSceneChangeList) + Length(Src));
  while (I < Length(FSceneChangeList)) and (J < Length(Src))  do
  begin
    while (I < Length(FSceneChangeList)) and (FSceneChangeList[I] < Src[J]) do
    begin
      NewSCArray[K] := FSceneChangeList[I];
      Inc(K);
      Inc(I);
    end;
    while (J < Length(Src)) and (FSceneChangeList[I] > Src[J]) do
    begin
      NewSCArray[K] := Src[J];
      Inc(K);
      Inc(J);
    end;
    while (J < Length(Src)) and (I < Length(FSceneChangeList)) and (FSceneChangeList[I] = Src[J]) do
    begin
      NewSCArray[K] := FSceneChangeList[I];
      Inc(K);
      Inc(J);
      Inc(I);
    end;
  end;
  while (I < Length(FSceneChangeList)) do
  begin
    NewSCArray[K] := FSceneChangeList[I];
    Inc(K);
    Inc(I);
  end;
  while (J < Length(Src)) do
  begin
    NewSCArray[K] := Src[J];
    Inc(K);
    Inc(J);
  end;
  // Re-adjust space
  SetLength(NewSCArray, K);
  SetSceneChangeList(NewSCArray);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.InsertSceneChange(const ATimeInMS: Integer);
var
  InsertSC: TIntegerDynArray;
begin
  SetLength(InsertSC, 1);
  InsertSC[0] := ATimeInMS;
  InsertSceneChange(InsertSC);
  SetLength(InsertSC, 0);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetSceneChangeTimeMode(const ASMPTE: Boolean);
var
  i: Integer;
begin
  if Length(FSceneChangeList) > 0 then
  begin
    for i := 0 to High(FSceneChangeList) do
    begin
      if ASMPTE then
        FSceneChangeList[i] := Round(FSceneChangeList[i] / 1.001)
      else
        FSceneChangeList[i] := Round(FSceneChangeList[i] * 1.001);
    end;
    DoUpdate;
    DoSceneChangeListChange;
  end;
end;

//------------------------------------------------------------------------------

