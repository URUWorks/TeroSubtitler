{*
 *  URUWorks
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

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESelectedSubtitleItem(Sender: TObject;
  const Index: Integer; const SubtitleItem: TUWSubtitleItem;
  const IsDynamic: Boolean);
begin
  // clicking an entry of a multiple selection keeps it (to drag all of them)
  VSTSelectNode(VST, Index, not WAVE.KeepMultiSelection, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESubtitleItemToggle(Sender: TObject; const Index: Integer);
var
  Node: PVirtualNode;
begin
  // Ctrl+click (Cmd+click on macOS) on an entry in the timeline
  Node := VSTGetNodeAtIndex(VST, Index);
  if Node = NIL then Exit;

  if VST.Selected[Node] then
  begin
    VSTSelectingNode := True;
    try
      VST.Selected[Node] := False;
      if VST.FocusedNode = Node then
        VST.FocusedNode := VSTLastSelectedNode(VST);
    finally
      VSTSelectingNode := False;
    end;
    VSTFocusChanged(NIL, NIL, 0);
  end
  else
    VSTSelectNode(VST, Node, False, True, True);

  if VSTFocusedNode(VST) >= 0 then
    WAVE.SelectSubtitle(VSTFocusedNode(VST), True, False)
  else
    WAVE.ClearSelection;

  UpdateWAVEMultiSelection;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESubtitleItemsMoved(Sender: TObject; const Items: TMovedSubtitleItems);
var
  Item  : TUWSubtitleItem;
  Idxs  : TIntegerDynArray;
  i, c, FocusIdx : Integer;
begin
  // several entries dragged together in the timeline: one undo for all
  Idxs := NIL;
  SetLength(Idxs, Length(Items));
  c := 0;
  for i := 0 to High(Items) do
    if Subtitles.ValidIndex(Items[i].Index) then
    begin
      Item := Subtitles[Items[i].Index];
      Item.InitialTime := Items[i].OldInitialTime;
      Item.FinalTime   := Items[i].OldFinalTime;
      UndoInstance.AddUndo(utSubtitleChange, Items[i].Index, Item, False);
      // a neighbour that gave way (Alt/Option) is not selected
      if not Items[i].Neighbour then
      begin
        Idxs[c] := Items[i].Index;
        Inc(c);
      end;
    end;
  SetLength(Idxs, c);
  UndoInstance.IncrementUndoGroup;

  // in frames mode, on frames (also the neighbours they pushed), see
  // SnapTimeToFrame
  for i := 0 to High(Idxs) do
    SnapSubtitleTimesToFrames(Idxs[i]-1, Idxs[i]+1);

  // the list was sorted: select the moved entries where they are now
  FocusIdx := Subtitles.IndexOf(WAVE.SelectedItem);
  VSTSelectNodes(VST, Idxs, True);
  if FocusIdx >= 0 then
    VSTSelectNode(VST, FocusIdx, False, True, True);

  DoAutoCheckErrors;
  UpdateValues(True);
  SubtitleChanged(True, Workspace.TranslatorMode);
  UpdateWAVEMultiSelection;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESubtitleItemsEdgeChanged(Sender: TObject; const Items: TMovedSubtitleItems);
var
  Item : TUWSubtitleItem;
  i    : Integer;
begin
  // Alt/Option + drag of an edge: the entry and the neighbour it pushed, one
  // undo step for both (the selection stays as it is)
  for i := 0 to High(Items) do
    if Subtitles.ValidIndex(Items[i].Index) then
    begin
      Item := Subtitles[Items[i].Index];
      Item.InitialTime := Items[i].OldInitialTime;
      Item.FinalTime   := Items[i].OldFinalTime;
      UndoInstance.AddUndo(utSubtitleChange, Items[i].Index, Item, False);
    end;
  UndoInstance.IncrementUndoGroup;

  for i := 0 to High(Items) do
    SnapSubtitleTimesToFrames(Items[i].Index, Items[i].Index);

  DoAutoCheckErrors;
  UpdateValues(True);
  SubtitleChanged(True, Workspace.TranslatorMode);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESubtitleItemRangeSelect(Sender: TObject; const Index: Integer);
var
  Anchor: Integer;
begin
  // Shift+click on an entry in the timeline: select the entries from the
  // focused one to it, as Shift+click in the list. The focused entry stays
  // (the anchor), so another Shift+click changes the range from it
  if not Subtitles.ValidIndex(Index) then Exit;

  Anchor := VSTFocusedNode(VST);
  if not Subtitles.ValidIndex(Anchor) then Anchor := Index;

  if Anchor <= Index then
    VSTSelectNodes(VST, Anchor, Index, True)
  else
    VSTSelectNodes(VST, Index, Anchor, True);
  VSTSelectNode(VST, Anchor, False, True, True);

  WAVE.SelectSubtitle(Anchor, True, False);
  UpdateWAVEMultiSelection;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.UpdateWAVEMultiSelection;
var
  Node  : PVirtualNode;
  Items : array of PUWSubtitleItem;
  c     : Integer;
begin
  Items := NIL;
  c := 0;
  if VST.SelectedCount > 1 then
  begin
    SetLength(Items, VST.SelectedCount);
    Node := VST.GetFirstSelected;
    while Assigned(Node) and (c <= High(Items)) do
    begin
      Items[c] := Subtitles.ItemPointer[Node^.Index];
      if Items[c] <> NIL then Inc(c);
      Node := VST.GetNextSelected(Node);
    end;
  end;
  SetLength(Items, c);
  WAVE.SetMultiSelection(Items);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTChange(Sender: TBaseVirtualTree; Node: PVirtualNode);
begin
  UpdateWAVEMultiSelection;
  // once, when the click (or the change of the selection) has finished
  if not FVSTSelectionQueued and not (csDestroying in ComponentState) then
  begin
    FVSTSelectionQueued := True;
    Application.QueueAsyncCall(@VSTSelectionChanged, 0);
  end;
end;

// -----------------------------------------------------------------------------

// The selection can change without a change of the focused entry, and then
// VSTFocusChanged isn't called: a click in the empty area of the list left no
// entry selected but the text box enabled with the text of the last one, and
// what was typed was lost (#549). Clicking that entry again is the same.
procedure TfrmMain.VSTSelectionChanged(Data: PtrInt);
var
  Kind: Integer;
begin
  FVSTSelectionQueued := False;
  if (csDestroying in ComponentState) or not VST.Enabled or VSTUpdating(VST) then Exit;

  Kind := VST.SelectedCount; // none, one or several
  if Kind > 1 then Kind := 2;

  // one selected, but not the focused one: the text box must be of that one
  if (Kind = 1) and Assigned(VST.GetFirstSelected) and
    ((VST.FocusedNode = NIL) or not VST.Selected[VST.FocusedNode]) then
    VST.FocusedNode := VST.GetFirstSelected // runs VSTFocusChanged
  else if (Kind <> FVSTSelectionKind) or (mmoText.Enabled <> (Kind > 0)) then
    VSTFocusChanged(NIL, NIL, 0);

  FVSTSelectionKind := Kind;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESelectedSubtitleItemChange(Sender: TObject);
begin
  // while dragging an entry (or one of its edges) in the timeline the times,
  // the CPS and the entry in the list are updated while it moves, not only
  // when the mouse button is released. Not on every mouse move (it made the
  // drag lag), at most every 80 ms; the last values are always shown.
  if not WAVE.IsMouseDown then
  begin
    UpdateWAVEDraggedValues;
    Exit;
  end;

  if FWAVEValuesTimer = NIL then
  begin
    FWAVEValuesTimer := TTimer.Create(Self);
    FWAVEValuesTimer.Enabled  := False;
    FWAVEValuesTimer.Interval := 80;
    FWAVEValuesTimer.OnTimer  := @WAVEValuesTimerTimer;
  end;
  if not FWAVEValuesTimer.Enabled then
    FWAVEValuesTimer.Enabled := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVEValuesTimerTimer(Sender: TObject);
begin
  FWAVEValuesTimer.Enabled := False;
  UpdateWAVEDraggedValues;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.UpdateWAVEDraggedValues;
var
  Idx: Integer;
begin
  Idx := VSTFocusedNode(VST);
  if not Subtitles.ValidIndex(Idx) then Exit;

  // only the times are read here (nothing is calculated) and the CPS is a
  // division with the length of the text, calculated once for the entry
  UpdateValuesForSubtitle(Idx);
  if VST.SelectedCount = 1 then
    UpdateDraggedCPS(Idx)
  else
    UpdateCPSAndTexts(Idx);
  // all the rows on screen, not only the focused one: the pause of the
  // previous entry, the entries dragged together, the neighbours pushed with
  // Alt/Option... showed their old times and CPS until the mouse was released
  // (only the visible rows are painted again)
  VST.Invalidate;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.UpdateDraggedCPS(const AIdx: Integer);

  // same as TUWSubtitles.GetStringCPS, without the duration
  function CPSLength(S: String): Integer;
  var
    x: Integer;
    Skip: String;
  begin
    Skip := AppOptions.Conventions.CPSLineLenStrategy;
    for x := 1 to Skip.Length do
      S := ReplaceString(S, Skip[x], '');
    Result := UTF8Length(ReplaceString(RemoveTSTags(S), sLineBreak, ' '));
  end;

var
  Item: PUWSubtitleItem;
  Dur: Double;
  NewCPS: Double;
begin
  Item := Subtitles.ItemPointer[AIdx];
  if Item = NIL then Exit;

  // (string compare: same string = same pointer, fast)
  if (AIdx <> FDragIdx) or (Item^.Text <> FDragText) or (Item^.Translation <> FDragTrans) then
  begin
    FDragIdx         := AIdx;
    FDragText        := Item^.Text;
    FDragTrans       := Item^.Translation;
    FDragTextLen     := CPSLength(FDragText);
    FDragTransLen    := CPSLength(FDragTrans);
    FDragTextLines   := GetLengthForEachLine(FDragText, '/', '=');
    FDragTransLines  := GetLengthForEachLine(FDragTrans, '/', '=');
  end;

  Dur := 0;
  if (Item^.InitialTime >= 0) and (Item^.FinalTime > 0) then
    Dur := (Item^.FinalTime - Item^.InitialTime) / 1000;

  if Dur > 0 then NewCPS := FDragTextLen / Dur else NewCPS := 0;
  mmoText.LabelMemo.Caption := Format(lngasTextChars, [FDragTextLines, NewCPS], FormatSettings);
  mmoText.CPSBar.SetCPS(NewCPS);

  if Workspace.TranslatorMode then
  begin
    if Dur > 0 then NewCPS := FDragTransLen / Dur else NewCPS := 0;
    mmoTranslation.LabelMemo.Caption := Format(lngasTranslationChars, [FDragTransLines, NewCPS], FormatSettings);
    mmoTranslation.CPSBar.SetCPS(NewCPS);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESelectedSubtitleItemChanged(Sender: TObject;
  const Index: Integer; const OldInitialTime, OldFinalTime: Integer;
  const NeedSort: Boolean);
var
  Item : TUWSubtitleItem;
begin
  Item := Subtitles[Index];
  Item.InitialTime := OldInitialTime;
  Item.FinalTime   := OldFinalTime;

  UndoInstance.AddUndo(utSubtitleChange, Index, Item);
  // in frames mode, on frames: a shot change it snapped to, the neighbour it
  // pushed (+ gap in ms)... see SnapTimeToFrame
  SnapSubtitleTimesToFrames(Index-1, Index+1);
  DoAutoCheckErrors;
  UpdateValues(True);
  SubtitleChanged(True, Workspace.TranslatorMode);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESelectionChange(Sender: TObject);
var
  it, ft, rit, rft, fr: Integer;
  AFPS: Double;
begin
  DoWAVEPopup(NIL);

  //actMediaAddEntry.Enabled   := not WAVE.SelectionIsEmpty and WAVE.IsOnlySelection;
  actMediaZoomSelection.Enabled := actMediaAddEntry.Enabled;

  // a selection (not an entry) in the timeline: its start/end, duration and
  // frames in the status bar, to know if it is long enough for a new entry
  if not WAVE.SelectionIsEmpty and WAVE.IsOnlySelection then
  begin
    it := WAVE.Selection.InitialTime;
    ft := WAVE.Selection.FinalTime;
    AFPS := Workspace.FPS.OutputFPS.FPS;
    if Workspace.WorkMode = wmFrames then
    begin
      RoundFramesValue(it, ft, AFPS, rit, rft);
      it := rit;
      ft := rft;
    end;
    if AFPS > 0 then
      fr := Round((ft - it) * AFPS / 1000)
    else
      fr := 0;

    SetStatusBarText(Format(lngasTimelineSelection, [GetTimeStr(it), GetTimeStr(ft),
      GetTimeStr(ft - it, False, tcNDF), fr], FormatSettings), 0, False);
    FWAVESelInStatus := True;
  end
  else if FWAVESelInStatus then
  begin
    FWAVESelInStatus := False;
    SetStatusBarText('', 0, False);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVEClick(Sender: TObject);
const
  // without video: at least one minute, and the timeline grows with the
  // entries (the last one + 5 s, see UpdateLengthMS of the timeline)
  NoMediaLengthMS = 60000;
begin
  if WAVE.IsTimeLineEnabled then Exit;

  if (MPV.Core.GetMediaLenInMs > 0) then
  begin
    FTimelineWithoutMedia := False;
    WAVE.GenerateDummyPeakTab(MPV.Core.GetMediaLenInMs);
    EnableActionsByTag([TAG_ACTION_AUDIO], True);
    // the shot changes of the video (its cache, e.g. the ones of a project),
    // as when its waveform is loaded: they (and the thumbnails) were missing
    // (tester list of 17/12)
    if FileExists(MPV.Core.FileName) and (WAVE.GetSceneChangeCount = 0) then
      LoadShotChangesFileName(MPV.Core.FileName);
  end
  else
  begin
    // before, without video the click did nothing and the entries couldn't
    // be seen or edited in the timeline
    FTimelineWithoutMedia := True;
    WAVE.GenerateDummyPeakTab(NoMediaLengthMS);
    EnableActionsByTag([TAG_ACTION_AUDIO], True);
    // nothing to play or analyze without media
    actMediaPlaySelection.Enabled       := False;
    actMediaPlayFromSelection.Enabled   := False;
    actMediaPlayBeforeSelection.Enabled := False;
    actMediaPlayAfterSelection.Enabled  := False;
    actDetectSilentZones.Enabled        := False;
    actDetectDialogSegments.Enabled     := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVETimeLineClick(Sender: TObject; const Time: Integer);
begin
  if MPV.Core.Initialized then
    MPV.Core.SeekInMs(EntryToVideoMS(Time));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVEContextPopup(Sender: TObject; MousePos: TPoint;
  var Handled: Boolean);
begin
  Handled := not WAVE.IsTimeLineEnabled;
end;

// -----------------------------------------------------------------------------

// the shot change that Jump to next/previous shot change goes to, -1 if
// there is none (also used to grey out those actions)
function TfrmMain.FindNextShotChange(const APrevious: Boolean): Integer;
var
  FrameMS: Integer;
begin
  Result := -1;
  with WAVE do
    if IsTimeLineEnabled and (GetSceneChangeCount > 0) then
    begin
      if FPS > 0 then
        FrameMS := Round(1000 / FPS)
      else
        FrameMS := 0;

      // the video stops at the start of the frame of the shot change, a few
      // ms before or after it (the shot change is rarely at the exact ms of
      // a frame): that one is the shot change where we are, not the next or
      // previous one, and Next (#506) or Previous didn't move from there
      if APrevious then
      begin
        Result := GetPreviousSceneChange(CursorPosMS-1);
        if MPV.Core.IsMediaLoaded then
          while (Result >= 0) and (CursorPosMS - Result < FrameMS) do
            Result := GetPreviousSceneChange(Result-1);
      end
      else
      begin
        Result := GetNextSceneChange(CursorPosMS+1);
        if MPV.Core.IsMediaLoaded then
          while (Result >= 0) and (Result - CursorPosMS < FrameMS) do
            Result := GetNextSceneChange(Result+1);
      end;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.GoToNextShotChange(const APrevious: Boolean = False);
var
  x: Integer;
begin
  // also a shot change at 0 (GetNext/GetPreviousSceneChange give -1
  // when there is none)
  x := FindNextShotChange(APrevious);
  if x >= 0 then
  begin
    if MPV.Core.IsMediaLoaded then
    begin
      if MPV.Core.IsPlaying then MPV.Core.Pause;
      WAVE.SetCursorMS(x);
      MPV.Core.SetMediaPosInMs(EntryToVideoMS(x));
    end
    else
      WAVE.SetPlayCursorMS(x, True);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DetectDialogSegments;
var
  DialogList: TZonesList;
  i, x: Integer;
begin
  if not WAVE.IsPeakDataLoaded then
    actWaveExtract.Execute;

  if WAVE.IsPeakDataLoaded and (CustomQuestionDialog(lngDetectDialogSegmentsWarning, lngContinueAnyway, [dbYes, dbNo]) = mrYes) then
    if WAVE.DetectZoneList(DialogList, False, AppOptions.DialogSegmentThreshold) then
    try
      UndoInstance.IncrementUndoGroup;
      ClearSubtitles(False);
      x := 0;
      for i := 0 to Length(DialogList)-1 do
        with DialogList[i]^ do
        begin
          if (Stop-Start) >= 500 then
          begin
            InsertSubtitle(x, Start, Stop, Format(lngEntry, [x+1]), '', False, False);
            Inc(x);
          end;
        end;

      UndoInstance.IncrementUndoGroup;
      SubtitleChanged(True, True);
      UpdateValues(True);
    finally
      WAVE.ClearZoneList(DialogList);
    end;
end;

// -----------------------------------------------------------------------------

// one thumbnail for each scene change, generated in the background; the ones
// already loaded are reused, so only the new scene changes cost a ffmpeg call
procedure TfrmMain.GenerateThumbnails;
var
  sc, NewTimes : TIntegerDynArray;
  NewBitmaps   : TThumbnails;
  i, j, c      : Integer;
  Key          : String;
  R            : TRect;
begin
  if not WAVE.DrawThumbnail or not MPV.Core.IsMediaLoaded then Exit;

  // the loaded thumbnails are reused by time only for the same video and
  // crop: opening another video (without closing the first) mixed them, and
  // with Auto-crop the ones of the full frame were kept.
  // Also the video offset: the times of the list are entry times (the
  // offset moves them), so after changing the offset a moved scene change
  // that fell on the time of another one reused the thumbnail of the other
  // shot. They are loaded again from the cache (named by video time)
  R   := MPV.Core.VideoCrop;
  Key := MPV.Core.FileName + Format('|%d,%d,%d,%d|%d', [R.Left, R.Top, R.Right, R.Bottom, WAVE.OffsetMs]);
  if Key <> FThumbnailsKey then
    FreeThumbnails;
  FThumbnailsKey := Key;

  sc := WAVE.GetSceneChangeList;
  if Length(sc) = 0 then
  begin
    FreeThumbnails;
    Exit;
  end;

  if not FileExists(GetExtractAppFile) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  // a thread already running was started for the old list
  if Assigned(FThumbnailThread) then
  begin
    // not OnTerminate := NIL: see TGenerateThumbnails.Cancel
    TGenerateThumbnails(FThumbnailThread).Cancel;
    FThumbnailThread := NIL;
  end;

  // the scene change list is sorted, but it may have repeated times
  SetLength(NewTimes, Length(sc));
  c := 0;
  for i := 0 to High(sc) do
    if (c = 0) or (NewTimes[c-1] <> sc[i]) then
    begin
      NewTimes[c] := sc[i];
      Inc(c);
    end;
  SetLength(NewTimes, c);
  SetLength(NewBitmaps, c);

  // keep the thumbnails of the scene changes that are still there
  with WAVEOptions do
  begin
    for i := 0 to High(NewTimes) do
    begin
      j := BinarySearch_IntArray(ThumbnailTimes, NewTimes[i]);
      if (j >= 0) and (j <= High(ThumbnailTimes)) and (ThumbnailTimes[j] = NewTimes[i]) then
      begin
        NewBitmaps[i] := Thumbnails[j];
        Thumbnails[j] := NIL;
      end
      else
        NewBitmaps[i] := TBitmap.Create;
    end;

    for i := 0 to High(Thumbnails) do
      Thumbnails[i].Free;

    Thumbnails     := NewBitmaps;
    ThumbnailTimes := NewTimes;
  end;

  WAVE.SetThumbnails(WAVEOptions.ThumbnailTimes, WAVEOptions.Thumbnails);

  FThumbnailThread := TGenerateThumbnails.Create(MPV.Core.FileName,
    WAVEOptions.ThumbnailTimes, Workspace.FPS.OutputFPS.FPS, @DoThumbnailReady,
    @DoThumbnailsDone, WAVE.OffsetMs);
  TGenerateThumbnails(FThumbnailThread).Crop := R;
  FThumbnailThread.Start;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.FreeThumbnails;
var
  i: Integer;
begin
  if Assigned(FThumbnailThread) then
  begin
    // not OnTerminate := NIL: see TGenerateThumbnails.Cancel
    TGenerateThumbnails(FThumbnailThread).Cancel;
    FThumbnailThread := NIL;
  end;

  WAVE.SetThumbnails(NIL, NIL);
  FThumbnailsKey := '';

  with WAVEOptions do
  begin
    for i := 0 to High(Thumbnails) do
      Thumbnails[i].Free;

    SetLength(Thumbnails, 0);
    SetLength(ThumbnailTimes, 0);
  end;
end;

// -----------------------------------------------------------------------------

// a thumbnail is ready (in the main thread): load it and redraw only its shot
procedure TfrmMain.DoThumbnailReady(Sender: TObject; const ATimeMS: Integer; const AFileName: String);
var
  i: Integer;
begin
  // a thread already replaced (another video, the scene changes edited...)
  // can still deliver the thumbnail it was making when it was cancelled: it's
  // of another list/video, don't load it
  if (Sender = NIL) or (Sender <> FThumbnailThread) then Exit;

  with WAVEOptions do
  begin
    i := BinarySearch_IntArray(ThumbnailTimes, ATimeMS);
    // the scene change may not be there anymore
    if (i < 0) or (i > High(ThumbnailTimes)) or (ThumbnailTimes[i] <> ATimeMS) or
      (i > High(Thumbnails)) or (Thumbnails[i] = NIL) then Exit;

    try
      Thumbnails[i].LoadFromFile(AFileName);
    except
      // a damaged file: leave the default thumbnail (an empty bitmap) and
      // delete it from the cache, so it's generated again the next time
      try
        Thumbnails[i].Clear;
      except
      end;
      SysUtils.DeleteFile(AFileName);
    end;
    WAVE.ThumbnailChanged(i);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoThumbnailsDone(Sender: TObject);
begin
  if Sender = FThumbnailThread then
    FThumbnailThread := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVEDynamicEditTime(Sender: TObject; const Time: Integer);
var
  t: Integer;
begin
  // resizing an entry (dragging one of its edges) in the timeline: show that frame
  // in the video. Only when paused, not to interrupt the playback. mpv drops
  // the pending seeks when a new one arrives, so there is no need to throttle.
  if not MPVOptions.PreviewFrameOnDrag or not MPV.Core.IsMediaLoaded or not MPV.Core.IsPaused then Exit;

  t := Time - Workspace.VideoOffset;
  if t < 0 then t := 0;
  if t <> MPV.Core.GetMediaPosInMs then
  begin
    // where the playback head was, to go back there when the drag ends
    if FDragPreviewRestoreMS < 0 then
      FDragPreviewRestoreMS := MPV.Core.GetMediaPosInMs;
    // the timeline doesn't scroll to follow the video
    WAVE.KeepView := True;
    MPVSeekTo(t);
  end;
end;

// -----------------------------------------------------------------------------

// the drag of the start or end of an entry ended: the video shows the frame
// of the edge while dragging (Settings), and now goes back to where it was.
// Before, the playback head stayed at the edge (tester list of 16/12)
procedure TfrmMain.WAVEDynamicEditEnd(Sender: TObject);
begin
  if FDragPreviewRestoreMS >= 0 then
  begin
    if MPV.Core.IsMediaLoaded then
      MPVSeekTo(FDragPreviewRestoreMS);
    FDragPreviewRestoreMS := -1;
    // the seek ends a moment later: the view of the timeline stays where it
    // is until then (before, it scrolled to the video position, at the
    // center with "Center waveform")
    if FDragPreviewTimer = NIL then
    begin
      FDragPreviewTimer := TTimer.Create(Self);
      FDragPreviewTimer.Enabled  := False;
      FDragPreviewTimer.Interval := 1000;
      FDragPreviewTimer.OnTimer  := @DragPreviewTimerTimer;
    end;
    FDragPreviewTimer.Enabled := False;
    FDragPreviewTimer.Enabled := True;
  end
  else
    WAVE.KeepView := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DragPreviewTimerTimer(Sender: TObject);
begin
  FDragPreviewTimer.Enabled := False;
  // a drag that started meanwhile keeps it
  if not WAVE.IsMouseDown then
    WAVE.KeepView := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVEKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  // the timeline takes the focus when clicked. The shortcuts are processed
  // before (a key assigned in Tero.key wins), these are the keys left free
  if not WAVE.IsTimeLineEnabled then Exit;

  if DoTimelineListKey(Key, Shift, True) then
    Key := 0;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  // the same keys in the list (it keeps its own Up/Down, Shift+Up/Down,
  // Home/End, PgUp/PgDn and Left/Right)
  if DoTimelineListKey(Key, Shift, False) then
    Key := 0;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MemoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var
  Ctrl: TWinControl;
begin
  // Esc in the text boxes: back to where Enter came from (the list or the
  // timeline), otherwise to the list
  if (Key <> VK_ESCAPE) or (Shift * [ssShift, ssCtrl, ssAlt, ssMeta] <> []) then Exit;

  Ctrl := FEditReturnCtrl;
  FEditReturnCtrl := NIL;
  if (Ctrl = NIL) or not Ctrl.CanSetFocus then
    Ctrl := VST;
  if (Workspace.ViewMode = vmList) and Ctrl.CanSetFocus then
  begin
    Ctrl.SetFocus;
    Key := 0;
  end;
end;

// -----------------------------------------------------------------------------

// selects an entry (or extends the selection from FKeySelAnchor up to it), in
// the list and in the timeline
procedure TfrmMain.KeySelectEntry(const AIndex: Integer; const AExtend: Boolean);
begin
  if not Subtitles.ValidIndex(AIndex) then Exit;

  if AExtend then
  begin
    if FKeySelAnchor < AIndex then
      VSTSelectNodes(VST, FKeySelAnchor, AIndex, True)
    else
      VSTSelectNodes(VST, AIndex, FKeySelAnchor, True);
    VSTSelectNode(VST, AIndex, False, True, True);
  end
  else
  begin
    FKeySelAnchor := AIndex;
    VSTSelectNode(VST, AIndex, True, True, True);
  end;

  WAVE.SelectSubtitle(AIndex, True, not WAVE.IsTimeInView(Subtitles[AIndex].InitialTime));
  UpdateWAVEMultiSelection;
end;

// -----------------------------------------------------------------------------

// the entry after (the first that starts after the time) or before (the last
// that ends before or at the time) a time of the timeline. If there is none,
// the last/first entry
function TimelineNeighbourEntry(const ATimeMS: Integer; const ANext: Boolean): Integer;
var
  i: Integer;
begin
  if ANext then
  begin
    for i := 0 to Subtitles.Count-1 do
      if Subtitles.ItemPointer[i]^.InitialTime > ATimeMS then
        Exit(i);
    Result := Subtitles.Count-1;
  end
  else
  begin
    for i := Subtitles.Count-1 downto 0 do
      if Subtitles.ItemPointer[i]^.FinalTime <= ATimeMS then
        Exit(i);
    Result := 0;
  end;
end;

// -----------------------------------------------------------------------------

// keys of the timeline and the list (only the ones without a shortcut):
//   Space                  play/pause
//   Del, Backspace         delete the selected entries (with undo)
//   Enter                  the video to the start of the focused entry, again
//                          (or without video) edit its text; Esc comes back
//   Shift+Left/Right       rewind/forward (Seek time of the options)
//   Ctrl+Home/End          start/end of the video (Cmd too on macOS)
// only in the timeline (the list already has them):
//   Left/Right             previous/next frame
//   Up/Down, Home/End      previous/next, first/last entry
//   Shift+Up/Down          extend the selection
//   PgUp/PgDn              previous/next shot change
function TfrmMain.DoTimelineListKey(const Key: Word; const Shift: TShiftState;
  const AFromTimeline: Boolean): Boolean;
var
  Idx, FrameMS: Integer;
  Mods: TShiftState;
begin
  Result := False;
  Mods   := Shift * [ssShift, ssCtrl, ssAlt, ssMeta];
  Idx    := VSTFocusedNode(VST);
  if Key <> VK_RETURN then FEnterSeekIdx := -1;

  if Mods = [] then
    case Key of
      VK_SPACE:
        if MPV.Core.IsMediaLoaded and actMediaPlay.Enabled then
        begin
          actMediaPlay.Execute;
          Result := True;
        end;

      VK_DELETE, VK_BACK:
        begin
          // the ones selected in the list (also several); in the timeline with
          // the list hidden (source view), the one selected in the timeline
          if (Workspace.ViewMode = vmList) and (VST.SelectedCount > 0) then
          begin
            if actDeleteEntry.Enabled then actDeleteEntry.Execute;
          end
          else if AFromTimeline and actMediaDeleteEntry.Enabled then
            actMediaDeleteEntry.Execute;
          FKeySelAnchor := -1;
          Result := True;
        end;

      VK_RETURN:
        if Subtitles.ValidIndex(Idx) then
        begin
          if MPV.Core.IsMediaLoaded and (FEnterSeekIdx <> Idx) then
          begin
            // like a double click on the entry, but the focus stays here
            if WAVE.IsPeakDataLoaded or WAVE.IsTimeLineEnabled then
              WAVE.SelectSubtitle(Idx, True, True);
            MPV.Core.SetMediaPosInMs(EntryToVideoMS(Subtitles.ItemPointer[Idx]^.InitialTime));
            FEnterSeekIdx := Idx;
          end
          else if (Workspace.ViewMode = vmList) and LayoutVST.Visible then
          begin
            // pressed again (or without video): edit the text, Esc comes back
            FEnterSeekIdx := -1;
            if AFromTimeline then
              FEditReturnCtrl := WAVE
            else
              FEditReturnCtrl := VST;
            FocusMemo(False);
          end;
          Result := True;
        end;

      VK_LEFT, VK_RIGHT:
        if AFromTimeline and MPV.Core.IsMediaLoaded then
        begin
          // previous/next frame, like the mouse wheel on the video
          if Key = VK_LEFT then
            MPV.Core.PreviousFrame(MPVOptions.FrameStep)
          else
            MPV.Core.NextFrame(MPVOptions.FrameStep);
          Result := True;
        end;

      VK_UP, VK_DOWN, VK_HOME, VK_END:
        if AFromTimeline and (Subtitles.Count > 0) then
        begin
          // previous/next, first/last entry
          if Key = VK_HOME then
            Idx := 0
          else if Key = VK_END then
            Idx := Subtitles.Count - 1
          else if WAVE.SelectedItem = NIL then
            // a click (or double click) on an empty place of the timeline:
            // the entry before/after the cursor there, not the one next to
            // the entry focused in the list (it can be far from that place)
            Idx := TimelineNeighbourEntry(WAVE.CursorPosMS, Key = VK_DOWN)
          else if Idx < 0 then
            Idx := 0
          else if (Key = VK_UP) and (Idx > 0) then
            Dec(Idx)
          else if (Key = VK_DOWN) and (Idx < Subtitles.Count - 1) then
            Inc(Idx);

          KeySelectEntry(Idx, False);
          Result := True;
        end;

      VK_PRIOR, VK_NEXT:
        if AFromTimeline then
        begin
          GoToNextShotChange(Key = VK_PRIOR);
          Result := True;
        end;
    end
  else if Mods = [ssShift] then
    case Key of
      VK_LEFT, VK_RIGHT:
        if MPV.Core.IsMediaLoaded then
        begin
          MPVSeekTo(Key = VK_RIGHT, MPVOptions.SeekTime);
          Result := True;
        end;

      VK_UP, VK_DOWN:
        if AFromTimeline and (Subtitles.Count > 0) then
        begin
          // the selection grows/shrinks from where it started, like in the list
          if Idx < 0 then Idx := 0;
          if (VST.SelectedCount <= 1) or not Subtitles.ValidIndex(FKeySelAnchor) then
            FKeySelAnchor := Idx;

          if (Key = VK_UP) and (Idx > 0) then
            Dec(Idx)
          else if (Key = VK_DOWN) and (Idx < Subtitles.Count - 1) then
            Inc(Idx);

          KeySelectEntry(Idx, True);
          Result := True;
        end;
    end
  else if (Mods = [ssCtrl]) {$IFDEF DARWIN}or (Mods = [ssMeta]){$ENDIF} then
    case Key of
      VK_HOME, VK_END:
        if MPV.Core.IsMediaLoaded then
        begin
          // the end: the last frame, mpv at the very end stops (eof)
          if Key = VK_HOME then
            MPVSeekTo(0)
          else
          begin
            if Workspace.FPS.OutputFPS.FPS > 0 then
              FrameMS := Round(1000 / Workspace.FPS.OutputFPS.FPS)
            else
              FrameMS := 40;
            if MPV.Core.GetMediaLenInMs > FrameMS then
              MPVSeekTo(MPV.Core.GetMediaLenInMs - FrameMS)
            else
              MPVSeekTo(0);
          end;
          Result := True;
        end;
    end;
end;

// -----------------------------------------------------------------------------

// the mouse is over the line of a shot change: its frame, in a small window
// above the timeline (tester list of 24/12). The thumbnail already loaded
// (Show thumbnails) or the one in the cache; if there is none, it's generated
// in the background, only that one
procedure TfrmMain.WAVESceneChangeHover(Sender: TObject; const AIndex, ATimeMS, X: Integer);
var
  j : Integer;
  f : String;
  P, B : TPoint;
begin
  // optional, Settings > Video (on by default)
  if (AIndex < 0) or not MPVOptions.ShotChangePreview or not MPV.Core.IsMediaLoaded or
    not Application.Active then
  begin
    HideShotPreview;
    Exit;
  end;

  if FShotPreview = NIL then
    FShotPreview := TShotChangePreviewWindow.Create(Self);

  FShotPreviewTime := ATimeMS;
  FShotPreview.Bitmap.SetSize(0, 0);

  with WAVEOptions do
  begin
    j := BinarySearch_IntArray(ThumbnailTimes, ATimeMS);
    if (j >= 0) and (j <= High(ThumbnailTimes)) and (j <= High(Thumbnails)) and
      (ThumbnailTimes[j] = ATimeMS) and Assigned(Thumbnails[j]) and
      (Thumbnails[j].Width > 0) and (Thumbnails[j].Height > 0) and
      (FThumbnailsKey <> '') then
      FShotPreview.Bitmap.Assign(Thumbnails[j])
    else
    begin
      f := GetThumbnailCacheFile(MPV.Core.FileName, ATimeMS, WAVE.OffsetMs, MPV.Core.VideoCrop);
      if FileExists(f) then
      begin
        try
          FShotPreview.Bitmap.LoadFromFile(f);
        except
          FShotPreview.Bitmap.SetSize(0, 0);
        end;
      end
      else if FileExists(GetExtractAppFile) then
      begin
        if Assigned(FShotPreviewThread) then
        begin
          // not OnTerminate := NIL: see TGenerateThumbnails.Cancel
          TGenerateThumbnails(FShotPreviewThread).Cancel;
          FShotPreviewThread := NIL;
        end;
        FShotPreviewThread := TGenerateThumbnails.Create(MPV.Core.FileName,
          [ATimeMS], Workspace.FPS.OutputFPS.FPS, @DoShotPreviewReady,
          @DoShotPreviewDone, WAVE.OffsetMs);
        TGenerateThumbnails(FShotPreviewThread).Crop := MPV.Core.VideoCrop;
        FShotPreviewThread.Start;
      end;
    end;
  end;

  P := WAVE.ClientToScreen(Point(X, 0));
  B := WAVE.ClientToScreen(Point(X, WAVE.Height));
  FShotPreview.ShowAt(P.X, P.Y - 2, B.Y + 2, GetTimeStr(ATimeMS));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoShotPreviewReady(Sender: TObject; const ATimeMS: Integer; const AFileName: String);
begin
  if (Sender = NIL) or (Sender <> FShotPreviewThread) then Exit;
  // the mouse is still over that shot change
  if (FShotPreview = NIL) or not FShotPreview.Visible or (FShotPreviewTime <> ATimeMS) then Exit;

  try
    FShotPreview.Bitmap.LoadFromFile(AFileName);
  except
    FShotPreview.Bitmap.SetSize(0, 0);
  end;
  FShotPreview.Refresh;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoShotPreviewDone(Sender: TObject);
begin
  if Sender = FShotPreviewThread then
    FShotPreviewThread := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.HideShotPreview;
begin
  FShotPreviewTime := -1;
  if Assigned(FShotPreview) and FShotPreview.Visible then
    FShotPreview.Hide;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.WAVESceneChangeListChange(Sender: TObject);
begin
  // scene changes imported/detected/added/deleted: only the new ones are
  // generated, the rest are reused
  if WAVE.DrawThumbnail and MPV.Core.IsMediaLoaded then
    GenerateThumbnails
  else if WAVE.GetSceneChangeCount = 0 then
    FreeThumbnails;
end;

// -----------------------------------------------------------------------------

