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

procedure TfrmMain.actAboutExecute(Sender: TObject);
begin
  ShowAbout;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actHelpExecute(Sender: TObject);
begin
  OpenURL(ProgramHelpURL);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCheckForUpdatesExecute(Sender: TObject);
begin
  CheckForUpdates;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetupWizardExecute(Sender: TObject);
begin
  ShowWizard;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actOpenCrashLogExecute(Sender: TObject);
begin
  // the unhandled errors written by procCrashLog
  if FileExists(CrashLogFileName) then
    OpenDocument(CrashLogFileName)
  else
    ShowMessageDialog(lngNoErrorsLogged);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCopyDiagnosticInfoExecute(Sender: TObject);
begin
  // versions, paths and tools, to paste in a bug report
  Clipboard.AsText := DiagnosticInfo;
  ShowMessageDialog(lngDiagnosticInfoCopied);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actResetSettingsExecute(Sender: TObject);
begin
  // the default settings in the next start (the current ones kept as .bak);
  // shortcut presets, profiles, recent files and styles aren't touched
  if CustomQuestionDialog(lngAskResetSettings, lngResetSettingsInfo, [dbYes, dbNo]) = mrYes then
  begin
    ResetSettings;
    Close;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actListModeExecute(Sender: TObject);
begin
  SetViewMode(vmList);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSourceModeExecute(Sender: TObject);
begin
  SetViewMode(vmSource);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranscriptionModeExecute(Sender: TObject);
begin
  SetViewMode(vmTranscription);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslatorModeExecute(Sender: TObject);
begin
  actTranslatorMode.Checked := not actTranslatorMode.Checked;
  SetTranslatorMode(actTranslatorMode.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoPreviewExecute(Sender: TObject);
begin
  SetVideoPreview(not actVideoPreview.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTimelineExecute(Sender: TObject);
begin
  SetWaveformPreview(not actTimeline.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actNewSubtitleExecute(Sender: TObject);
begin
  NewSubtitle;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actLoadSubtitleExecute(Sender: TObject);
begin
  LoadSubtitleWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actLoadTranslationExecute(Sender: TObject);
begin
  LoadSubtitleWithDialog(smTranslation);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSaveSubtitleExecute(Sender: TObject);
begin
  SaveCurrentSubtitle;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSaveSubtitleAsExecute(Sender: TObject);
begin
  SaveSubtitleWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSaveTranslationExecute(Sender: TObject);
begin
  SaveCurrentSubtitle(smTranslation);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSaveTranslationAsExecute(Sender: TObject);
begin
  SaveSubtitleWithDialog(smTranslation);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCloseSubtitleExecute(Sender: TObject);
begin
  CloseSubtitle(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCloseAppExecute(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

// The text field with the focus in another window of Tero that is not modal
// (Find and replace...). On macOS the shortcuts of the main menu (Cmd+C, V,
// X, A, Z) are run before that window gets the key, so they copied, pasted
// or selected the entries instead of editing that field. NIL if none
function TfrmMain.EditOfOtherForm: TCustomEdit;
begin
  Result := NIL;
  if (Screen.ActiveCustomForm <> NIL) and (Screen.ActiveCustomForm <> Self) and
    (Screen.ActiveControl is TCustomEdit) and
    (GetParentForm(Screen.ActiveControl) = Screen.ActiveCustomForm) then
    Result := TCustomEdit(Screen.ActiveControl);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUndoExecute(Sender: TObject);
begin
  if EditOfOtherForm <> NIL then
  begin
    {$IFDEF DARWIN}
    MacTextUndo(EditOfOtherForm);
    {$ELSE}
    EditOfOtherForm.Undo;
    {$ENDIF}
    Exit;
  end;
  if Workspace.ViewMode = vmList then
  begin
    // the shot changes: the entries and the selection stay as they are
    if UndoInstance.UndoIsShotChanges then
    begin
      UndoInstance.Undo(VST);
      Exit;
    end;

    UndoInstance.Undo(VST);
    if WAVE.IsTimeLineEnabled then WAVE.ClearSelection;

    if MPVOptions.SubtitleHandleByMPV then
    begin
      if MPVSaveSubtitleTempTrack then
        MPVReloadSubtitleTempTrack;
    end;

    DoAutoCheckErrors(False, True);
  end
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.Undo
  else
    TranscriptionUndo;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actRedoExecute(Sender: TObject);
begin
  // the text field of another window, not the entries (only macOS has a redo
  // for it: nothing is done on the other systems)
  if EditOfOtherForm <> NIL then
  begin
    MacTextRedo(EditOfOtherForm);
    Exit;
  end;
  if Workspace.ViewMode = vmList then
  begin
    // the shot changes: the entries and the selection stay as they are
    if UndoInstance.RedoIsShotChanges then
    begin
      UndoInstance.Redo(VST);
      Exit;
    end;

    UndoInstance.Redo(VST);
    if WAVE.IsTimeLineEnabled then WAVE.ClearSelection;

    if MPVOptions.SubtitleHandleByMPV then
    begin
      if MPVSaveSubtitleTempTrack then
        MPVReloadSubtitleTempTrack;
    end;

    DoAutoCheckErrors(False, True);
  end
  else if Workspace.ViewMode = vmSource then
  begin
  end
  else
    TranscriptionRedo;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCutExecute(Sender: TObject);
begin
  if EditOfOtherForm <> NIL then
  begin
    EditOfOtherForm.CutToClipboard;
    Exit;
  end;
  if edtQuickAction.Focused then
    edtQuickAction.CutToClipboard
  else if Workspace.ViewMode = vmList then
    CopyToClipboard(True)
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.CutToClipboard
  else
    TranscriptionCut;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCopyExecute(Sender: TObject);
begin
  if EditOfOtherForm <> NIL then
  begin
    EditOfOtherForm.CopyToClipboard;
    Exit;
  end;
  // from the popup of a time code: that one, focused or not (the focus set
  // by the right click is not always there yet, then it copied the entries
  // or nothing)
  if (actCopy.ActionComponent = mnuTimeEditCopy) and (popTimeEdit.PopupComponent is TUWTimeEdit) then
    TUWTimeEdit(popTimeEdit.PopupComponent).CopyToClipboard
  else if edtQuickAction.Focused then
    edtQuickAction.CopyToClipboard
  else if Workspace.ViewMode = vmList then
    CopyToClipboard
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.CopyToClipboard
  else
    TranscriptionCopy;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPasteExecute(Sender: TObject);
begin
  if EditOfOtherForm <> NIL then
  begin
    EditOfOtherForm.PasteFromClipboard;
    Exit;
  end;
  if (actPaste.ActionComponent = mnuTimeEditPaste) and (popTimeEdit.PopupComponent is TUWTimeEdit) then
  begin
    with TUWTimeEdit(popTimeEdit.PopupComponent) do
      if Enabled and not ReadOnly then PasteFromClipboard;
  end
  else if edtQuickAction.Focused then
    edtQuickAction.PasteFromClipboard
  else if Workspace.ViewMode = vmList then
    PasteFromClipboard
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.PasteFromClipboard
  else
    TranscriptionPaste;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPasteTextsExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
    VSTPasteSpecialFromClipboard(VST, psmTexts);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPasteTranslationsExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
    VSTPasteSpecialFromClipboard(VST, psmTranslations);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPasteAsTranslationsExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
    VSTPasteSpecialFromClipboard(VST, psmAsTranslations);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPasteTimesExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
    VSTPasteSpecialFromClipboard(VST, psmTimes);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCopyVideoPosToClipboardExecute(Sender: TObject);
begin
  CopyCurrentVideoPosToClipboard;
end;

// -----------------------------------------------------------------------------

// after inserting one entry the next step is to write its text: the focus
// goes to the text box (tester list of 24/12), Esc goes back to the list or
// the timeline. Several entries inserted at once keep the focus where it was
procedure TfrmMain.FocusMemoForNewEntry;
begin
  if (Workspace.ViewMode <> vmList) or not LayoutVST.Visible or (VST.SelectedCount <> 1) then Exit;

  if WAVE.Focused then
    FEditReturnCtrl := WAVE
  else if VST.Focused then
    FEditReturnCtrl := VST
  else if mmoText.Focused or mmoTranslation.Focused then
    Exit // already there (its text is the new entry's)
  else
    FEditReturnCtrl := NIL;
  FocusMemo(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actInsertEntryBeforeExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    VSTInsertEntries(VST, True);
    FocusMemoForNewEntry;
  end
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.Lines.Insert(mmoSourceView.CaretPos.Y, '')
  else
    TranscriptionInsertAbove;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actInsertEntryExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    VSTInsertEntries(VST);
    FocusMemoForNewEntry;
  end
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.Lines.Insert(mmoSourceView.CaretPos.Y+1, '')
  else
    TranscriptionInsertBelow;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDeleteEntryExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if AppOptions.AskForDeleteLines then
    begin
      if (MsgDeleteFiles = mrYes) then
        VSTDeleteEntries(VST);
    end
    else
      VSTDeleteEntries(VST);
  end
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.CutToClipboard
  else
    TranscriptionDelete;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTimeModeExecute(Sender: TObject);
begin
  if Workspace.WorkMode <> wmTime then SetWorkMode(wmTime);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFramesModeExecute(Sender: TObject);
begin
  if Workspace.WorkMode <> wmFrames then SetWorkMode(wmFrames);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnDockVideoExecute(Sender: TObject);
begin
  SetDockVideoWindow(not actUnDockVideo.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnDockWaveformExecute(Sender: TObject);
begin
  SetDockWaveformWindow(not actUnDockWaveform.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowActorOnPreviewExecute(Sender: TObject);
begin
  //
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPreviousSubtitleExecute(Sender: TObject);
begin
  SelectSubtitleAndFocusMemo(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actNextSubtitleExecute(Sender: TObject);
begin
  SelectSubtitleAndFocusMemo(True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFontBoldExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyFontBold, dlSelected, True, True)
    else
      SetTextTag(tst_Bold);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFontItalicExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyFontItalic, dlSelected, True, True)
    else
      SetTextTag(tst_Italic);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFontUnderlineExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyFontUnderline, dlSelected, True, True)
    else
      SetTextTag(tst_Underline);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFontStrikeoutExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyFontStrikeout, dlSelected, True, True)
    else
      SetTextTag(tst_Strikeout);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFontClearExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyFontClear, dlSelected, True, True)
    else
      with GetMemoFocused do Text := RemoveTSTags(Text);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFontColorDlgExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
    with TColorDialog.Create(Self) do
    try
      if Execute then
      begin
        SubtitleInfo.LastSubtitle.Color := Color;
        actFontColor.Execute;
      end;
    finally
      Free;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFontColorExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyFontColor, dlSelected, True, True)
    else
      with SubtitleInfo do
        SetTextTagColor(Format('%s%s%s', [IntToHex(GetBValue(LastSubtitle.Color), 2),
          IntToHex(GetGValue(LastSubtitle.Color), 2),
          IntToHex(GetRValue(LastSubtitle.Color), 2)]));
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAddQuotationMarksExecute(Sender: TObject);
begin
  if Workspace.ViewMode = vmList then
  begin
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyAddQuotationMarks, dlSelected, True, True)
    else
      SetTextQuotes;
  end;
end;

// -----------------------------------------------------------------------------



procedure TfrmMain.MenuItem291Click(Sender: TObject);
var
  Memo: TUWMemo;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then
    VSTDoLoop(VST, @ApplyRemoveLeadingChar, dlSelected, True, True)
  else
  begin
    Memo.Text := RemoveLeadingChar (Memo.Text,['-'],[' ']);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAlignToLeftExecute(Sender: TObject);
begin
  SetAlignTo(shaLeft);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAlignToCenterExecute(Sender: TObject);
begin
  SetAlignTo(shaCenter);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAlignToRightExecute(Sender: TObject);
begin
  SetAlignTo(shaRight);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAlignToNoneExecute(Sender: TObject);
begin
  SetAlignTo(shaNone);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAlignToBottomExecute(Sender: TObject);
begin
  SetVAlignTo(svaBottom);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAlignToMiddleExecute(Sender: TObject);
begin
  SetVAlignTo(svaCenter);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAlignToTopExecute(Sender: TObject);
begin
  SetVAlignTo(svaTop);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaPlayExecute(Sender: TObject);
begin
  MPV.Core.Pause;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaStopExecute(Sender: TObject);
begin
  MPV.Core.Stop;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaAutoScrollExecute(Sender: TObject);
begin
  actMediaAutoScroll.Checked := not actMediaAutoScroll.Checked;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaChangePlayRateExecute(Sender: TObject);
begin
  MPVAlterPlayRate(actMediaChangePlayRate.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaRewindExecute(Sender: TObject);
begin
  MPVSeekTo(False, MPVOptions.SeekTime);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaForwardExecute(Sender: TObject);
begin
  MPVSeekTo(True, MPVOptions.SeekTime);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaPreviousFrameExecute(Sender: TObject);
begin
  MPV.Core.PreviousFrame(MPVOptions.FrameStep);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaNextFrameExecute(Sender: TObject);
begin
  MPV.Core.NextFrame(MPVOptions.FrameStep);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaBack1SecExecute(Sender: TObject);
begin
  MPVSeekTo(False, MSecsPerSec);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaForward1SecExecute(Sender: TObject);
begin
  MPVSeekTo(True, MSecsPerSec);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaBack1MinExecute(Sender: TObject);
begin
  MPVSeekTo(False, MSecsPerSec*SecsPerMin);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaForward1MinExecute(Sender: TObject);
begin
  MPVSeekTo(True, MSecsPerSec*SecsPerMin);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaMoveSubtitleEntryExecute(Sender: TObject);
begin
  if (MPV.Core.GetMediaLenInMs > 0) and actVideoPreview.Checked and (VST.SelectedCount > 0) then
    VSTMoveEntry(VST, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaSetInitialTimeExecute(Sender: TObject);
begin
  if not (MPV.Core.GetMediaLenInMs > 0) or (VSTFocusedNode(VST) < 0) then Exit;
  VSTDoLoop(VST, @ApplySetTimeInitialFromMPV, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaSetFinalTimeExecute(Sender: TObject);
begin
  if not (MPV.Core.GetMediaLenInMs > 0) or (VSTFocusedNode(VST) < 0) then Exit;
  VSTDoLoop(VST, @ApplySetTimeFinalFromMPV, dlSelected, True, True);
  SelectSubtitleAndFocusMemo(True, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaStartSubtitleEntryExecute(Sender: TObject);
begin
  if not (MPV.Core.GetMediaLenInMs > 0) then Exit;
  with SubtitleInfo.LastSubtitle do
  begin
    InitialTime := MPVGetEntryPosInMs;
    SetStatusBarText(Format(lngEntryStartedAt, [GetTimeStr(InitialTime, True)]));
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaEndSubtitleEntryExecute(Sender: TObject);
var
  i, l: Integer;
begin
  if not (MPV.Core.GetMediaLenInMs > 0) then Exit;

  with SubtitleInfo.LastSubtitle do
  begin
    l := MPVGetEntryPosInMs;
    i := Subtitles.FindInsertPos(InitialTime, l);

    if l < InitialTime then
      Exit
    else if l = InitialTime then
      l := AppOptions.Conventions.MinDuration;

    InsertSubtitle(i, InitialTime, l, '', '');
    SetStatusBarText(Format(lngEntryEndedAt, [GetTimeStr(l, True)]));
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaPlaySelectionExecute(Sender: TObject);
begin
  ProcMPV.MPVPlay(mpmSelection);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaPlayFromSelectionExecute(Sender: TObject);
begin
  ProcMPV.MPVPlay(mpmFromSelection);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaPlayBeforeSelectionExecute(Sender: TObject);
begin
  ProcMPV.MPVPlay(mpmBeforeSelection);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaPlayAfterSelectionExecute(Sender: TObject);
begin
  ProcMPV.MPVPlay(mpmAfterSelection);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaAddEntryExecute(Sender: TObject);
var
  i, it, ft, gap: Integer;
  Sel: TUWSubtitleItem;
begin
  if WAVE.IsTimeLineEnabled then
  begin
    if not WAVE.SelectionIsEmpty and WAVE.IsOnlySelection then
    begin
      // the selection is free (it can go over the entries): the new entry is
      // kept in the gap between the previous and the next entry, as the
      // selection was before; if it doesn't fit, as selected
      Sel := WAVE.Selection;
      i   := Subtitles.FindInsertPos(Sel);
      gap := GetDefPause;
      it  := Sel.InitialTime;
      ft  := Sel.FinalTime;
      if (i > 0) and (Subtitles[i-1].FinalTime + gap > it) then
        it := Subtitles[i-1].FinalTime + gap;
      if (i < Subtitles.Count) and (Subtitles[i].InitialTime - gap < ft) then
        ft := Subtitles[i].InitialTime - gap;
      if ft > it then
      begin
        Sel.InitialTime := it;
        Sel.FinalTime   := ft;
      end;
      i := InsertSubtitle(Subtitles.FindInsertPos(Sel), Sel);
      WAVE.SelectSubtitle(i, True, False);
      // WAVE.SelectSubtitle doesn't select it in the list (only a click in the
      // timeline does): the text box kept showing the previous entry, or none,
      // and what was typed there didn't go to the new entry
      VSTSelectNode(VST, i, True, True);
      FocusMemoForNewEntry;
    end
    else if WAVE.SelectionIsEmpty then
    begin
      i := Subtitles.FindInsertPos(WAVE.CursorPosMS, WAVE.CursorPosMS);
      i := InsertSubtitle(i, WAVE.CursorPosMS, CalcNewSubtitleFinalTime(i-1, WAVE.CursorPosMS), '', '');
      WAVE.SelectSubtitle(i, True, False);
      VSTSelectNode(VST, i, True, True);
      FocusMemoForNewEntry;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaDeleteEntryExecute(Sender: TObject);
begin
  if WAVE.IsTimeLineEnabled and not WAVE.IsOnlySelection and (WAVE.SelectedItem <> NIL)then
  begin
    if AppOptions.AskForDeleteLines then
    begin
      if (MsgDeleteFiles = mrYes) then
        DeleteSubtitle(Subtitles.IndexOf(WAVE.SelectedItem));
    end
    else
      DeleteSubtitle(Subtitles.IndexOf(WAVE.SelectedItem));
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaSplitEntryAtCursorPositionExecute(Sender: TObject);
var
  Idx, t1, t2 : Integer;
  Item : TUWSubtitleItem;
begin
  Idx := WAVE.GetSubtitleIdxAtCursorPos;
  if (Idx <> -1) then
  begin
    ClearSubtitleItem(Item);
    Item.InitialTime := Subtitles[Idx].InitialTime;
    Item.FinalTime   := Subtitles[Idx].FinalTime;
    Item.Text        := Subtitles[Idx].Text;
    Item.Translation := Subtitles[Idx].Translation;

    t1 := WAVE.CursorPosMS - GetCorrectTime(AppOptions.Conventions.MinPause, AppOptions.Conventions.PauseInFrames);
    t2 := WAVE.CursorPosMS;

    // Make sure there is enough space for the blank time
    if (t1 < Subtitles[Idx].InitialTime) or (t2 > Subtitles[Idx].FinalTime) then
    begin
      // no blank time
      t1 := WAVE.CursorPosMS - 1;
      t2 := WAVE.CursorPosMS;
    end;
    // Make sur there is no overlapping
    if (t1 = t2) then
      t1 := t1 - 1;

    SetSubtitleTime(idx, t1, TAG_CONTROL_FINALTIME, False, False);
    Item.InitialTime := t2;
    Item.Style       := Subtitles[Idx].Style;
    Item.Actor       := Subtitles[Idx].Actor;
    // the new part keeps the extra info (layer, margins...) of the original
    InsertSubtitle(idx + 1, Item, True, True, Subtitles.CopyExtraInfo(Idx));
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaZoomInExecute(Sender: TObject);
begin
  WAVE.ZoomIn;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaZoomOutExecute(Sender: TObject);
begin
  WAVE.ZoomOut;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaZoomSelectionExecute(Sender: TObject);
begin
  WAVE.ZoomSelection;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGoToNextEntryAndPlayExecute(Sender: TObject);
begin
  GoToNextEntryAndPlay;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGoToPreviousEntryAndPlayExecute(Sender: TObject);
begin
  GoToNextEntryAndPlay(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGoToCurrentEntryInitialTimeExecute(Sender: TObject);
begin
  GoToCurrentEntryTime;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGoToCurrentEntryFinalTimeExecute(Sender: TObject);
begin
  GoToCurrentEntryTime(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPlayCurrentEntryExecute(Sender: TObject);
begin
  PlayCurrentEntry;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCombineEntriesExecute(Sender: TObject);
begin
  VSTCombineEntries(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAutoBreakEntryExecute(Sender: TObject);
var
  Memo: TUWMemo;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then
    VSTDoLoop(VST, @ApplyAutoBreakSubtitles, dlSelected, True, True)
  else
  begin
    Memo.Text := AutoBreakSubtitle(Memo.Text, GetAutoBreakCPL(AppOptions.Conventions, Memo.Text));
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSelectAllExecute(Sender: TObject);
var
  Memo: TUWMemo;
begin
  if EditOfOtherForm <> NIL then
  begin
    EditOfOtherForm.SelectAll;
    Exit;
  end;
  if edtQuickAction.Focused then
    edtQuickAction.SelectAll
  else if Workspace.ViewMode = vmList then
  begin
    // with the mouse over the timeline, select all the entries (not the text)
    if WAVE.IsVisible and WAVE.MouseInClient then
      Memo := NIL
    else
      Memo := GetMemoFocused;

    if Memo <> NIL then
      Memo.SelectAll
    else
    begin
      VST.SelectAll(False);
      UpdateValues;
    end;
  end
  else if Workspace.ViewMode = vmSource then
    mmoSourceView.SelectAll
  else
    TranscriptionSelectAll;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actInvertSelectionExecute(Sender: TObject);
begin
  if Workspace.ViewMode <> vmTranscription then
  begin
    VST.InvertSelection(False);
    UpdateValues;
  end
  else
    TranscriptionSelectInverted;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSelectCurrentToBeginningExecute(Sender: TObject);
begin
  VSTSelectNodes(VST, 0, VSTFocusedNode(VST), False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSelectCurrentToEndExecute(Sender: TObject);
begin
  VSTSelectNodes(VST, VSTFocusedNode(VST), VST.RootNodeCount-1, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actModifySelectionExecute(Sender: TObject);
begin
  ShowModifySelection;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actLoadMediaExecute(Sender: TObject);
begin
  if LoadVideoWithDialog
    then MPV.Core.Stop;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCloseMediaExecute(Sender: TObject);
begin
  MacMediaKeysClear;
  MPV.Core.Close;
  // the timeline can still be used without video
  WAVE.EmptyText := lngasWaveformText;
  WAVE.Close;
  FTimelineWithoutMedia := False;
  FreeThumbnails;
  actCloseMedia.Enabled  := False;
  actWaveExtract.Enabled := False;
  lblMediaTime.Caption   := '';
  lblMediaLength.Caption := '';
  sbrSeek.Position       := 0;
  mnuVideoAudioStream.Clear;
  popSilentZones.Items.Clear;

  mnuVideoPlayback.Enabled  := False;
  mnuVideoAudioStream.Enabled     := False;
  mnuVideoSubtitles.Enabled := False;

  TimerPlayback.Enabled := False;

  EnableActionsByTag([TAG_ACTION_VIDEO, TAG_ACTION_AUDIO], False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFindExecute(Sender: TObject);
begin
  ShowFindAndReplace;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFindNextExecute(Sender: TObject);
begin
  VSTFindNext;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFindPreviousExecute(Sender: TObject);
begin
  VSTFindPrevious;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actReplaceExecute(Sender: TObject);
begin
  ShowFindAndReplace(True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGoToExecute(Sender: TObject);
begin
  ShowGoTo;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMultipleReplaceExecute(Sender: TObject);
begin
  ShowMultipleReplace;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDurationLimitsExecute(Sender: TObject);
begin
  ShowDurationLimits;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAutomaticDurationExecute(Sender: TObject);
begin
  ShowAutomaticDurations;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTimeExpanderExecute(Sender: TObject);
begin
  ShowTimeExpander;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetDelayExecute(Sender: TObject);
begin
  ShowSetDelay;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShiftTimesExecute(Sender: TObject);
begin
  ShowShiftTimes;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShiftTimeMoreExecute(Sender: TObject);
begin
  // the selected entries together, up to the minimum pause with the ones
  // that don't move (Alt/Option: without limit), see VSTShiftSelectedTimes
  if (VST.SelectedCount = 0) or (AppOptions.ShiftTimeMS = 0) then Exit;
  if VSTShiftSelectedTimes(VST, TAG_CONTROL_INITIALTIME, Integer(AppOptions.ShiftTimeMS), True, ssAlt in GetKeyShiftState) then
  begin
    DoAutoCheckErrors;
    UpdateValues(True);
  end
  else
    DoBeep;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShiftTimeLessExecute(Sender: TObject);
begin
  // the selected entries together, up to the minimum pause with the ones
  // that don't move (Alt/Option: without limit), see VSTShiftSelectedTimes
  if (VST.SelectedCount = 0) or (AppOptions.ShiftTimeMS = 0) then Exit;
  if VSTShiftSelectedTimes(VST, TAG_CONTROL_INITIALTIME, -Integer(AppOptions.ShiftTimeMS), True, ssAlt in GetKeyShiftState) then
  begin
    DoAutoCheckErrors;
    UpdateValues(True);
  end
  else
    DoBeep;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actConvertCaseExecute(Sender: TObject);
begin
  ShowConvertCase;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnbreakEntryExecute(Sender: TObject);
var
  Memo: TUWMemo;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then
    VSTDoLoop(VST, @ApplyUnbreakSubtitles, dlSelected, True, True)
  else
  begin
    Memo.Text := UnbreakSubtitles(Memo.Text);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actReverseTextExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyReverseText, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFixRTLPunctuationExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyFixRTLPunctuation, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDivideEntryExecute(Sender: TObject);
begin
  VSTDivideEntry(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMarkEntryExecute(Sender: TObject);
begin
  VSTMarkEntries(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnMarkEntryExecute(Sender: TObject);
begin
  VSTMarkEntries(VST, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAdjustSubtitleExecute(Sender: TObject);
begin
  ShowAdjustSubtitle;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToNextMarkedExecute(Sender: TObject);
begin
  VSTJumpToNextMarkedEntry(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToPreviousMarkedExecute(Sender: TObject);
begin
  VSTJumpToNextMarkedEntry(VST, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToNextEmptyExecute(Sender: TObject);
begin
  VSTJumpToNextEmptyEntry(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToPreviousEmptyExecute(Sender: TObject);
begin
  VSTJumpToNextEmptyEntry(VST, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToNextNoteExecute(Sender: TObject);
begin
  VSTJumpToNextNoteEntry(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToPreviousNoteExecute(Sender: TObject);
begin
  VSTJumpToNextNoteEntry(VST, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actEndCueAddOneFrameExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyEndCueAddOneFrame, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actEndCueSubtractOneFrameExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyEndCueSubtractOneFrame, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actRoundTimesExecute(Sender: TObject);
begin
  ShowRoundTime;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actReadTimingsFromFileExecute(Sender: TObject);
begin
  ReadTimingsFromFileWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actReadTextsFromFileExecute(Sender: TObject);
begin
  ReadTextsFromFileWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExtendLengthToPreviousExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyExtendLengthToPrevious, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExtendLengthToNextExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyExtendLengthToNext, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExtendStartToShotChangeExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyExtendStartToShotChange, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExtendEndToShotChangeExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyExtendEndToShotChange, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

// Actions greyed out when they can't do anything (tester list of 14/12).
// The OnUpdate of an action is called before running it (also from a
// shortcut), when its menu is opened and, for the toolbar buttons, when the
// app is idle. As it sets Enabled, it must also respect what EnableWorkArea
// and SetViewMode (by tag) decide: no subtitle open, transcription mode...

function TfrmMain.ActionsByValEnabled(const AAction: TBasicAction): Boolean;
begin
  if Workspace.ViewMode = vmTranscription then
    Result := (AAction.Tag and TAG_ACTION_TRANSCRIPTION) = TAG_ACTION_TRANSCRIPTION
  else
    Result := VST.Enabled;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExtendToShotChangeUpdate(Sender: TObject);
var
  A: TAction;
  Run: PVirtualNode;
  SC: TIntegerDynArray;
  b: Boolean;
begin
  // greyed out without shot changes, without entries selected, and when no
  // selected entry would change: the previous/next entry is in the way, or
  // there is no shot change before/after it (tester list of 24/12). The same
  // rule as the action (ExtendStart/EndToShotChangeTime)
  A := Sender as TAction;
  b := False;
  if ActionsByValEnabled(A) and (Subtitles.Count > 0) and (VST.SelectedCount > 0) and
    (WAVE.GetSceneChangeCount > 0) then
  begin
    SC  := WAVE.GetSceneChangeList;
    Run := VST.GetFirstSelected;
    while Assigned(Run) and not b do
    begin
      if A = actExtendStartToShotChange then
        b := ExtendStartToShotChangeTime(SC, Run^.Index) >= 0
      else
        b := ExtendEndToShotChangeTime(SC, Run^.Index) >= 0;
      Run := VST.GetNextSelected(Run);
    end;
  end;
  A.Enabled := b;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToShotChangeUpdate(Sender: TObject);
begin
  // the timeline (tag TAG_ACTION_AUDIO) and a shot change to go to
  (Sender as TAction).Enabled := WAVE.IsTimeLineEnabled and
    (FindNextShotChange(Sender = actJumpToPrevShotChange) >= 0);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actEntryStateUpdate(Sender: TObject);

  function HasText(const AIndex: Integer): Boolean;
  begin
    Result := not Subtitles.Text[AIndex].IsEmpty or not Subtitles.Translation[AIndex].IsEmpty;
  end;

  // some entry with text (or translation)
  function AnyText: Boolean;
  var
    i: Integer;
  begin
    Result := False;
    for i := 0 to Subtitles.Count-1 do
      if HasText(i) then Exit(True);
  end;

  // what the text actions work on: the selected entries
  function SelectionHas(const AMultiLine, ASwap: Boolean): Boolean;
  var
    Node: PVirtualNode;
    i: Integer;
  begin
    Result := False;
    Node := VST.GetFirstSelected;
    while Assigned(Node) do
    begin
      i := Node^.Index;
      if Subtitles.ValidIndex(i) then
      begin
        if ASwap then
          Result := Subtitles.Text[i] <> Subtitles.Translation[i]
        else if AMultiLine then
          Result := (Pos(#10, Subtitles.Text[i]) > 0) or (Pos(#10, Subtitles.Translation[i]) > 0)
        else
          Result := HasText(i);
        if Result then Exit;
      end;
      Node := VST.GetNextSelected(Node);
    end;
  end;

  // Autobreak: a selected entry with a line longer than the CPL of the
  // profile that it can break. Greyed out when the lines fit (before, it was
  // enabled and could break them again, worse) or when it can't break them,
  // e.g. only one long word (tester list of 17/12). Up to 500 selected entries
  // are checked, with more it's enabled
  function SelectionCanAutoBreak: Boolean;

    function CanBreak(const AText: String): Boolean;
    var
      Lines: TStringArray;
      i: Integer;
      Max: Cardinal;
    begin
      Result := False;
      if AText = '' then Exit;
      Max := GetCPL(AppOptions.Conventions, AText);
      Lines := RemoveTSTags(AText).Replace(#13, '').Split([#10]);
      for i := 0 to High(Lines) do
        if UTF8Length(Lines[i]) > Max then
        begin
          Result := AutoBreakSubtitle(AText, GetAutoBreakCPL(AppOptions.Conventions, AText)) <> AText;
          Exit;
        end;
    end;

  var
    Node: PVirtualNode;
    i, n: Integer;
  begin
    Result := False;
    n := 0;
    Node := VST.GetFirstSelected;
    while Assigned(Node) do
    begin
      Inc(n);
      if n > 500 then Exit(True);
      i := Node^.Index;
      if Subtitles.ValidIndex(i) and (CanBreak(Subtitles.Text[i]) or CanBreak(Subtitles.Translation[i])) then
        Exit(True);
      Node := VST.GetNextSelected(Node);
    end;
  end;

  // an entry marked/without text/with a note after (or before) the first
  // selected one, as VSTJumpToNext*Entry looks for it
  function CanJump(const AForward: Boolean; const AKind: Integer): Boolean;
  var
    i: Integer;
  begin
    Result := False;
    if not Assigned(VST.GetFirstSelected) then Exit;
    i := VST.GetFirstSelected^.Index;
    repeat
      if AForward then Inc(i) else Dec(i);
      if not Subtitles.ValidIndex(i) then Exit;
      case AKind of
        0: Result := Subtitles[i].Text.IsEmpty;
        1: Result := Subtitles[i].Marked;
      else
        Result := not Subtitles[i].Notes.IsEmpty;
      end;
    until Result;
  end;

var
  A: TAction;
  FocIdx: Integer;
  b: Boolean;
begin
  A := Sender as TAction;
  b := ActionsByValEnabled(A) and (Subtitles.Count > 0);

  if b then
  begin
    FocIdx := VSTFocusedNode(VST);

    if A = actCombineEntries then
      b := VST.SelectedCount > 1
    else if A = actMergeWithNext then
      b := (VST.SelectedCount = 1) and (FocIdx >= 0) and (FocIdx < Subtitles.Count-1)
    else if A = actMergeWithPrevious then
      b := (VST.SelectedCount = 1) and (FocIdx > 0)
    else if A = actJumpToNextEmpty then
      b := CanJump(True, 0)
    else if A = actJumpToPreviousEmpty then
      b := CanJump(False, 0)
    else if A = actJumpToNextMarked then
      b := CanJump(True, 1)
    else if A = actJumpToPreviousMarked then
      b := CanJump(False, 1)
    else if A = actJumpToNextNote then
      b := CanJump(True, 2)
    else if A = actJumpToPreviousNote then
      b := CanJump(False, 2)
    else if A = actSelectCurrentToBeginning then
      b := FocIdx > 0
    else if A = actSelectCurrentToEnd then
      b := (FocIdx >= 0) and (FocIdx < Integer(VST.RootNodeCount)-1)
    else if (A = actTranslate) or (A = actSpellCheck) or (A = actAIReview) or (A = actTTS) or
      (A = actExportTextOnly) or (A = actExportCustomTextFormat) or
      (A = actExportCustomImageFormat) or (A = actExportSUP) then
      // nothing to export without text (they were enabled in an empty
      // subtitle, tester list of 21/12)
      b := AnyText
    else if (A = actStatistics) or (A = actFixSubtitles) or (A = actQualityCheck) then
      b := True // some entry (Subtitles.Count > 0)
    else if A = actUnbreakEntry then
      b := SelectionHas(True, False)
    else if A = actSwapTexts then
      // only in translator mode: outside it the translation is not shown, and
      // swapping emptied the text of the entry (the text went to the hidden
      // translation; tester list of 17/12)
      b := Workspace.TranslatorMode and SelectionHas(False, True)
    else if A = actAutoBreakEntry then
      b := SelectionCanAutoBreak
    // Lines and Words act on the focused entry (and its neighbour)
    else if (A = actPushFirstLineToPreviousEntry) or (A = actPushWordToPreviousEntry) then
      b := (VST.SelectedCount = 1) and (FocIdx > 0) and not Subtitles.Text[FocIdx].IsEmpty
    else if (A = actPushLastLineToNextEntry) or (A = actPushWordToNextEntry) then
      b := (VST.SelectedCount = 1) and (FocIdx >= 0) and (FocIdx < Subtitles.Count-1) and
        not Subtitles.Text[FocIdx].IsEmpty
    else if A = actPullLastLineFromPreviousEntry then
      b := (VST.SelectedCount = 1) and (FocIdx > 0) and not Subtitles.Text[FocIdx-1].IsEmpty
    else if A = actPullFirstLineFromNextEntry then
      b := (VST.SelectedCount = 1) and (FocIdx >= 0) and (FocIdx < Subtitles.Count-1) and
        not Subtitles.Text[FocIdx+1].IsEmpty
    else if (A = actPushWordUp) or (A = actPushWordDown) then
      // a word to move to another line of the same entry
      b := (VST.SelectedCount = 1) and (FocIdx >= 0) and (Pos(#10, Subtitles.Text[FocIdx]) > 0)
    else
      // the rest of Edit > Text (Convert case, Autobreak, Clear text...):
      // a selected entry with text
      b := SelectionHas(False, False);
  end;

  A.Enabled := b;
end;

// -----------------------------------------------------------------------------

// Extend initial time to previous / final time to next: greyed out when no
// selected entry would change, e.g. when it is already there (tester list of
// 16/12). The same rule as the action (ExtendLengthTo*Time)
procedure TfrmMain.actExtendLengthUpdate(Sender: TObject);
var
  A: TAction;
  Run: PVirtualNode;
  b: Boolean;
begin
  A := Sender as TAction;
  b := False;
  if ActionsByValEnabled(A) and (Subtitles.Count > 0) then
  begin
    Run := VST.GetFirstSelected;
    while Assigned(Run) and not b do
    begin
      if A = actExtendLengthToPrevious then
        b := ExtendLengthToPreviousTime(Run^.Index) >= 0
      else
        b := ExtendLengthToNextTime(Run^.Index) >= 0;
      Run := VST.GetNextSelected(Run);
    end;
  end;
  A.Enabled := b;
end;

// -----------------------------------------------------------------------------

// File > Export > Marked subtitles: greyed out without marked entries
procedure TfrmMain.actExportMarkedSubtitlesUpdate(Sender: TObject);
var
  i: Integer;
  b: Boolean;
begin
  b := False;
  if ActionsByValEnabled(Sender as TAction) then
    for i := 0 to Subtitles.Count-1 do
      if Subtitles[i].Marked then
      begin
        b := True;
        Break;
      end;
  (Sender as TAction).Enabled := b;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExportForcedSubtitlesUpdate(Sender: TObject);
var
  i: Integer;
  b: Boolean;
begin
  b := False;
  if ActionsByValEnabled(Sender as TAction) then
    for i := 0 to Subtitles.Count-1 do
      if Subtitles[i].Forced then
      begin
        b := True;
        Break;
      end;
  (Sender as TAction).Enabled := b;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actForcedEntryUpdate(Sender: TObject);
var
  Run: PVirtualNode;
  AllForced: Boolean;
begin
  AllForced := VST.SelectedCount > 0;
  actForcedEntry.Enabled := ActionsByValEnabled(actForcedEntry) and (Subtitles.Count > 0) and (VST.SelectedCount > 0);
  if actForcedEntry.Enabled then
  begin
    Run := VST.GetFirstSelected;
    while Assigned(Run) and AllForced do
    begin
      if Subtitles.ValidIndex(Run^.Index) and not Subtitles[Run^.Index].Forced then
        AllForced := False;
      Run := VST.GetNextSelected(Run);
    end;
  end
  else
    AllForced := False;
  actForcedEntry.Checked := AllForced;
end;

// -----------------------------------------------------------------------------

// Delete, Divide, Mark and Unmark say "entry" with one entry selected and
// "entries" with several. With one, only Mark or Unmark is shown, by the
// state of the entry; with several, both, greyed out when they don't change
// anything (tester list of 16/12)
procedure TfrmMain.actEntriesCaptionUpdate(Sender: TObject);

  procedure SetCaption(const AAction: TAction; const AOne, AMany: String);
  begin
    if VST.SelectedCount > 1 then
      AAction.Caption := AMany
    else
      AAction.Caption := AOne;
  end;

var
  A: TAction;
  Run: PVirtualNode;
  AnyMarked, AnyUnmarked, b: Boolean;
begin
  A := Sender as TAction;
  b := ActionsByValEnabled(A) and (Subtitles.Count > 0);

  if A = actDeleteEntry then
  begin
    // in the source and transcription views it deletes text (not entries)
    if Workspace.ViewMode = vmList then
      SetCaption(A, lngDeleteEntry, lngDeleteEntries)
    else
      A.Caption := lngDeleteEntries;
  end
  else if A = actDivideEntry then
  begin
    SetCaption(A, lngDivideEntry, lngDivideEntries);
    // greyed out when no selected entry has more than one line or is
    // longer than the CPL (before, it did nothing without a word)
    A.Enabled := b and VSTCanDivideEntries(VST);
  end
  else if (A = actMarkEntry) or (A = actUnMarkEntry) then
  begin
    // both at once: the hidden one may not be updated
    SetCaption(actMarkEntry, lngMarkEntry, lngMarkEntries);
    SetCaption(actUnMarkEntry, lngUnmarkEntry, lngUnmarkEntries);
    AnyMarked := False;
    AnyUnmarked := False;
    if b then
    begin
      Run := VST.GetFirstSelected;
      while Assigned(Run) and not (AnyMarked and AnyUnmarked) do
      begin
        if Subtitles.ValidIndex(Run^.Index) then
          if Subtitles[Run^.Index].Marked then
            AnyMarked := True
          else
            AnyUnmarked := True;
        Run := VST.GetNextSelected(Run);
      end;
    end;
    if VST.SelectedCount > 1 then
    begin
      actMarkEntry.Visible   := True;
      actUnMarkEntry.Visible := True;
    end
    else
    begin
      actMarkEntry.Visible   := not AnyMarked;
      actUnMarkEntry.Visible := AnyMarked;
    end;
    actMarkEntry.Enabled   := AnyUnmarked;
    actUnMarkEntry.Enabled := AnyMarked;
  end;
end;

// -----------------------------------------------------------------------------

// "Remove leading hyphens" would change the text or translation of a selected
// entry (or the text being edited)
function TfrmMain.CanRemoveLeadingHyphens: Boolean;
var
  Memo: TUWMemo;
  Node: PVirtualNode;
  i: Integer;
begin
  Memo := GetMemoFocused;
  if Memo <> NIL then
    Exit(RemoveLeadingChar(Memo.Text, ['-'], [' ']) <> Memo.Text);

  Result := False;
  Node := VST.GetFirstSelected;
  while Assigned(Node) do
  begin
    i := Node^.Index;
    if Subtitles.ValidIndex(i) and
      ((RemoveLeadingChar(Subtitles.Text[i], ['-'], [' ']) <> Subtitles.Text[i]) or
       (RemoveLeadingChar(Subtitles.Translation[i], ['-'], [' ']) <> Subtitles.Translation[i])) then
      Exit(True);
    Node := VST.GetNextSelected(Node);
  end;
end;

// -----------------------------------------------------------------------------

// Edit > Text: "Remove leading hyphens" has no action, and the submenus
// (Lines, Words, Right-to-left, Effects) are greyed out when none of their
// items can be used. Called when the menu is opened (Windows, macOS and
// Linux call OnClick of a menu item with a submenu before showing it)
procedure TfrmMain.mnuEditTextsClick(Sender: TObject);

  procedure UpdateSubMenu(const AItem: TMenuItem);
  var
    i: Integer;
    b: Boolean;
  begin
    b := False;
    for i := 0 to AItem.Count-1 do
      if AItem[i].Visible and not AItem[i].IsLine then
      begin
        if Assigned(AItem[i].Action) then AItem[i].Action.Update;
        if AItem[i].Enabled then b := True;
      end;
    AItem.Enabled := b;
  end;

begin
  actClearText.Update;
  // a selected entry that starts with a hyphen (tester list of 17/12)
  MenuItem291.Enabled := actClearText.Enabled and CanRemoveLeadingHyphens;
  UpdateSubMenu(mnuTextLines);
  UpdateSubMenu(mnuTextWords);
  UpdateSubMenu(mnuEditRTL);
  UpdateSubMenu(mnuTextEffects);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetAutomaticDurationExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyAutomaticDuration);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetDefaultGapExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplyDefaultPause);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetGappingExecute(Sender: TObject);
begin
  ShowSetPauses;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSwapTextsExecute(Sender: TObject);
begin
  VSTDoLoop(VST, @ApplySwapTexts, dlSelected, True, True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowColumnNumberExecute(Sender: TObject);
begin
  VSTShowColumn(VST, 0, (Sender as TAction).Checked);
  VSTResize(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowColumnTimesExecute(Sender: TObject);
begin
  VSTShowColumn(VST, 1, (Sender as TAction).Checked);
  VSTResize(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowColumnDurationExecute(Sender: TObject);
begin
  VSTShowColumn(VST, 2, (Sender as TAction).Checked);
  VSTResize(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowColumnCPSExecute(Sender: TObject);
begin
  VSTShowColumn(VST, 6, (Sender as TAction).Checked);
  VSTResize(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowColumnWPMExecute(Sender: TObject);
begin
  VSTShowColumn(VST, 7, (Sender as TAction).Checked);
  VSTResize(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowColumnCPLExecute(Sender: TObject);
begin
  VSTShowColumn(VST, 8, (Sender as TAction).Checked);
  VSTResize(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowColumnStyleAndActorExecute(Sender: TObject);
begin
  VSTShowColumn(VST, 3, (Sender as TAction).Checked);
  VSTResize(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actWebReferenceExecute(Sender: TObject);
var
  Memo : TUWMemo;
  s: String;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then Exit;

  s := Memo.SelText;
  if s = '' then s := GetMemoWordUnderCaret(Memo);
  if s <> '' then OpenURL(Format(AppOptions.WebSearchURL, [s]));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSplitEntryAtPositionExecute(Sender: TObject);

  // the other column (text or translation) is divided near the same relative
  // position, at a space: before, the translation was always lost
  procedure SplitOther(const AText: String; const ARatio: Double; out A, B: String);
  var
    len, p, i : Integer;
  begin
    A := AText;
    B := '';
    len := UTF8Length(AText);
    if len < 2 then Exit;
    p := Round(len * ARatio);
    if p < 1 then p := 1;
    if p >= len then p := len-1;
    // the nearest space or line break
    for i := 0 to len do
    begin
      if (p-i >= 1) and (UTF8Copy(AText, p-i, 1)[1] in [' ', #10, #13]) then
      begin
        p := p-i;
        Break;
      end;
      if (p+i < len) and (UTF8Copy(AText, p+i, 1)[1] in [' ', #10, #13]) then
      begin
        p := p+i;
        Break;
      end;
      if (p-i < 1) and (p+i >= len) then Exit; // a single word: all in the first part
    end;
    A := UTF8Copy(AText, 1, p).Trim;
    B := UTF8Copy(AText, p+1, len-p).Trim;
  end;

var
  Memo   : TUWMemo;
  idx    : Integer;
  sl     : TStringList;
  x, c, i,
  t1, t2,
  it, ft : Integer;
  Item   : TUWSubtitleItem;
  Parts  : array of TUWSubtitleItem;
  Extras : array of Pointer;
  Other  : array[0..1] of String;
  InTranslation : Boolean;
begin
  // the entry is split at the caret of the text or translation box: with the
  // list focused there is no caret (before, "and" let it go on with Memo = NIL)
  Memo := GetMemoFocused;
  if (Memo = NIL) or (VST.SelectedCount <> 1) then Exit;

  // SelStart counts characters, not bytes
  idx := Memo.SelStart;
  if (idx <= 0) or (idx >= UTF8Length(Memo.Text)) then Exit;

  x := VSTFocusedNode(VST);
  if not Subtitles.ValidIndex(x) then Exit;
  InTranslation := (Memo = mmoTranslation);
  Item := Subtitles[x];

  sl := TStringList.Create;
  try
    SplitRegExpr('\|\|', DivideLinesAtPosition(Memo.Text, Item.InitialTime, Item.FinalTime, idx, GetCorrectTime(AppOptions.Conventions.MinPause, AppOptions.Conventions.PauseInFrames)), sl);
    // nothing to split: the entry is not deleted
    if sl.Count < 6 then Exit;

    // the other column, divided where it fits best
    if InTranslation then
      SplitOther(Item.Text, idx / UTF8Length(Memo.Text), Other[0], Other[1])
    else
      SplitOther(Item.Translation, idx / UTF8Length(Memo.Text), Other[0], Other[1]);

    // the parts keep style, actor, alignment and extra info (ASS layer,
    // margins...) of the original; the notes stay in the first one
    SetLength(Parts, 0);
    SetLength(Extras, 0);
    c := 0;
    while sl.Count >= 3 do
    begin
      SetLength(Parts, c+1);
      SetLength(Extras, c+1);
      Parts[c] := Item;
      Parts[c].ErrorType := [];
      if c > 0 then Parts[c].Notes := '';
      t1 := StrToIntDef(sl[0], 0);
      t2 := StrToIntDef(sl[1], 0);
      if Workspace.WorkMode = wmFrames then
      begin
        RoundFramesValue(t1, t2, Workspace.FPS.OutputFPS.FPS, it, ft);
        t1 := it;
        t2 := ft;
      end;
      Parts[c].InitialTime := t1;
      Parts[c].FinalTime   := t2;
      if InTranslation then
      begin
        Parts[c].Translation := sl[2];
        if c <= 1 then Parts[c].Text := Other[c] else Parts[c].Text := '';
      end
      else
      begin
        Parts[c].Text := sl[2];
        if c <= 1 then Parts[c].Translation := Other[c] else Parts[c].Translation := '';
      end;
      Extras[c] := Subtitles.CopyExtraInfo(x);
      for i := 1 to 3 do sl.Delete(0);
      inc(c);
    end;
  finally
    sl.Free;
  end;

  DeleteSubtitle(x, False, False);
  for c := 0 to High(Parts) do
    InsertSubtitle(x+c, Parts[c], False, False, Extras[c]);

  UndoInstance.IncrementUndoGroup;
  SubtitleChanged(True, True);
  DoAutoCheckErrors;
  UpdateValues(True);
end;

// -----------------------------------------------------------------------------

// Notes...: the note of the entry can be added, edited or deleted (tester
// list of 24/12, it was "Add note..."). Undo only if it changed
procedure TfrmMain.actAddNoteExecute(Sender: TObject);
var
  Idx: Integer;
  s: String;
begin
  if VST.SelectedCount = 1 then
  begin
    Idx := VSTFocusedNode(VST);
    if not Subtitles.ValidIndex(Idx) then Exit;
    s := Subtitles[Idx].Notes;
    if NotesDialog(Format('%s (#%d)', [lngNotes, Idx+1]), s) and (s <> Subtitles[Idx].Notes) then
    begin
      UndoInstance.AddUndo(utSubtitleChange, Idx, Subtitles[Idx]);
      Subtitles.ItemPointer[Idx]^.Notes := s;
      SubtitleChanged(True, True);
      VST.Invalidate;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actLoadMediaFromURLExecute(Sender: TObject);
var
  s: String;
begin
  s := InputDialog(lngOpenVideoFromURL, lngURL, '', lngSupportedSites, 'https://github.com/yt-dlp/yt-dlp/blob/master/supportedsites.md');
  if not s.IsEmpty then
  begin
    if not actVideoPreview.Checked then
      actVideoPreview.Execute;

    MPV.Core.Play(s);
    actMediaChangePlayRateExecute(NIL);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslateExecute(Sender: TObject);
begin
  ShowTranslate;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actWaveExtractExecute(Sender: TObject);
begin
  if not MPVHasAudioTrack then
    ShowMessageDialog(lngVideoHasNoAudio)
  else
    ShowWaveExtractor;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSettingsExecute(Sender: TObject);
begin
  ShowSettings;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFormatPropertiesExecute(Sender: TObject);
begin
  ShowFormatProperties;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actRestoreBackupExecute(Sender: TObject);
begin
  ShowRestoreBackup;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFixSubtitlesExecute(Sender: TObject);
begin
  ShowFixSubtitles;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslationMemorySettingsExecute(Sender: TObject);
begin
  ShowTranslationMemorySettings;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslationMemoryListExecute(Sender: TObject);
begin
  ShowTranslationMemoryList;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslationMemoryAddAllExecute(Sender: TObject);
begin
  AddTranslatedLinesToTranslationMemory;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslationMemorySaveCopyExecute(Sender: TObject);
begin
  SaveTranslationMemoryCopy;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslationMemoryOpenFolderExecute(Sender: TObject);
begin
  OpenDocument(TranslationMemoryFolder);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslationMemoryExecute(Sender: TObject);
begin
  ShowTranslationMemory;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTranslationMemoryCloseExecute(Sender: TObject);
begin
  CloseTranslationMemory;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTM1Execute(Sender: TObject);
begin
  // Copy TM Similarity #1 to Translation
  GetTranslationMemoryAtIndex(0);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTM2Execute(Sender: TObject);
begin
  // Copy TM Similarity #2 to Translation
  GetTranslationMemoryAtIndex(1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTM3Execute(Sender: TObject);
begin
  // Copy TM Similarity #3 to Translation
  GetTranslationMemoryAtIndex(2);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actValidateTMExecute(Sender: TObject);
begin
  // validate TM, add to tmx and go to next subtitle
  if (VST.SelectedCount = 1) and (mmoText.Text <> '') and (mmoTranslation.Text <> '') then
  begin
    Subtitles.ItemPointer[VSTFocusedNode(VST)]^.Data := TMX.AddItem(mmoText.Text, mmoTranslation.Text, '');
    actNextSubtitle.Execute;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSpellCheckExecute(Sender: TObject);
begin
  ShowSpellCheck;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAIReviewExecute(Sender: TObject);
begin
  ShowAIReview;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actInsertCurrentTimeExecute(Sender: TObject);
begin
  if (Workspace.ViewMode = vmTranscription) and (MPV.Core.GetMediaLenInMs > 0) and
    Assigned(Workspace.Transcription.Memo) then
  begin
    Workspace.Transcription.Memo.TextInsertAtCarets(' ('+GetTimeStr(MPVGetEntryPosInMs)+') ', False, False, False);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actLoadTranscriptionExecute(Sender: TObject);
begin
  LoadTranscriptionWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSaveTranscriptionExecute(Sender: TObject);
begin
  SaveTranscriptionWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGoToTimeExecute(Sender: TObject);
begin
  if MPV.Core.GetMediaLenInMs > 0 then
    ShowGoToTime;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShotChangesExecute(Sender: TObject);
begin
  ShowShotChanges;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDolbyVisionExecute(Sender: TObject);
begin
  ShowDolbyVision;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAudioToTextExecute(Sender: TObject);
begin
  ShowAudioToText;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAudioSyncExecute(Sender: TObject);
begin
  ShowAudioSync;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actBatchConvertExecute(Sender: TObject);
begin
  ShowBatchConvert;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actQualityCheckExecute(Sender: TObject);
begin
  ShowQualityCheck;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCompareExecute(Sender: TObject);
begin
  ShowCompare;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actStatisticsExecute(Sender: TObject);
begin
  ShowStatistics;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actInsertShotChangeExecute(Sender: TObject);
var
  OldList: TIntegerDynArray;
begin
  OldList := Copy(WAVE.GetSceneChangeList);
  with WAVE do
    // not a second one in the same frame (by the shortcut too)
    if IsTimeLineEnabled and not SceneChangeInFrame(CursorPosMS) then
    begin
      InsertSceneChange(CursorPosMS);
      // to the cache of the video: they are loaded again with it
      SaveShotChangesCache;
      UndoInstance.AddUndoShotChanges(OldList);
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actInsertShotChangeUpdate(Sender: TObject);
begin
  // greyed out when there is already a shot change in the frame of the
  // cursor (tester list of 26/12)
  actInsertShotChange.Enabled := WAVE.IsTimeLineEnabled and
    not WAVE.SceneChangeInFrame(WAVE.CursorPosMS);
end;

// -----------------------------------------------------------------------------

// the shot changes that Delete shot change deletes: the ones in the part
// selected by dragging in the timeline, or the one under the cursor. With an
// entry selected its times are the selection too: the one under the cursor
// goes first (one just inserted out of the entry couldn't be deleted until
// the timeline was clicked again, tester list of 22/12)
function TfrmMain.ShotChangesToDelete(out AStart, AStop: Integer): Integer;
var
  AtCursor: Integer;
begin
  Result := 0;
  AStart := 0;
  AStop  := 0;
  if not WAVE.IsTimeLineEnabled then Exit;

  AStart := WAVE.CursorPosMS;
  AStop  := AStart;
  AtCursor := WAVE.CountSceneChanges(AStart, AStop);
  if WAVE.SelectionIsEmpty or ((AtCursor > 0) and (not WAVE.IsOnlySelection or
    (AStart < WAVE.Selection.InitialTime) or (AStart > WAVE.Selection.FinalTime))) then
    Exit(AtCursor);

  Result := WAVE.CountSceneChanges(WAVE.Selection.InitialTime, WAVE.Selection.FinalTime);
  if Result > 0 then
  begin
    AStart := WAVE.Selection.InitialTime;
    AStop  := WAVE.Selection.FinalTime;
  end
  else
    Result := AtCursor;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDeleteShotChangeUpdate(Sender: TObject);
var
  n, t1, t2: Integer;
begin
  // always up to date: it was only set when the popup menu of the timeline
  // was opened or the selection changed, not after inserting a shot change
  n := ShotChangesToDelete(t1, t2);
  actDeleteShotChange.Enabled := n > 0;
  // "Delete shot change" or "Delete shot changes" (tester list of 17/12)
  if n > 1 then
    actDeleteShotChange.Caption := lngDeleteShotChanges
  else
    actDeleteShotChange.Caption := lngDeleteShotChange;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDeleteShotChangeExecute(Sender: TObject);
var
  OldList: TIntegerDynArray;
  t1, t2: Integer;
begin
  if ShotChangesToDelete(t1, t2) = 0 then Exit;

  // a copy: DeleteSceneChange edits the array in place
  OldList := Copy(WAVE.GetSceneChangeList);
  WAVE.DeleteSceneChange(t1, t2);
  // to the cache of the video: they are loaded again with it
  SaveShotChangesCache;
  UndoInstance.AddUndoShotChanges(OldList);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToNextShotChangeExecute(Sender: TObject);
begin
  GoToNextShotChange;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actJumpToPrevShotChangeExecute(Sender: TObject);
begin
  GoToNextShotChange(True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actViewShotChangeExecute(Sender: TObject);
begin
  WAVE.SceneChangeEnabled := actViewShotChange.Checked;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCenterWaveformExecute(Sender: TObject);
begin
  WAVE.CenterPlayCursor := actCenterWaveform.Checked;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetAsDefaultFormatExecute(Sender: TObject);
begin
  Workspace.DefFormat := TUWSubtitleFormats(cboFormat.ItemIndex+1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetAsDefaultEncodingExecute(Sender: TObject);
begin
  Workspace.DefEncoding := cboEncoding.ItemIndex;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDetectSilentZonesExecute(Sender: TObject);
begin
  popSilentZones.Items.Clear;
  FillMenuWithSilentZone(popSilentZones);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDetectDialogSegmentsExecute(Sender: TObject);
begin
  DetectDialogSegments;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowThumbnailsExecute(Sender: TObject);
begin
  WAVE.DrawThumbnail := actShowThumbnails.Checked;
  WAVE.DoUpdate;

  if WAVE.DrawThumbnail then
  begin
    if LayoutWaveform.Height < 150 then
      LayoutWaveform.Height := 210;

    // if I only change the height the order is messed up :S
    StatusBar.Top        := 0;
    LayoutWaveform.Top   := 0;
    SplitterWaveform.Top := 0;

    GenerateThumbnails;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowSpectrogramExecute(Sender: TObject);
begin
  // under the wave, which is drawn translucent over it
  WAVE.ShowSpectrogram := actShowSpectrogram.Checked;
end;

// -----------------------------------------------------------------------------

// the thumbnails are a cache in the temp folder: delete the ones of this video
// and generate them again
procedure TfrmMain.actRegenerateThumbnailsExecute(Sender: TObject);
begin
  if not MPV.Core.IsMediaLoaded then Exit;

  FreeThumbnails;
  DeleteDirectory(GetThumbnailsCacheDir(MPV.Core.FileName), True);

  if WAVE.DrawThumbnail then
    GenerateThumbnails
  else
  begin
    actShowThumbnails.Checked := True;
    actShowThumbnailsExecute(NIL);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTBXExecute(Sender: TObject);
begin
  ShowTBX;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTBXListExecute(Sender: TObject);
begin
  ShowTBXList;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTBXSettingsExecute(Sender: TObject);
begin
  ShowTBXSettings;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTBXEditExecute(Sender: TObject);
begin
  ShowTBXEdit;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTBXCloseExecute(Sender: TObject);
begin
  CloseTBX;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExportMarkedSubtitlesExecute(Sender: TObject);
begin
  if Workspace.TranslatorMode then
    ExportMarkedSubtitleWithDialog(smTranslation)
  else
    ExportMarkedSubtitleWithDialog;
end;

// -----------------------------------------------------------------------------

// File > Export > Forced subtitles only: the entries marked as forced, for
// the file of forced subtitles a delivery asks apart
procedure TfrmMain.actExportForcedSubtitlesExecute(Sender: TObject);
begin
  if Workspace.TranslatorMode then
    ExportMarkedSubtitleWithDialog(smTranslation, True)
  else
    ExportMarkedSubtitleWithDialog(smText, True);
end;

// -----------------------------------------------------------------------------

// Entries > Forced subtitle: checked when all the selected entries are
// forced; then it takes the mark away, if not it puts it on all of them
procedure TfrmMain.actForcedEntryExecute(Sender: TObject);
begin
  VSTForceEntries(VST, not actForcedEntry.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExportTextOnlyExecute(Sender: TObject);
begin
  if Workspace.TranslatorMode then
    ExportTextOnlySubtitleWithDialog(smTranslation)
  else
    ExportTextOnlySubtitleWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actImportSubtitlesExecute(Sender: TObject);
begin
  ImportSubtitleWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaSubSizeIncExecute(Sender: TObject);
begin
  MPVOptions.TextSize += 2;
  Constrain(MPVOptions.TextSize, 4, 100);
  MPV.Core.SetTextSize(MPVOptions.TextSize);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaSubSizeDecExecute(Sender: TObject);
begin
  MPVOptions.TextSize -= 2;
  Constrain(MPVOptions.TextSize, 4, 100);
  MPV.Core.SetTextSize(MPVOptions.TextSize);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaVolumeUpExecute(Sender: TObject);
begin
  Inc(MPVOptions.Volume.Percent, 5);
  if MPVOptions.Volume.Percent > 100 then
    MPVOptions.Volume.Percent := 100;

  sbrVolume.Position := MPVOptions.Volume.Percent; //MPV.Core.SetAudioVolume(MPVOptions.Volume.Percent);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaVolumeDownExecute(Sender: TObject);
begin
  if MPVOptions.Volume.Percent >= 5 then
    Dec(MPVOptions.Volume.Percent, 5);

  sbrVolume.Position := MPVOptions.Volume.Percent; //MPV.Core.SetAudioVolume(MPVOptions.Volume.Percent);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMediaVolumeMuteExecute(Sender: TObject);
begin
  MPVOptions.Volume.Mute := not MPVOptions.Volume.Mute;
  UpdateMuteIcon;
  MPV.Core.SetAudioMute(MPVOptions.Volume.Mute);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarFileExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, ToolBarMainFile, actShowToolbarFile.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarGeneralExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, ToolBarMainGeneral, actShowToolbarGeneral.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarEntryExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, ToolBarMainEntry, actShowToolbarEntry.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarViewExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, ToolBarMainView, actShowToolbarView.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarFPSExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, ToolBarFPS, actShowToolbarFPS.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarFormatExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, ToolBarFormat, actShowToolbarFormat.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarEncodingExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, ToolBarEncoding, actShowToolbarEncoding.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowToolbarQuickActionExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarMain, edtQuickAction, actShowToolbarQuickAction.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowWaveformToolbarControlsExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarWaveform, ToolBarWaveformControls, actShowWaveformToolbarControls.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowWaveformToolbarEntryExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarWaveform, ToolBarWaveformEntry, actShowWaveformToolbarEntry.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowWaveformToolbarZoomExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarWaveform, ToolBarWaveformZoom, actShowWaveformToolbarZoom.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowWaveformToolbarShotchangesExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarWaveform, ToolBarWaveformShotchanges, actShowWaveformToolbarShotchanges.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowWaveformToolbarOtherExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolbarWaveform, ToolBarWaveformOther, actShowWaveformToolbarOther.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowEditorToolbarBasicExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarEditor, ToolBarEditorBasic, actShowEditorToolbarBasic.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowEditorToolbarFormatExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarEditor, ToolBarEditorFormat, actShowEditorToolbarFormat.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowEditorToolbarAlignmentExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarEditor, ToolBarEditorAlignment, actShowEditorToolbarAlignment.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowEditorToolbarEntryExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarEditor, ToolBarEditorEntry, actShowEditorToolbarEntry.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowEditorToolbarLinesExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarEditor, ToolBarEditorLines, actShowEditorToolbarLines.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowEditorToolbarWordsExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarEditor, ToolBarEditorWords, actShowEditorToolbarWords.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowVideoToolbarControlsExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarVideo, ToolBarVideoControls, actShowVideoToolbarControls.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowVideoToolbarEntryExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarVideo, ToolBarVideoEntry, actShowVideoToolbarEntry.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowVideoToolbarOtherExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarVideo, ToolBarVideoOther, actShowVideoToolbarOther.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actShowVideoToolbarVolumeExecute(Sender: TObject);
begin
  UpdateCoolBar(CoolBarVideo, ToolBarVideoVolume, actShowVideoToolbarVolume.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSortExecute(Sender: TObject);
begin
  VSTSort(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExportCustomTextFormatExecute(Sender: TObject);
begin
  ShowCustomTextFormat;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExportCustomImageFormatExecute(Sender: TObject);
begin
  ShowCustomImageFormat;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actExportSUPExecute(Sender: TObject);
begin
  ShowExportSUP;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actImportSUPExecute(Sender: TObject);
begin
  ShowImportSUP;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoOCRExecute(Sender: TObject);
begin
  ShowVideoOCR;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actImportFromVideoExecute(Sender: TObject);
begin
  // Stream extractor, with the video open in Tero: "Open in Tero" opens the
  // subtitle track chosen
  if FileExists(MPV.Core.FileName) then
    ShowStreamExtractor(MPV.Core.FileName)
  else
    ShowStreamExtractor;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actImportPlainTextExecute(Sender: TObject);
begin
  ImportPlainTextWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actActorExecute(Sender: TObject);
begin
  ShowActors;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actStylesExecute(Sender: TObject);
begin
  ShowStyles;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actLoadProjectExecute(Sender: TObject);
begin
  LoadProjectWithDialog;
end;

// -----------------------------------------------------------------------------

// the open project (no dialog), or Save project as if there is none
procedure TfrmMain.actSaveProjectExecute(Sender: TObject);
begin
  SaveCurrentProject;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSaveProjectAsExecute(Sender: TObject);
begin
  SaveProjectWithDialog;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actWebPreviewExecute(Sender: TObject);
begin
  SaveForWebPreview;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actScreenshotToFileExecute(Sender: TObject);
var
  s : String;
begin
  if MPV.Core.IsMediaLoaded then
  begin
    s := Format('%s%s%d.png', [ScreenshotsFolder, MPVMediaBaseName, MPV.Core.GetMediaPosInMs]);
    MPV.Core.ScreenshotToFile(s);
    SetStatusBarText(s);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actRemoveLineFromEntryExecute(Sender: TObject);
var
  s : String;
  numbers : TStringArray;
begin
  s := InputDialog(actRemoveLineFromEntry.Caption, lngLine, '', '', '', 93, True);
  if not s.IsEmpty then
  begin
    numbers := s.Split(',');
    try
      VSTDeleteLineFromEntry(VST, numbers);
    finally
      SetLength(numbers, 0);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPushFirstLineToPreviousEntryExecute(Sender: TObject);
begin
  PushFirstLineToPreviousEntry(VSTFocusedNode(VST));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPushLastLineToNextEntryExecute(Sender: TObject);
begin
  PushLastLineToNextEntry(VSTFocusedNode(VST));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPullLastLineFromPreviousEntryExecute(Sender: TObject);
begin
  PullLastLineFromPreviousEntry(VSTFocusedNode(VST));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPullFirstLineFromNextEntryExecute(Sender: TObject);
begin
  PullFirstLineFromNextEntry(VSTFocusedNode(VST));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actRemoveUnicodeControlCharsExecute(Sender: TObject);
var
  Memo: TUWMemo;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then
    VSTDoLoop(VST, @ApplyRemoveUnicodeControlChars, dlSelected, True, True)
  else
    Memo.Text := RemoveUnicodeControlChars(Memo.Text);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPushWordUpExecute(Sender: TObject);
begin
  PushWord(VSTFocusedNode(VST), GetMemoFocusedCaretLineY, pwmUp);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPushWordDownExecute(Sender: TObject);
begin
  PushWord(VSTFocusedNode(VST), GetMemoFocusedCaretLineY, pwmDown);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPushWordToPreviousEntryExecute(Sender: TObject);
begin
  PushWord(VSTFocusedNode(VST), GetMemoFocusedCaretLineY, pwmToPrevious);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPushWordToNextEntryExecute(Sender: TObject);
begin
  PushWord(VSTFocusedNode(VST), GetMemoFocusedCaretLineY, pwmToNext);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMergeWithNextExecute(Sender: TObject);
begin
  MergeWithNext(VSTFocusedNode(VST));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actMergeWithPreviousExecute(Sender: TObject);
begin
  MergeWithNext(VSTFocusedNode(VST), True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actClearTextExecute(Sender: TObject);
var
  Memo : TUWMemo;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then
    VSTDoLoop(VST, @ApplyClearText, dlSelected, True, True)
  else
    Memo.Text := '';
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGenerateVideoExecute(Sender: TObject);
begin
  ShowGenerateVideo;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actEmbedSubtitlesExecute(Sender: TObject);
begin
  ShowEmbedSubtitles;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actGenerateBlankVideoExecute(Sender: TObject);
begin
  ShowGenerateBlankVideo;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlLRMExecute(Sender: TObject);
begin
  InsertMemoText(UCC_LRM, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlRLMExecute(Sender: TObject);
begin
  InsertMemoText(UCC_RLM, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeZWJExecute(Sender: TObject);
begin
  InsertMemoText(UCC_ZWJ, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlZWNJExecute(Sender: TObject);
begin
  InsertMemoText(UCC_ZWNJ, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlLREExecute(Sender: TObject);
begin
  InsertMemoText(UCC_LRE, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlRLEExecute(Sender: TObject);
begin
  InsertMemoText(UCC_RLE, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlLROExecute(Sender: TObject);
begin
  InsertMemoText(UCC_LRO, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlRLOExecute(Sender: TObject);
begin
  InsertMemoText(UCC_RLO, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actUnicodeCtrlPDFExecute(Sender: TObject);
begin
  InsertMemoText(UCC_PDF, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterHFlipExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterNegativeExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterBlurExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterEdgeEnhanceExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterEmbossExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterSharpenExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterVFlipExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterVintageExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoFilterDeinterlaceExecute(Sender: TObject);
begin
  MPVSetVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAudioFilterDialoguEnhanceExecute(Sender: TObject);
begin
  MPVSetAudioFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAudioFilterSpeechNormalizerExecute(Sender: TObject);
begin
  MPVSetAudioFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAudioFilterSurroundExecute(Sender: TObject);
begin
  MPVSetAudioFilters;
end;

// -----------------------------------------------------------------------------

// Video > Safe area: the frames over the video, to see that the text and
// the important picture stay inside them
procedure TfrmMain.actSafeAreaExecute(Sender: TObject);
begin
  if actSafeAreaEBU.Checked then
    MPVOptions.SafeArea := saEBU
  else if actSafeAreaClassic.Checked then
    MPVOptions.SafeArea := saClassic
  else
    MPVOptions.SafeArea := saNone;
  MPVUpdateSafeArea;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actAudioChannelExecute(Sender: TObject);
begin
  // Media > Audio channel: listen to only one channel of a stereo track
  // (e.g. a different language on each side)
  MPVSetAudioFilters;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetGUILayout0Execute(Sender: TObject);
begin
  SetWorkspaceLayout;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetGUILayout1Execute(Sender: TObject);
begin
  SetWorkspaceLayout(1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actSetGUILayout2Execute(Sender: TObject);
begin
  SetWorkspaceLayout(2);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVARDefaultExecute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(arDefault);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAR43Execute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(ar4_3);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAR169Execute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(ar16_9);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAR1851Execute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(ar185_1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAR2351Execute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(ar235_1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAR1661Execute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(ar166_1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAR1751Execute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(ar175_1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVAR2391Execute(Sender: TObject);
begin
  MPVSetVideoAspectRatio(ar239_1);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVARAutoCropExecute(Sender: TObject);
begin
  // a toggle: on, detects the black bars of the current frame; off, removes the crop
  MPVAutoCrop(MPV.Core.VideoCrop.IsEmpty);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVARCycleExecute(Sender: TObject);
begin
  MPVCycleVideoAspectRatio;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actPanAndScanExecute(Sender: TObject);
begin
  MPVSetPanAndScan(not actPanAndScan.Checked);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoInformationExecute(Sender: TObject);
begin
  MPVShowVideoInformation;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFocusInitialTimeExecute(Sender: TObject);
begin
  SetFocusTimeEdit(TAG_CONTROL_INITIALTIME);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actFocusFinalTimeExecute(Sender: TObject);
begin
  SetFocusTimeEdit(TAG_CONTROL_FINALTIME);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actCharacterMapExecute(Sender: TObject);
begin
  ShowCharacterMap;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTextEffectTypewriterExecute(Sender: TObject);
begin
  VSTTextEffect(VST, fxTypewriter, 0, 0);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTextEffectFlashExecute(Sender: TObject);
begin
  VSTTextEffect(VST, fxFlash, 250, 100);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actDistributeEntriesEvenlyExecute(Sender: TObject);
begin
  VSTDistributeEntriesEvenly(VST);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actStreamExtractorExecute(Sender: TObject);
begin
  ShowStreamExtractor;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actTTSExecute(Sender: TObject);
begin
  ShowTTS;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoDubbingExecute(Sender: TObject);
begin
  ShowVideoDubbing;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.actVideoOffsetExecute(Sender: TObject);
begin
  ShowVideoOffset;
end;

// -----------------------------------------------------------------------------

