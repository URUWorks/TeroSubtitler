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

procedure TfrmMain.MPVClick(Sender: TObject);
begin
  actMediaPlay.Execute;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVEndFile(ASender: TObject; AReason, AError: Integer);
begin
  MediaOpeningFile := ''; // see LoadVideo
  StopURLLoadTimer;
  MPVUpdateMediaTitle(True);
  MPVOptions.EndTime := 0;
  SetStatusBarText('');
  MPVUpdateSafeArea; // without video: away

  // This runs inside the mpv event thread Synchronize: a modal dialog here
  // blocks that thread, and closing the media meanwhile (it waits for the
  // thread) freezes the app. Show it after the event returns.
  // not when closing the app (see FormClose)
  if (AReason = MPV_END_FILE_REASON_ERROR) and not Application.Terminated and
    not (csDestroying in ComponentState) then
    Application.QueueAsyncCall(@DoMPVLoadError, AError);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoAutoExtractWaveform(Data: PtrInt);
begin
  if WAVE.IsPeakDataLoaded or MPV.Core.FileName.IsEmpty or
    not FileExists(GetExtractAppFile) then Exit;

  // a video without audio has no waveform to extract
  if not MPVHasAudioTrack then Exit;

  ShowWaveExtractor(True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoCheckRoundTimesOnLoad(Data: PtrInt);
begin
  // the fps of the subtitle and the video's differ: convert it? (procFiles)
  // before rounding: that one is done with the fps of the video
  CheckFPSMismatchOnLoad;
  // opened a file in ms in frames mode: round its timings? (procFiles)
  CheckRoundTimesOnLoad;
  // Hardcoded subtitles (OCR) asked without media: its video is loaded now
  // (procForms). Not the offer of its subtitle tracks then
  if OpenPendingVideoOCR then Exit;
  // a video with subtitle tracks and no subtitle: open one? (procImportFromVideo)
  OfferVideoSubtitles;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoMPVLoadError(Data: PtrInt);
begin
  // an url: the usual failure is yt-dlp (missing, blocked video, etc.), the
  // generic "unrecognized format" says nothing useful
  if (FLoadingURL <> '') and (Data <> MPV_ERROR_AO_INIT_FAILED) and
    (Data <> MPV_ERROR_VO_INIT_FAILED) then
  begin
    ShowURLLoadError(FLoadingURL);
    Exit;
  end;

  case Data of
    // Generic error on loading.
    //MPV_ERROR_LOADING_FAILED: ShowErrorMessageDialog(lngUnableToLoad);
    // Initializing the audio output failed.
    MPV_ERROR_AO_INIT_FAILED: ShowErrorMessageDialog(lngVideoErrorAOInitFailed);
    // Initializing the video output failed.
    MPV_ERROR_VO_INIT_FAILED: ShowErrorMessageDialog(lngVideoErrorVOInitFailed);
    // There was no audio or video data to play.
    MPV_ERROR_NOTHING_TO_PLAY: ShowErrorMessageDialog(lngVideoErrorNothingToPlay);
    // The file format could not be determined, or the file was too broken to open it.
    //MPV_ERROR_UNKNOWN_FORMAT: ShowErrorMessageDialog(lngUnableToLoad);
  else
    ShowErrorMessageDialog(lngUnableToLoad);
  end;
end;

// -----------------------------------------------------------------------------

// the error of yt-dlp without the sentences with links ("See https://... for
// how to manually pass cookies"), ALink is the first one
function YTDLPErrorWithoutLinks(const AMsg: String; var ALink: String): String;
var
  re: TRegExpr;
  parts: TStringArray;
  p: String;
  i: Integer;
begin
  Result := AMsg;
  ALink := '';
  if Pos('http', AMsg) = 0 then Exit;

  re := TRegExpr.Create('https?://[^\s)\]>"'']+');
  try
    if re.Exec(AMsg) then
      ALink := re.Match[0];
  finally
    re.Free;
  end;
  // the dot that ends the sentence is not part of the link
  while (ALink <> '') and (ALink[Length(ALink)] in ['.', ',', ';', ':']) do
    SetLength(ALink, Length(ALink)-1);

  Result := '';
  parts := AMsg.Split(['. ']);
  for i := 0 to High(parts) do
  begin
    p := Trim(parts[i]);
    if (p = '') or (Pos('http', p) > 0) then Continue;
    if not (p[Length(p)] in ['.', '!', '?']) then
      p := p + '.';
    if Result <> '' then Result := Result + ' ';
    Result := Result + p;
  end;
  // only links: keep it as it was
  if Result = '' then Result := AMsg;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.ShowURLLoadError(const AURL: String);
var
  Output: TStringList;
  Args: TStringArray;
  s, msg: String;
  i: Integer;
begin
  // without yt-dlp mpv can only open direct links to media files
  if (YTDLPFileName = '') or not FileExists(YTDLPFileName) then
  begin
    if CustomQuestionDialog(lngUnableToLoadURL, lngYTDLPNotInstalled, [dbYes, dbNo]) = mrYes then
    begin
      if UpdateYTDLP(YTDLPFileName, s) then
        MPV.Core.YTDLPFileName := YTDLPFileName
      else if s <> '' then
        ShowErrorMessageDialog(s);
    end;
    Exit;
  end;

  // ask yt-dlp itself (same options as the ytdl_hook) and show its error
  msg := '';
  SetStatusBarText(lngasCheckingURL, 0, False);
  Screen.Cursor := crHourGlass;
  Output := NIL;
  try
    Args := Concat(YTDLPExtraArgs, ['--simulate', '--no-playlist', '--no-warnings', AURL]);
    ExecuteAppLoop(YTDLPFileName, Args, Output);
    if Assigned(Output) then
      for i := Output.Count-1 downto 0 do
      begin
        s := Trim(Output[i]);
        if s.StartsWith('ERROR:') then
        begin
          msg := Trim(Copy(s, 7, Length(s)));
          Break;
        end;
      end;
  finally
    Output.Free;
    Screen.Cursor := crDefault;
    SetStatusBarText('');
  end;

  // a signed in session needed (age restricted, "not a bot"), or the cookies
  // of the browser couldn't be read: what to do
  s := YTDLPCookiesErrorHint(msg);

  // the links of yt-dlp (its FAQ, made for the command line) don't wrap
  // and were cut: the sentences with them are removed and the first one is
  // opened with "More information"
  FURLErrorLink := '';
  msg := YTDLPErrorWithoutLinks(msg, FURLErrorLink);

  if s <> '' then
    msg := msg + LineEnding + LineEnding + s;

  if msg <> '' then
  begin
    if FURLErrorLink <> '' then
      ShowErrorMessageDialog(lngUnableToLoadURL + LineEnding + LineEnding +
        lngYTDLPSays + LineEnding + msg, '', False, False, lngURLErrorMoreInfo, @URLErrorLinkClick)
    else
      ShowErrorMessageDialog(lngUnableToLoadURL + LineEnding + LineEnding +
        lngYTDLPSays + LineEnding + msg, '', False, False);
  end
  else
    ShowErrorMessageDialog(lngUnableToLoadURL);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.URLErrorLinkClick(Sender: TObject);
begin
  if FURLErrorLink <> '' then
    OpenURL(FURLErrorLink);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVStartFile(Sender: TObject);
begin
  MPVOptions.EndTime := 0;
  MPVUpdateMediaTitle(True);

  if MPV.Core.FileName.StartsWith('http') then
    FLoadingURL := MPV.Core.FileName
  else
    FLoadingURL := '';

  if MPV.Core.FileName.StartsWith('http') then
  begin
    // yt-dlp gives no progress, show the elapsed time so it doesn't look
    // stuck (it can take a while: JS challenges, format selection...)
    if FURLLoadTimer = NIL then
    begin
      FURLLoadTimer := TTimer.Create(Self);
      FURLLoadTimer.Interval := 1000;
      FURLLoadTimer.OnTimer  := @URLLoadTimerTimer;
    end;
    FURLLoadStart := GetTickCount64;
    URLLoadTimerTimer(NIL);
    FURLLoadTimer.Enabled := True;
  end
  else
    SetStatusBarText(lngasReadingVideoFile);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.URLLoadTimerTimer(Sender: TObject);
begin
  SetStatusBarText(Format(lngasLoadingVideoFromURL,
    [TimeToString(GetTickCount64 - FURLLoadStart, 'mm:ss')]), 0, False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.StopURLLoadTimer;
begin
  if Assigned(FURLLoadTimer) and FURLLoadTimer.Enabled then
  begin
    FURLLoadTimer.Enabled := False;
    SetStatusBarText('');
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVFileLoaded(Sender: TObject);
var
  MRUInfoObject: TMRUInfoObject;
begin
  MediaOpeningFile := ''; // see LoadVideo
  StopURLLoadTimer;
  SetStatusBarText('');
  EnableActionsByTag([TAG_ACTION_VIDEO], True);
  MPVUpdateMediaTitle;
  RefreshAppTitle;
  // apply the text options at runtime too: the start options alone could
  // leave the overlay with mpv's default OSD size (seen on macOS)
  UpdateMPVOptions;
  MPV.Core.ShowOverlayText('');
  MPVSetFilters;
  MPVSetPanAndScan(actPanAndScan.Checked);
  MPVSetSeekOffsetForFormat;
  // an audio file has no frame rate: its frame steps at the project's one
  MPV.Core.DefaultFPS := Workspace.FPS.OutputFPS.FPS;
  // a new file: the overlay is sent again
  MPVUpdateSafeArea(True);
  MPVQueueSafeAreaUpdate;
  // the crop is kept if the same file is reloaded, removed with another one
  actVARAutoCrop.Checked := (not MPV.Core.VideoCrop.IsEmpty);

  SubtitleInfo.LastSubtitle.ShowIndex := 0;
  sbrSeek.Max := MPV.Core.GetMediaLenInMs;
  sbrSeek.Enabled := True;
  // the timeline was used without video (length of the entries): now it's
  // the one of the video, and the waveform can be extracted
  if FTimelineWithoutMedia then
  begin
    FTimelineWithoutMedia := False;
    WAVE.Close;
  end;
  // the timeline must reach the end of the video, its audio can end before
  WAVE.VideoLengthMS := MPV.Core.GetMediaLenInMs;

  if Assigned(frmVideo) then
    frmVideo.Caption := MPVMediaName;

  actCloseMedia.Enabled       := True;
  mnuVideoPlayback.Enabled    := True;
  mnuVideoSubtitles.Enabled   := True;

  MRUInfoObject := MRU.GetValues(SubtitleInfo.Text.FileName);

  if (MPVOptions.AutoStartPlaying and MPVOptions.UnDockData.FileName.IsEmpty) or
     (not MPVOptions.UnDockData.FileName.IsEmpty and not MPVOptions.UnDockData.Paused) then
  begin
    if not MPV.Core.IsPlaying then
      actMediaPlay.Execute;
  end;
  //else if not MPVOptions.UnDockData.FileName.IsEmpty then
  PrepareUnDockData(True);

  if (not WAVE.IsPeakDataLoaded and Assigned(MRUInfoObject) and not MRUInfoObject.WaveformFile.IsEmpty) or (not MPVOptions.UnDockData.WAVELoaded) then
    LoadAudio(GetMediaFileNameIfExists(MPV.Core.FileName, TWaveformAudioExts));

  if not WAVE.IsPeakDataLoaded then
  begin
    WAVE.EmptyText := lngasWaveformText;
    // not inside the mpv event (it's a modal form)
    // also with media from an url: the extractor gets its audio with yt-dlp
    if MPVOptions.AutoExtractWaveform and
      not Application.Terminated and not (csDestroying in ComponentState) then
      Application.QueueAsyncCall(@DoAutoExtractWaveform, 0);
  end;

  TimerPlayback.Enabled := True;

  // another video with a subtitle open: its fps is compared with the
  // subtitle's too, not only when the subtitle is opened (procFiles)
  CheckFPSMismatchOnVideoLoad;
  // the fps of the video is known now (not inside the mpv event, it's a modal form)
  if not Application.Terminated and not (csDestroying in ComponentState) then
    Application.QueueAsyncCall(@DoCheckRoundTimesOnLoad, 0);

  if MPVOptions.SubtitleHandleByMPV then
  begin
    if MPVSaveSubtitleTempTrack then
      MPVLoadSubtitleTempTrack;
  end;

  if Assigned(MRUInfoObject) then
  begin
    if MPVOptions.UnDockData.FileName.IsEmpty then
      WAVE.SetPlayCursorMS(MRUInfoObject.WAVEPosition);
  end;

  UpdateVideoLengthString;
  RefreshAppTitle;

  if WAVE.DrawThumbnail then
    GenerateThumbnails;

  // a project (.tero1) opened: its aspect ratio, filters, volume, audio
  // track, position... (only if this is its video)
  ApplyProjectPlayerState;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVPause(Sender: TObject);
begin
  actMediaPlay.ImageIndex := 38;
  MacMediaKeysUpdate(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVPlay(Sender: TObject);
begin
  actMediaPlay.ImageIndex := 39;
  MacMediaKeysUpdate(True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVStop(Sender: TObject);
begin
  MPVPause(Sender);
end;

// -----------------------------------------------------------------------------

// the safe area follows the size of the video in the window
procedure TfrmMain.MPVResize(Sender: TObject);
begin
  MPVQueueSafeAreaUpdate;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVTracksReconfigured(Sender: TObject);
begin
  UpdateMediaAudioControls;
  // the size of the video can change (another stream, a crop...)
  MPVQueueSafeAreaUpdate;
  FillMenuWithAudioStreams(mnuVideoAudioStream);

  // the fps of the video can be known only now, not when the file was
  // loaded: the fps warning and the rounding of the timings waiting for it
  // (procFiles, they do nothing if they are not waiting)
  if MPV.Core.IsMediaLoaded and not Application.Terminated and not (csDestroying in ComponentState) then
    Application.QueueAsyncCall(@DoCheckRoundTimesOnLoad, 0);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVTimeChanged(ASender: TObject; AParam: Integer);
begin
  MPVDoTimeChanged(AParam);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVDoTimeChanged(const Time: Integer);
begin
  if not sbrSeek.MouseIsDown then
  begin
    if sbrSeek.Tag = TAG_CONTROL_NORMAL then
    begin
      sbrSeek.Position := Time;

      if lblMediaTime.Tag = TAG_CONTROL_UPDATE then
        lblMediaTime.Tag := TAG_CONTROL_NORMAL
      else
        lblMediaTime.Caption := GetTimeStr(Time + Workspace.VideoOffset);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVMouseWheelDown(Sender: TObject; Shift: TShiftState;
  MousePos: TPoint; var Handled: Boolean);
begin
  Handled := True;
  if ssCtrl in Shift then
    frmMain.actMediaVolumeDown.Execute
  else
    MPV.Core.PreviousFrame(MPVOptions.FrameStep);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MPVMouseWheelUp(Sender: TObject; Shift: TShiftState;
  MousePos: TPoint; var Handled: Boolean);
begin
  Handled := True;
  if ssCtrl in Shift then
    frmMain.actMediaVolumeUp.Execute
  else
    MPV.Core.NextFrame(MPVOptions.FrameStep);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoPlaybackTimer(Sender: TObject);
var
  CurrentPos: Integer;
  CurrentText: String;
begin
  (Sender as TTimer).Enabled := False;

  try
    // 1. OBTENER TIEMPO
    CurrentPos := MPV.Core.GetMediaPosInMs;

    // A. LÓGICA DE CONTROL (Loop / Auto-Pause)
    if (MPVOptions.EndTime > 0) and (CurrentPos >= MPVOptions.EndTime-1) then
    begin
      MPV.Core.Pause;
      MPV.Core.SetMediaPosInMs(MPVOptions.EndTime);
      // (the position before clearing EndTime: it was 0, the play cursor
      // jumped to the start for a moment)
      CurrentPos := MPVOptions.EndTime;
      MPVOptions.EndTime := 0;
    end;
    MPVCheckSelectionEnd(CurrentPos);

    // B. ACTUALIZAR WAVEFORM
    if (not WAVE.IsMouseDown) and WAVE.IsTimeLineEnabled then
      WAVE.SetPlayCursorMS(VideoToEntryMS(CurrentPos));

    // C. ACTUALIZAR SUBTÍTULOS Y OVERLAY
    if MPVOptions.SubtitleHandleByMPV then
    begin
      if actMediaAutoScroll.Checked then
        GetSubtitleIndexAtTime(CurrentPos + Workspace.VideoOffset);
    end
    else
    begin
      CurrentText := GetSubtitleTextAtTime(CurrentPos + Workspace.VideoOffset);
      //MPV.Core.ShowText(CurrentText, 3600000, '');
      // the size comes from osd-font-size (MPV.FontSize, scaled to the video
      // area), the same one mpv uses for its own subtitles
      MPV.Core.ShowOverlayText(CurrentText, '');
    end;

    // D. ACTUALIZAR GRID (VST)
    if SubtitleInfo.LastSubtitle.Selected <> SubtitleInfo.LastSubtitle.ShowIndex then
    begin
      SubtitleInfo.LastSubtitle.Selected := SubtitleInfo.LastSubtitle.ShowIndex;

      if actMediaAutoScroll.Checked then
        VSTSelectNode(VST, SubtitleInfo.LastSubtitle.Selected, True, True, True);
    end;
  finally
    (Sender as TTimer).Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

// While the seek bar is dragged the video follows the mouse (like QuickTime).
// A big jump (fast drag) seeks to the nearest keyframe, so a long video or a
// slow decoder doesn't fall behind the mouse; a small one (slow drag) seeks
// to the exact frame. The release does the exact seek (MPVSeekTo) to the
// frame where it ends.
// A new seek is only sent when mpv has finished the previous one (and at
// most one every SEEKDRAG_INTERVAL ms); meanwhile the last position asked
// waits and is sent then. Before, one was sent every 40 ms whatever mpv was
// doing: with a decoder slower than that (an older Mac, 4K/HEVC...) each seek
// cancelled the previous one before it showed a frame and the video didn't
// move until the mouse was released.

const
  SEEKDRAG_INTERVAL = 40;   // ms
  SEEKDRAG_EXACT    = 1000; // ms, a smaller jump seeks to the exact frame
  SEEKDRAG_MAXWAIT  = 1000; // ms, a seek that never ends doesn't stop the next

procedure TfrmMain.sbrSeekDragPreview(const APos: Integer; const AForce: Boolean = False);
begin
  if not MPV.Core.IsMediaLoaded then Exit;

  FSeekDragPending := APos;
  sbrSeekDragFlush(AForce);

  // also when the mouse stops: the pending one is sent when mpv is ready
  if (FSeekDragPending >= 0) and sbrSeek.MouseIsDown then
  begin
    if FSeekDragTimer = NIL then
    begin
      FSeekDragTimer := TTimer.Create(Self);
      FSeekDragTimer.Interval := SEEKDRAG_INTERVAL;
      FSeekDragTimer.OnTimer := @sbrSeekDragTimer;
    end;
    FSeekDragTimer.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.sbrSeekDragFlush(const AForce: Boolean = False);
var
  t: QWord;
  s: Double;
  fs: TFormatSettings;
  m: String;
  APos: Integer;
begin
  APos := FSeekDragPending;
  if (APos < 0) or not MPV.Core.IsMediaLoaded then Exit;
  if APos = FSeekDragPos then
  begin
    FSeekDragPending := -1;
    Exit;
  end;

  t := GetTickCount64;
  if not AForce then
  begin
    if (t - FSeekDragTick < SEEKDRAG_INTERVAL) then Exit;
    // the previous seek is still running (not for ever)
    if (t - FSeekDragTick < SEEKDRAG_MAXWAIT) and
      (MPV.Core.mpv_get_property_string_('seeking') = 'yes') then Exit;
  end;

  if (FSeekDragPos >= 0) and (Abs(APos - FSeekDragPos) <= SEEKDRAG_EXACT) then
    m := 'absolute+exact'
  else
    m := 'absolute+keyframes';

  FSeekDragTick    := t;
  FSeekDragPos     := APos;
  FSeekDragPending := -1;

  s := APos / 1000.0;
  if MPV.Core.SMPTEMode then
    s := s * 1.001; // like MPV.Core.SetMediaPosInMs

  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  MPV.Core.mpv_command_(['seek', FloatToStr(s, fs), m]);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.sbrSeekDragTimer(Sender: TObject);
begin
  if not sbrSeek.MouseIsDown or (FSeekDragPending < 0) then
  begin
    FSeekDragTimer.Enabled := False;
    Exit;
  end;
  sbrSeekDragFlush;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.sbrSeekMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  MPV.Core.ShowOverlayText('');

  if sbrSeek.MouseIsDown then
  begin
    FSeekDragPos := -1;
    FSeekDragPending := -1;
    sbrSeekDragPreview(sbrSeek.Position, True);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.sbrSeekMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  FSeekDragPos := -1;
  FSeekDragPending := -1;
  if FSeekDragTimer <> NIL then FSeekDragTimer.Enabled := False;
  MPVSeekTo(sbrSeek.Position);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.sbrSeekMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
var
  p: Integer;
begin
  if MPV.Core.IsMediaLoaded then
    with sbrSeek do
      if MouseIsDown then
      begin
        p := Range((X * Max) div Width, 0, Max);
        lblMediaTime.Caption := GetTimeStr(VideoToEntryMS(p));
        sbrSeekDragPreview(p);
      end
      else
      begin
        p := Range((X * Max) div Width, 0, sbrSeek.Max);
        //MPV.Core.ShowText(GetTimeStr(p));
        ShowCustomHint(GetTimeStr(VideoToEntryMS(p)));

        if MPV.Core.IsPaused and (ssCtrl in Shift) then
        begin
          sbrSeek.Tag := TAG_CONTROL_UPDATE;
          MPVSeekTo(p);
        end;
      end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.sbrSeekMouseLeave(Sender: TObject);
begin
  if sbrSeek.Tag = TAG_CONTROL_UPDATE then
  begin
    sbrSeek.Tag := TAG_CONTROL_NORMAL;
    MPVSeekTo(sbrSeek.Position);
  end;

  //MPV.Core.ShowText('');
  ShowCustomHint('');
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.sbrVolumeChange(Sender: TObject);
begin
  MPVOptions.Volume.Percent := Byte(sbrVolume.Position);
  MPV.Core.SetAudioVolume(MPVOptions.Volume.Percent);
  sbrVolume.Hint := IntToStr(MPVOptions.Volume.Percent) + '%';
end;

// -----------------------------------------------------------------------------

