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

unit procMPV;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Graphics, Dialogs, ActnList, procTypes, formMain,
  UWSubtitleAPI, UWSubtitleAPI.Formats, MPVPlayer, MPVPlayer.Core, UWSystem.TimeUtils;

procedure PrepareMPV;
procedure MPVUpdateMediaTitle(const AClear: Boolean = False);
function MPVMediaName: String;
function MPVMediaBaseName: String;
procedure UpdateMPVStartOptions(const AOldAdditionalOptions: TStringArray);
procedure UpdateMPVOptions;
procedure MPVPlaySelectionOnly;
procedure MPVCheckSelectionEnd(const ACurrentPos: Integer);
procedure MPVPlay(const PlayMode: TMediaPlayMode = mpmAll);
procedure MPVSeekTo(const AForward: Boolean; const MSecsToSeek: Integer); overload;
procedure MPVSeekTo(const Value: Integer; const Play: Boolean = False); overload;
procedure MPVAlterPlayRate(const Value: Boolean);
procedure MPVLoadSubtitleTempTrack;
procedure MPVReloadSubtitleTempTrack(const ASaveBefore: Boolean = False);
procedure MPVRemoveSubtitleTempTrack;
function MPVSaveSubtitleTempTrack: Boolean;
procedure MPVDeleteSubtitleTempTrack;
function PrepareSSAStyleString: AnsiString;
procedure MPVSetVideoFilters;
procedure MPVSetAudioFilters;
procedure MPVSetFilters;
procedure MPVSetVideoAspectRatio(const AValue: TMPVPlayerVideoAspectRatio);
procedure MPVCycleVideoAspectRatio;
procedure MPVSetSeekOffsetForFormat;
procedure MPVSetPanAndScan(const AValue: Boolean);
// Video > Safe area: the frames of the action safe and title safe areas
// over the video, from Workspace/MPVOptions.SafeArea (saNone...)
procedure MPVUpdateSafeArea(const AForce: Boolean = False);
// the same, a moment later: after a resize the size of the video in the
// window is not known yet
procedure MPVQueueSafeAreaUpdate;
// the areas, in percent of the width and height of the picture
procedure GetSafeAreaPercents(const AKind: Integer; out AAction, ATitle: Double);
// the ass-events of osd-overlay for a video of AVideoRect inside an OSD
// (also for tests)
function BuildSafeAreaASS(const AVideoRect: TRect; const AAction, ATitle: Double): String;
procedure MPVAutoCrop(const AValue: Boolean);
procedure MPVShowVideoInformation;
function MPVHasAudioTrack: Boolean;
// a video track that is not the cover of an audio file (False: an audio file)
function MPVHasPicture: Boolean;

// Video offset (Media > Video offset): the time of the first frame of the
// video. The entries, the timeline and the time shown are in entry time
// (video time + offset); mpv always plays video time
function EntryToVideoMS(const AEntryMS: Integer): Integer;
function VideoToEntryMS(const AVideoMS: Integer): Integer;
function MPVGetEntryPosInMs: Integer;
procedure MPVSeekToEntryTime(const AEntryMS: Integer; const AEndEntryMS: Integer = 0; const APlay: Boolean = False);
procedure MPVSetVideoOffset(const AValue: Integer);
procedure MPVApplySubtitleDelay;

// -----------------------------------------------------------------------------

implementation

uses procConfig, UWSystem.Encoding, UWSystem.SysUtils, MPVPlayer.Filters,
  procSubtitle, formCustomMessageDlg, procLocalize, procDialogs, procWorkspace,
  Process, Forms, Controls, LCLIntf, ExtCtrls, Math, Types;

var
  // "Play selection": its end (video time) until its last pass ends
  SelectionLoopEnd: Integer = 0;

var
  MediaTitle: String = ''; // title of an url (media-title of mpv/yt-dlp)

// -----------------------------------------------------------------------------

// mpv gives the file name of the url ("watch?v=...") as media-title when the
// title is not known yet, or if its ytdl hook didn't give one: not a title
function IsURLNameNotTitle(const ATitle: String): Boolean;
var
  s: String;
begin
  s := frmMain.MPV.Core.FileName;
  Result := ATitle.IsEmpty or (ATitle = s) or (ATitle = ExtractFileName(s)) or
    ATitle.StartsWith('http://') or ATitle.StartsWith('https://');
end;

// -----------------------------------------------------------------------------

// the title of the url, asked to yt-dlp (the same one mpv uses). Only when
// mpv didn't give it, it takes a few seconds
function GetURLTitleFromYTDLP(const AURL: String): String;
var
  Args: TStringArray;
  Output: String;
  OldCursor: TCursor;
  i: Integer;
  sl: TStringList;
begin
  Result := '';
  if not FileExists(procConfig.YTDLPFileName) then Exit;

  Args := Concat(YTDLPExtraArgs, ['--skip-download', '--no-playlist',
    '--no-warnings', '--print', 'title', AURL]);
  OldCursor := Screen.Cursor;
  Screen.Cursor := crHourGlass;
  try
    Output := '';
    if RunCommand(procConfig.YTDLPFileName, Args, Output, [poNoConsole], swoHide) then
    begin
      sl := TStringList.Create;
      try
        sl.Text := Output;
        for i := 0 to sl.Count-1 do
          if Trim(sl[i]) <> '' then
          begin
            Result := Trim(sl[i]);
            Break;
          end;
      finally
        sl.Free;
      end;
    end;
  finally
    Screen.Cursor := OldCursor;
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVUpdateMediaTitle(const AClear: Boolean = False);
begin
  MediaTitle := '';
  if not AClear and frmMain.MPV.Core.FileName.StartsWith('http') then
  begin
    MediaTitle := Trim(frmMain.MPV.Core.mpv_get_property_string_('media-title'));
    if IsURLNameNotTitle(MediaTitle) then MediaTitle := '';
  end;
end;

// -----------------------------------------------------------------------------

// the title of the media of an url: the one mpv gave when it was loaded, or
// mpv now (it may know it later), or yt-dlp. '' if it isn't an url or there's
// no title
function GetURLMediaTitle: String;
begin
  if (MediaTitle = '') and frmMain.MPV.Core.FileName.StartsWith('http') and
    frmMain.MPV.Core.IsMediaLoaded then
  begin
    MediaTitle := Trim(frmMain.MPV.Core.mpv_get_property_string_('media-title'));
    if IsURLNameNotTitle(MediaTitle) then
      MediaTitle := GetURLTitleFromYTDLP(frmMain.MPV.Core.FileName);
  end;
  Result := MediaTitle;
end;

// -----------------------------------------------------------------------------

function MPVMediaName: String;
begin
  // the url is not useful to show (e.g. watch?v=...), use its title
  if MediaTitle <> '' then
    Result := MediaTitle
  else
    Result := ExtractFileName(frmMain.MPV.Core.FileName);
end;

// -----------------------------------------------------------------------------

function MPVMediaBaseName: String;
var
  c: Char;
begin
  // to suggest file names (subtitle, screenshots...)
  if GetURLMediaTitle <> '' then
    Result := MediaTitle
  else if frmMain.MPV.Core.FileName.StartsWith('http') then
    // without a title: the name of the url ("watch?v=xyz"), valid as a file name
    Result := ExtractFileName(frmMain.MPV.Core.FileName)
  else
    Result := ChangeFileExt(ExtractFileName(frmMain.MPV.Core.FileName), '');
  for c in '\/:*?"<>|' do
    Result := StringReplace(Result, c, '_', [rfReplaceAll]);
  Result := Trim(Result);
end;

// -----------------------------------------------------------------------------

procedure SetMPVStartOptions;
var
  i: Integer;
begin
  with frmMain.MPV.Core do
  begin
    with MPVOptions do
    begin
      AddOption('osd-color=' + TextColor);
      AddOption('sub-color=' + TextColor);
      AddOption('osd-border-color=' + TextBorderColor);
      AddOption('sub-border-color=' + TextBorderColor);
      if UseTextShadowColor then
      begin
        AddOption('osd-shadow-color=' + TextShadowColor);
        AddOption('sub-shadow-color=' + TextShadowColor);
        AddOption('osd-shadow-offset=' + IntToStr(TextShadowOffset));
        AddOption('sub-shadow-offset=' + IntToStr(TextShadowOffset));
      end;
      if UseTextBackgroundColor then
      begin
        AddOption('osd-back-color=' + TextBackgroundColor);
        AddOption('sub-back-color=' + TextBackgroundColor);
      end;
      AddOption('osd-align-x=center');
      AddOption('osd-align-y=' + TextPosition);
      AddOption('osd-font-size=' + IntToStr(TextSize));
      AddOption('sub-font-size=' + IntToStr(TextSize));
      if TextFont <> '' then
      begin
        AddOption('osd-font=' + TextFont);
        AddOption('sub-font=' + TextFont);
      end;
      AddOption('osd-scale-by-window=yes');
      AddOption('sub-scale-by-window=yes');
      AddOption('sub-scale-with-window=yes');
      AddOption('volume=' + IntToStr(Volume.Percent));
      AddOption('mute=' + SysUtils.BoolToStr(Volume.Mute, 'yes', 'no'));

      //AddOption('log-file='+LogMPVFileName);

      // Deno for the ytdl_hook (YouTube needs a JavaScript runtime) and the
      // browser cookies (videos that need a signed in session)
      if YTDLPRawOptions <> '' then
        AddOption('ytdl-raw-options=' + YTDLPRawOptions)
      else
        RemoveOption('ytdl-raw-options=');

      // Additional mpv options
      if Length(AdditionalOptions) > 0 then
        for i := 0 to High(AdditionalOptions) do
          AddOption(AdditionalOptions[i]);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure PrepareMPV;
begin
  with frmMain.MPV do
  begin
    Core.YTDLPFileName := procConfig.YTDLPFileName;
    Core.LogLevel := llNo;
    Core.AutoStartPlayback := False;
    FontSize := MPVOptions.TextSize;
    //SMPTEMode := Workspace.SMPTE;
  end;
  SetMPVStartOptions;
end;

// -----------------------------------------------------------------------------

procedure UpdateMPVStartOptions(const AOldAdditionalOptions: TStringArray);
var
  i: Integer;
begin
  // start options are only applied by mpv when it is initialized (on video
  // load), they were filled once at startup so changes made in Settings
  // (e.g. additional options) needed a restart. Rebuild them here, removing
  // the previous ones first (optional and user ones may have been removed).
  with frmMain.MPV.Core do
  begin
    for i := 0 to High(AOldAdditionalOptions) do
      RemoveOption(AOldAdditionalOptions[i]);

    RemoveOption('osd-shadow-color=');
    RemoveOption('sub-shadow-color=');
    RemoveOption('osd-shadow-offset=');
    RemoveOption('sub-shadow-offset=');
    RemoveOption('osd-back-color=');
    RemoveOption('sub-back-color=');
  end;
  SetMPVStartOptions;
end;

// -----------------------------------------------------------------------------

procedure UpdateMPVOptions;
begin
  with frmMain, MPVOptions do
  begin
    // the player sets osd/sub-font-size itself on every resize and video
    // reconfig (scaled to the video area), from its FontSize property. Setting
    // the mpv options directly was overwritten with its default size (55) at
    // the next resize, the text looked huge until Settings was closed.
    MPV.FontSize := TextSize;
    // the font: the overlay text uses osd-font, the subtitle track sub-font
    // ('sans-serif' is the default of mpv, to undo a font set before)
    MPV.Core.mpv_set_option_string_('osd-font=' + iff(TextFont <> '', TextFont, 'sans-serif'));
    MPV.Core.mpv_set_option_string_('sub-font=' + iff(TextFont <> '', TextFont, 'sans-serif'));
    MPV.Core.mpv_set_option_string_('osd-color=' + TextColor);
    MPV.Core.mpv_set_option_string_('sub-color=' + TextColor);
    MPV.Core.mpv_set_option_string_('osd-border-color=' + TextBorderColor);
    MPV.Core.mpv_set_option_string_('sub-border-color=' + TextBorderColor);

    if UseTextShadowColor then
    begin
      MPV.Core.mpv_set_option_string_('osd-shadow-color=' + TextShadowColor);
      MPV.Core.mpv_set_option_string_('sub-shadow-color=' + TextShadowColor);
      MPV.Core.mpv_set_option_string_('osd-shadow-offset=' + IntToStr(TextShadowOffset));
      MPV.Core.mpv_set_option_string_('sub-shadow-offset=' + IntToStr(TextShadowOffset));
    end;

    if UseTextBackgroundColor then
    begin
      MPV.Core.mpv_set_option_string_('osd-back-color=' + TextBackgroundColor);
      MPV.Core.mpv_set_option_string_('sub-back-color=' + TextBackgroundColor);
    end
    else
    begin
      MPV.Core.mpv_set_option_string_('osd-back-color=#00000000');
      MPV.Core.mpv_set_option_string_('sub-back-color=#00000000');
    end;
    // the subtitle overlay is only sent when its text changes: send it again
    // with the new style (also when paused, the playback timer keeps running)
    MPV.Core.InvalidateOverlayText;
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVPlaySelectionOnly;
begin
  with frmMain do
    if WAVE.IsTimeLineEnabled and (not WAVE.SelectionIsEmpty) then
    begin
      SelectionLoopEnd := EntryToVideoMS(WAVE.Selection.FinalTime);
      MPV.Core.Loop(EntryToVideoMS(WAVE.Selection.InitialTime), SelectionLoopEnd, WAVEOptions.LoopCount - 1);
    end;
end;

// -----------------------------------------------------------------------------

// the passes left of the A-B loop. Since mpv 0.39 the option ab-loop-count
// keeps the value it was given and the count is the property
// remaining-ab-loops: reading ab-loop-count, with 2 or more passes it was
// never 0 and the selection didn't stop at its end (#511). With an older
// libmpv (without remaining-ab-loops) the option itself is decremented
function MPVRemainingABLoops: String;
begin
  with frmMain do
  begin
    Result := MPV.Core.mpv_get_property_string_('remaining-ab-loops');
    if Result = '' then
      Result := MPV.Core.mpv_get_property_string_('ab-loop-count');
  end;
end;

// -----------------------------------------------------------------------------

// called by the playback timer: after the last pass of "Play selection" mpv
// ignores the A-B points (no passes left then) and kept playing after
// the end of the selection, to the end of the video
procedure MPVCheckSelectionEnd(const ACurrentPos: Integer);
begin
  if (SelectionLoopEnd <= 0) then Exit;

  with frmMain do
    if (Workspace.MediaPlayMode <> mpmSelection) then
      SelectionLoopEnd := 0
    else if (ACurrentPos >= SelectionLoopEnd-1) and
      (MPVRemainingABLoops = '0') then
    begin
      MPV.Core.Pause;
      MPV.Core.SetMediaPosInMs(SelectionLoopEnd);
      SelectionLoopEnd := 0;
    end;
end;

// -----------------------------------------------------------------------------

procedure MPVPlayFromSelection(const Value: Integer = 0; const FromInitialTime: Boolean = True);
begin
  with frmMain do
    if WAVE.IsTimeLineEnabled and (not WAVE.SelectionIsEmpty) then
      if FromInitialTime then
        MPVSeekTo(EntryToVideoMS(WAVE.Selection.InitialTime + Value), True)
      else
        MPVSeekTo(EntryToVideoMS(WAVE.Selection.FinalTime + Value), True);
end;

// -----------------------------------------------------------------------------

procedure MPVPlay(const PlayMode: TMediaPlayMode = mpmAll);
begin
  Workspace.MediaPlayMode := PlayMode;

  with frmMain do
  begin
    case PlayMode of
      mpmSelection       : MPVPlaySelectionOnly;
      mpmFromSelection   : MPVPlayFromSelection;
      mpmBeforeSelection : MPVPlayFromSelection(-500);
      mpmAfterSelection  : MPVPlayFromSelection(+500, False);
    else
      MPV.Core.Resume;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVSeekTo(const AForward: Boolean; const MSecsToSeek: Integer);
var
  ct, mt, tt: Integer;
begin
  with frmMain do
  begin
    ct := MPV.Core.GetMediaPosInMs;
    tt := MPV.Core.GetMediaLenInMs;

    if AForward then
      mt := ct + MSecsToSeek
    else
      mt := ct - MSecsToSeek;

    if mt < 0 then
      mt := 0
    else if mt > tt then
      mt := tt;

    MPVSeekTo(mt);
  end;
end;

// -----------------------------------------------------------------------------

function EntryToVideoMS(const AEntryMS: Integer): Integer;
begin
  Result := AEntryMS - Workspace.VideoOffset;
  if Result < 0 then Result := 0;
end;

// -----------------------------------------------------------------------------

function VideoToEntryMS(const AVideoMS: Integer): Integer;
begin
  Result := AVideoMS + Workspace.VideoOffset;
end;

// -----------------------------------------------------------------------------

function MPVGetEntryPosInMs: Integer;
begin
  Result := VideoToEntryMS(frmMain.MPV.Core.GetMediaPosInMs);
end;

// -----------------------------------------------------------------------------

// seeks the video to an entry time (and pauses at AEndEntryMS if > 0)
procedure MPVSeekToEntryTime(const AEntryMS: Integer; const AEndEntryMS: Integer = 0; const APlay: Boolean = False);
begin
  with frmMain do
  begin
    MPV.Core.SetMediaPosInMs(EntryToVideoMS(AEntryMS));
    // EndTime is compared with the player position: video time
    if AEndEntryMS > 0 then
      MPVOptions.EndTime := EntryToVideoMS(AEndEntryMS)
    else
      MPVOptions.EndTime := 0;

    if APlay and not MPV.Core.IsPlaying then
      MPV.Core.Resume(True);
  end;
end;

// -----------------------------------------------------------------------------

// mpv draws the subtitle track at entry time - offset
procedure MPVApplySubtitleDelay;
var
  fs: TFormatSettings;
begin
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  with frmMain do
    if MPV.Core.Initialized then
      MPV.Core.mpv_set_option_string_('sub-delay=' + FormatFloat('0.000', -Workspace.VideoOffset / 1000, fs));
end;

// -----------------------------------------------------------------------------

procedure MPVSetVideoOffset(const AValue: Integer);
begin
  if AValue = Workspace.VideoOffset then Exit;

  Workspace.VideoOffset := AValue;
  MPVApplySubtitleDelay;
  with frmMain do
  begin
    // the timeline is in entry time: its scene changes are moved too
    WAVE.OffsetMs := AValue;
    if MPV.Core.Initialized then
    begin
      lblMediaTime.Caption := GetTimeStr(MPVGetEntryPosInMs);
      if WAVE.IsTimeLineEnabled then
        WAVE.SetPlayCursorMS(MPVGetEntryPosInMs);
    end;
  end;
  UpdateVideoLengthString;
end;

// -----------------------------------------------------------------------------

procedure MPVSeekTo(const Value: Integer; const Play: Boolean = False);
begin
  with frmMain do
  begin
    MPVOptions.EndTime := 0;
    MPV.Core.SetMediaPosInMs(Value);
    if Play then MPV.Core.Resume(True);
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVAlterPlayRate(const Value: Boolean);
begin
  with frmMain do
    if Value then
      MPV.Core.SetPlaybackRate(AppOptions.DefChangePlayRate)
    else
      MPV.Core.SetPlaybackRate(100);
end;

// -----------------------------------------------------------------------------

procedure MPVLoadSubtitleTempTrack;
begin
  frmMain.MPV.Core.LoadTrack(ttSubtitle, MPVTempSubFileName);
  MPVApplySubtitleDelay;
end;

// -----------------------------------------------------------------------------

procedure MPVReloadSubtitleTempTrack(const ASaveBefore: Boolean = False);
begin
  if ASaveBefore then MPVSaveSubtitleTempTrack;
  frmMain.MPV.Core.ReloadTrack(ttSubtitle);
end;

// -----------------------------------------------------------------------------

procedure MPVRemoveSubtitleTempTrack;
begin
  frmMain.MPV.Core.RemoveTrack(ttSubtitle);
end;

// -----------------------------------------------------------------------------

function MPVSaveSubtitleTempTrack: Boolean;
var
  AFPS : TFPSInfo;
  OldTimeBase : TSubtitleTimeBase;
  OldStyle    : AnsiString;
begin
  AFPS := Workspace.FPS.OutputFPS;

  // mpv plays media time and the stored times are already media times (the
  // same ones the overlay compares with the player position), so they are
  // written without the SMPTE x1.001 conversion. Before, any frames mode with
  // a non integer FPS forced it (~3.6 s late per hour) and TimeBase stayed
  // changed for the rest of the program.
  OldTimeBase := Subtitles.TimeBase;
  Subtitles.TimeBase := stbMedia;

  // the style is built from the current mpv options when writing, so the
  // track never depends on the call order (before, it used the stored ASS
  // style until UpdateMPVOptions ran, huge text until Settings was closed)
  OldStyle := Subtitles.FormatProperties^.SSA.DefaultStyleSettings;
  Subtitles.FormatProperties^.SSA.DefaultStyleSettings := PrepareSSAStyleString;

  Subtitles.Tag := 1;
  try
    // same text the overlay shows (text or translation)
    Result := Subtitles.SaveToFile(MPVTempSubFileName, AFPS, TEncoding.UTF8, sfAdvancedSubStationAlpha, MPVOptions.SubtitleToShow);
  finally
    Subtitles.Tag := 0;
    Subtitles.TimeBase := OldTimeBase;
    Subtitles.FormatProperties^.SSA.DefaultStyleSettings := OldStyle;
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVDeleteSubtitleTempTrack;
begin
  if FileExists(MPVTempSubFileName) then DeleteFile(MPVTempSubFileName);
end;

// -----------------------------------------------------------------------------

function PrepareSSAStyleString: AnsiString;

  function CorrectColorFormat(const AColor: String): String;
  begin
    Result := Format('&H00%s%s%s', [Copy(AColor, 6, 2), Copy(AColor, 4, 2), Copy(AColor, 2, 2)]);
  end;

var
  FontName: String;
begin
  // a comma would split the fields of the style
  FontName := StringReplace(MPVOptions.TextFont, ',', ' ', [rfReplaceAll]);
  if FontName = '' then FontName := 'Arial';

  with MPVOptions do
    Result := Format('Default,%s,%d,%s,%s,%s,%s,0,0,0,0,100,100,0,0,%d,1,1,2,10,10,10,1', [FontName, TextSize, CorrectColorFormat(TextColor), CorrectColorFormat(TextColor), CorrectColorFormat(TextBorderColor), CorrectColorFormat(TextBorderColor), iff(MPVOptions.UseTextBackgroundColor, 3, 1)]);
end;

// -----------------------------------------------------------------------------

procedure MPVSetVideoFilters;
var
  AVideoFilters: TMPVPlayerVideoFilters;
begin
  AVideoFilters := [];

  with frmMain do
  begin
    if actVideoFilterHFlip.Checked then Include(AVideoFilters, vfHFlip);
    if actVideoFilterVFlip.Checked then Include(AVideoFilters, vfVFlip);
    if actVideoFilterSharpen.Checked then Include(AVideoFilters, vfSharpen);
    if actVideoFilterBlur.Checked then Include(AVideoFilters, vfBlur);
    if actVideoFilterEdgeEnhance.Checked then Include(AVideoFilters, vfEdgeEnhance);
    if actVideoFilterEmboss.Checked then Include(AVideoFilters, vfEmboss);
    if actVideoFilterNegative.Checked then Include(AVideoFilters, vfNegative);
    if actVideoFilterVintage.Checked then Include(AVideoFilters, vfVintage);
    if actVideoFilterDeinterlace.Checked then Include(AVideoFilters, vfDeinterlace);

    MPV.Core.SetVideoFilters(AVideoFilters);
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVSetAudioFilters;
var
  AAudioFilters: TMPVPlayerAudioFilters;
begin
  AAudioFilters := [];

  with frmMain do
  begin
    if actAudioFilterDialoguEnhance.Checked then Include(AAudioFilters, afDialoguEnhance);
    if actAudioFilterSurround.Checked then Include(AAudioFilters, afSurround);
    if actAudioFilterSpeechNormalizer.Checked then Include(AAudioFilters, afSpeechNormalizer);

    MPV.Core.SetAudioFilters(AAudioFilters);

    // Media > Audio channel: the left or the right channel in both speakers
    // (by position, so it also works with tracks without a channel layout)
    if actAudioChannelLeft.Checked then
      MPV.Core.SetAudioFilterEntry('channel', 'lavfi=[pan=stereo|c0=c0|c1=c0]')
    else if actAudioChannelRight.Checked then
      MPV.Core.SetAudioFilterEntry('channel', 'lavfi=[pan=stereo|c0=c1|c1=c1]')
    else
      MPV.Core.SetAudioFilterEntry('channel', '');
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVSetFilters;
begin
  MPVSetVideoFilters;
  MPVSetAudioFilters;
end;

// -----------------------------------------------------------------------------

function VARtoAction(const AValue: TMPVPlayerVideoAspectRatio): TAction;
begin
  with frmMain do
  begin
    case AValue of
      ar4_3   : Result := actVAR43;
      ar16_9  : Result := actVAR169;
      ar185_1 : Result := actVAR1851;
      ar235_1 : Result := actVAR2351;
      ar166_1 : Result := actVAR1661;
      ar175_1 : Result := actVAR1751;
      ar239_1 : Result := actVAR2391;
    else
      Result := actVARDefault;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure UncheckVARActions;
begin
  with frmMain do
  begin
    actVARDefault.Checked := False;
    actVAR43.Checked := False;
    actVAR169.Checked := False;
    actVAR1851.Checked := False;
    actVAR2351.Checked := False;
    actVAR1661.Checked := False;
    actVAR1751.Checked := False;
    actVAR2391.Checked := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVSetVideoAspectRatio(const AValue: TMPVPlayerVideoAspectRatio);
begin
  with frmMain do
  begin
    UncheckVARActions;
    MPV.SetVideoAspectRatio(AValue);
    VARtoAction(MPV.AspectRatio).Checked := True;
  end;
end;

// -----------------------------------------------------------------------------

// MPEG program and transport streams (.dat of a VCD, .mpg, .vob, .ts, .m2ts...)
// and the bare MPEG video streams: the demuxer seeks by bytes and lands after
// the target, on the next keyframe, so the exact seek (hr-seek) of a frame
// step had nothing to decode before it and the picture only changed every
// GOP (12 or 13 frames; tester list of 29/12). Seeking 1 s earlier is enough
// for their GOPs. The other formats seek to the keyframe before the target
// and keep it at 0 (each step decodes less)
procedure MPVSetSeekOffsetForFormat;
var
  Fmt: String;
begin
  with frmMain.MPV.Core do
    if Initialized then
    begin
      Fmt := LowerCase(mpv_get_property_string_('file-format'));
      if (Fmt = 'mpeg') or (Fmt = 'mpegts') or (Fmt = 'mpegtsraw') or (Fmt = 'mpegvideo') or
        (Fmt = 'h264') or (Fmt = 'hevc') or (Fmt = 'vc1') or (Fmt = 'cavsvideo') or (Fmt = 'm4v') then
        mpv_set_property_string_('hr-seek-demuxer-offset', '1')
      else
        mpv_set_property_string_('hr-seek-demuxer-offset', '0');
    end;
end;

// -----------------------------------------------------------------------------

procedure MPVCycleVideoAspectRatio;
begin
  with frmMain do
  begin
    UncheckVARActions;
    VARtoAction(MPV.CycleVideoAspectRatio).Checked := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure MPVSetPanAndScan(const AValue: Boolean);
begin
  with frmMain do
  begin
    actPanAndScan.Checked := AValue;
    MPV.Core.mpv_set_option_string_('panscan=' + IntToStr(iff(AValue, 1, 0)));
  end;
end;

// -----------------------------------------------------------------------------

// Media > Aspect ratio > Auto-crop: crops the black bars detected in the
// current frame (the image is centered by mpv). The timeline thumbnails are
// made again with the same crop (the cropped ones are cached apart, so going
// back to the full frame doesn't call ffmpeg again). A thread cancelled by the
// toggle can't load its thumbnail anymore (DoThumbnailReady checks the
// Sender) nor leave a cut .bmp (temporary name per thread).
procedure MPVAutoCrop(const AValue: Boolean);
var
  R: TRect;
begin
  with frmMain do
  begin
    if not MPV.Core.IsMediaLoaded then Exit;

    if AValue then
    begin
      case MPV.Core.DetectVideoCrop(R) of
        cdOk:
          begin
            MPV.Core.SetVideoCrop(R);
            SetStatusBarText(Format(lngAutoCropApplied, [R.Width, R.Height]));
          end;
        cdNoBars:
          begin
            ShowMessageDialog(lngAutoCropNoBars);
            Exit;
          end;
      else
        ShowMessageDialog(lngAutoCropNoImage);
        Exit;
      end;
    end
    else
    begin
      MPV.Core.SetVideoCrop(Rect(0, 0, 0, 0));
      SetStatusBarText('');
    end;

    actVARAutoCrop.Checked := (not MPV.Core.VideoCrop.IsEmpty);

    // the Key of GenerateThumbnails includes the crop: it frees the loaded
    // ones and makes them again (from the cache if they were made before)
    if WAVE.DrawThumbnail then
      GenerateThumbnails;
  end;
end;

// -----------------------------------------------------------------------------

type
  // "Open containing folder" of Media > Information
  TMediaInfoFolder = class
    procedure OpenFolderClick(Sender: TObject);
  end;

procedure TMediaInfoFolder.OpenFolderClick(Sender: TObject);
begin
  OpenDocument(ExtractFileDir(frmMain.MPV.Core.FileName));
end;

procedure MPVShowVideoInformation;
var
  s: String;
  i, tl, tas, tvs, tss: Integer;
  IsLocal: Boolean;
  Folder: TMediaInfoFolder;
begin
  with frmMain do
    if MPV.Core.IsMediaLoaded then
    begin
      tl  := Length(MPV.Core.TrackList);
      tas := 0;
      tvs := 0;
      tss := 0;
      if tl > 0 then
      begin
        for i := 0 to tl-1 do
        begin
          if MPV.Core.TrackList[i].Kind = ttAudio then
            Inc(tas)
          else if MPV.Core.TrackList[i].Kind = ttVideo then
            Inc(tvs)
          else if MPV.Core.TrackList[i].Kind = ttSubtitle then
            Inc(tss);
        end;
      end;

      with TfrmCustomMessageDlg.Create(NIL) do
      try
        lblMessage.Font.Style := [];
        lblMessage.Alignment := taLeftJustify;

        s := Format(
               lngviFile + LineEnding +
               lngviDuration + LineEnding +
               lngviFPS + LineEnding +
               lngviResolution + LineEnding +
               lngviVideoTracks + LineEnding +
               lngviAudioTracks + LineEnding +
               lngviSubtitleTracks,
               [MPVMediaName,
               GetTimeStr(MPV.Core.GetMediaLenInMs), MPV.Core.GetVideoTotalFrames,
               SingleToStr(MPV.Core.GetVideoFPS, FormatSettings),
               MPV.Core.GetVideoWidth, MPV.Core.GetVideoHeight,
               tvs,
               tas,
               tss
               ]);

        // where the file is (the name alone didn't say which copy was open),
        // and a link to open its folder
        IsLocal := FileExists(MPV.Core.FileName); // not an URL
        if IsLocal then
        begin
          i := Pos(LineEnding, s); // after "File:"
          if i > 0 then
            Insert(Format(lngviFolder, [ExtractFileDir(MPV.Core.FileName)]) + LineEnding, s, i + Length(LineEnding));
        end;

        Folder := TMediaInfoFolder.Create;
        try
          if IsLocal then
            Execute(s, '', imInformation, True, True, lngOpenContainingFolder, @Folder.OpenFolderClick)
          else
            Execute(s, '', imInformation);
        finally
          Folder.Free;
        end;
      finally
        Free;
      end;
    end;
end;

// -----------------------------------------------------------------------------

// the cover of an audio file is a video track for mpv ("albumart"): the
// aspect ratio, the safe area, the video filters, screenshots and the shot
// change detection don't apply to it. True when it can't be known (mpv not
// ready), as MPVHasAudioTrack
function MPVHasPicture: Boolean;
var
  i, n: Integer;
begin
  Result := True;
  with frmMain do
  begin
    if not MPV.Core.IsMediaLoaded then Exit;
    n := MPV.Core.mpv_get_property_int64('track-list/count');
    if n <= 0 then Exit;
    for i := 0 to n-1 do
      if (MPV.Core.mpv_get_property_string_(Format('track-list/%d/type', [i])) = 'video') and
        not MPV.Core.mpv_get_property_boolean(Format('track-list/%d/albumart', [i])) then
        Exit;
  end;
  Result := False;
end;

// -----------------------------------------------------------------------------

function MPVHasAudioTrack: Boolean;
var
  i: Integer;
begin
  // the cached track list is filled on the audio/video reconfig events, that
  // can arrive after the file is loaded: read it again from mpv here.
  // An empty list means "don't know" (mpv not ready), never block in that case.
  Result := True;
  with frmMain do
  begin
    if not MPV.Core.IsMediaLoaded then Exit;
    MPV.Core.GetTracks;
    if Length(MPV.Core.TrackList) = 0 then Exit;

    for i := 0 to Length(MPV.Core.TrackList)-1 do
      if MPV.Core.TrackList[i].Kind = ttAudio then Exit;
  end;
  Result := False;
end;

// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------

{ Safe area }

// -----------------------------------------------------------------------------

type
  TSafeAreaTimer = class
    Timer: TTimer;
    procedure DoTimer(Sender: TObject);
  end;

var
  SafeAreaTimer : TSafeAreaTimer = NIL;
  SafeAreaLast  : String = ''; // the overlay sent, '' = none

const
  SafeAreaOverlayID = '2'; // 1 is the text of the subtitles (ShowOverlayText)

// -----------------------------------------------------------------------------

procedure GetSafeAreaPercents(const AKind: Integer; out AAction, ATitle: Double);
begin
  case AKind of
    saClassic: // the traditional ones of 4:3 television
      begin
        AAction := 90;
        ATitle  := 80;
      end;
  else // saEBU: EBU R 95, for 16:9 (also in SMPTE ST 2046-1)
    AAction := 93;
    ATitle  := 90;
  end;
end;

// -----------------------------------------------------------------------------

function BuildSafeAreaASS(const AVideoRect: TRect; const AAction, ATitle: Double): String;
var
  t: Integer;

  // a frame of thickness t, as four bars: drawings of ass with \p1
  function Frame(const APercent: Double; const AColor: String): String;
  var
    mx, my, x1, y1, x2, y2: Integer;

    function Bar(const a, b, c, d: Integer): String;
    begin
      Result := Format('m %d %d l %d %d %d %d %d %d ', [a, b, c, b, c, d, a, d]);
    end;

  begin
    mx := Round(AVideoRect.Width * (100 - APercent) / 200);
    my := Round(AVideoRect.Height * (100 - APercent) / 200);
    x1 := AVideoRect.Left + mx;
    y1 := AVideoRect.Top + my;
    x2 := AVideoRect.Right - mx;
    y2 := AVideoRect.Bottom - my;
    Result := '{\an7\pos(0,0)\bord0\shad0\1c&H' + AColor + '&\1a&H50&\p1}' +
      Bar(x1, y1, x2, y1+t) + Bar(x1, y2-t, x2, y2) +
      Bar(x1, y1+t, x1+t, y2-t) + Bar(x2-t, y1+t, x2, y2-t) + '{\p0}';
  end;

begin
  Result := '';
  if (AVideoRect.Width < 16) or (AVideoRect.Height < 16) then Exit;
  // 1 px in a small window, 2 in a big one
  t := Max(1, Round(AVideoRect.Height / 540));
  // one event per line: the action safe area in yellow, the title safe in white
  Result := Frame(AAction, '00FFFF') + #10 + Frame(ATitle, 'FFFFFF');
end;

// -----------------------------------------------------------------------------

procedure MPVUpdateSafeArea(const AForce: Boolean = False);
var
  w, h, ml, mt, mr, mb: Int64;
  AAction, ATitle: Double;
  s: String;
begin
  with frmMain do
  begin
    if not MPV.Core.Initialized then
    begin
      SafeAreaLast := '';
      Exit;
    end;
    s := '';
    if (MPVOptions.SafeArea <> saNone) and MPV.Core.IsMediaLoaded and MPV.Core.HasVideoTrack then
    begin
      // the size of the window and the margins around the picture
      // (letterbox, pillarbox), in the pixels of the OSD
      w  := MPV.Core.mpv_get_property_int64('osd-dimensions/w');
      h  := MPV.Core.mpv_get_property_int64('osd-dimensions/h');
      ml := MPV.Core.mpv_get_property_int64('osd-dimensions/ml');
      mt := MPV.Core.mpv_get_property_int64('osd-dimensions/mt');
      mr := MPV.Core.mpv_get_property_int64('osd-dimensions/mr');
      mb := MPV.Core.mpv_get_property_int64('osd-dimensions/mb');
      if (w > 0) and (h > 0) then
      begin
        GetSafeAreaPercents(MPVOptions.SafeArea, AAction, ATitle);
        s := BuildSafeAreaASS(Rect(ml, mt, w - mr, h - mb), AAction, ATitle);
        if s <> '' then
          s := Format('%d,%d', [w, h]) + #0 + s;
      end;
    end;
    if (s = SafeAreaLast) and not AForce then Exit;
    SafeAreaLast := s;
    if s = '' then
      MPV.Core.mpv_command_(['osd-overlay', SafeAreaOverlayID, 'none', ''])
    else
      // under the text of the subtitles (z -1), in the pixels of the OSD
      MPV.Core.mpv_command_(['osd-overlay', SafeAreaOverlayID, 'ass-events',
        Copy(s, Pos(#0, s)+1, MaxInt), IntToStr(w), IntToStr(h), '-1']);
  end;
end;

// -----------------------------------------------------------------------------

procedure TSafeAreaTimer.DoTimer(Sender: TObject);
begin
  Timer.Enabled := False;
  if not Application.Terminated then MPVUpdateSafeArea;
end;

// -----------------------------------------------------------------------------

procedure MPVQueueSafeAreaUpdate;
begin
  if (MPVOptions.SafeArea = saNone) and (SafeAreaLast = '') then Exit;
  if SafeAreaTimer = NIL then
  begin
    SafeAreaTimer := TSafeAreaTimer.Create;
    SafeAreaTimer.Timer := TTimer.Create(NIL);
    SafeAreaTimer.Timer.Enabled := False;
    SafeAreaTimer.Timer.Interval := 150;
    SafeAreaTimer.Timer.OnTimer := @SafeAreaTimer.DoTimer;
  end;
  // again from the last call: a drag of the splitter is many resizes
  SafeAreaTimer.Timer.Enabled := False;
  SafeAreaTimer.Timer.Enabled := True;
end;

// -----------------------------------------------------------------------------

finalization
  if SafeAreaTimer <> NIL then
  begin
    SafeAreaTimer.Timer.Free;
    SafeAreaTimer.Free;
  end;

end.
