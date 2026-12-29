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

unit procSubtitle;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, StdCtrls, SysUtils, Graphics, LazUTF8, procTypes, laz.VirtualTrees,
  UWSubtitleAPI, UWMemo, UWTimeEdit, UWSystem.TimeUtils, Types;

type
  TPushWordMode = (pwmUp, pwmDown, pwmToPrevious, pwmToNext);

procedure CopyToClipboard(const ACut: Boolean = False);
procedure PasteFromClipboard;
procedure CopyCurrentVideoPosToClipboard;

function InsertSubtitle(const Index: Integer; const Item: TUWSubtitleItem; const AutoIncrementUndo: Boolean = True; const AUpdate: Boolean = True; const ExtraInfo: Pointer = NIL): Integer; overload;
function InsertSubtitle(const Index: Integer; const InitialTime, FinalTime: Integer; const Text, Translation: String; const AutoIncrementUndo: Boolean = True; const AUpdate: Boolean = True): Integer; overload;
procedure DeleteSubtitle(const Index: Integer; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True);
function DeleteLineFromText(const Index, ALine: Integer): String;
procedure PushFirstLineToPreviousEntry(const Index: Integer);
procedure PushLastLineToNextEntry(const Index: Integer);
procedure PullLastLineFromPreviousEntry(const Index: Integer);
procedure PullFirstLineFromNextEntry(const Index: Integer);
procedure PushWord(const Index: Integer; const ALine: Integer; const AMode: TPushWordMode);
procedure MergeWithNext(const Index: Integer; const APrevious: Boolean = False);
procedure ClearSubtitles(const AutoIncrementUndo: Boolean = True);
function SetEndCueOneFrame(const AFinalTime: Integer; const ASubtract: Boolean = False): Integer;

function CalcNewSubtitleFinalTime(const Index: Integer; const AInitialTime: Integer): Integer;

procedure SubtitleChanged(const AText, ATranslation: Boolean);
procedure SubtitleChangedReset(const ASubtitleMode: TSubtitleMode); overload;
procedure SubtitleChangedReset; overload;
function SnapTimeToFrame(const ATime: Integer): Integer;
procedure SnapSubtitleTimesToFrames(const AFrom, ATo: Integer);
procedure SetSubtitleTimes(const Index: Integer; const AInitialTime, AFinalTime: Integer; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True);
procedure SetSubtitleTime(const Index: Integer; const Time: Integer; const Tag: Integer; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True);
function SetSubtitleTimePushingNeighbour(const Index: Integer; const Time: Integer; const Tag: Integer): Integer;
procedure SetSubtitleText(const Index: Integer; const Text: String; const SubtitleMode: TSubtitleMode = smText; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True; const Resent: Boolean = True);
procedure SetSubtitleTexts(const Index: Integer; const Text: String; const Translation: String; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True; const Resent: Boolean = True);
procedure SetSubtitleValues(const Index: Integer; const AInitialTime, AFinalTime: Integer; const Text: String; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True; const SubtitleMode: TSubtitleMode = smText);

function GetCorrectTime(const ATime: Integer; AIsFrames: Boolean): Integer;
function GetCorrectPause(const AIndex: Integer): Integer;
function GetTimeStr(const Time: Integer; const Trim: Boolean = False; const TimecodeMode: TTimecodeMode = tcDF): String;
function GetInitialTimeStr(const Index: Integer; const Trim: Boolean = False): String;
function GetFinalTimeStr(const Index: Integer; const Trim: Boolean = False): String;
function GetDurationTimeStr(const Index: Integer; const Trim: Boolean = False; const TimecodeMode: TTimecodeMode = tcNDF): String;
function GetSignedDuration(const Index: Integer): Integer;
function GetPauseTimeStr(const Index: Integer; const Trim: Boolean = False): String;
function GetSubtitleText(const Index: Integer; const SubtitleMode: TSubtitleMode = smText): String;

function GetMaxLinesOf(Text: String; const Separator: String = sLineBreak): Integer;
function GetLengthForEachLine(Text: String; const Separator: String = sLineBreak; const LastSeparator: String = sLineBreak): String;
function GetLengthForEachLineIntArray(Text: String; const Separator: String = sLineBreak; const LastSeparator: String = sLineBreak): TIntegerDynArray;
function GetTextLength(const Text: String): Integer;
procedure SelectSubtitleAndFocusMemo(const NextSibiling: Boolean; const WaveToo: Boolean = False);
procedure GoToNextEntryAndPlay(const NextSibiling: Boolean = True);
procedure GoToCurrentEntryTime(const AInitialTime: Boolean = True);
procedure PlayCurrentEntry;
function GetSubtitleIndexAtTime(MSecs: Cardinal): Integer;
function GetSubtitleTextAtTime(const MSecs: Cardinal): String;

procedure InsertMemoText(const AText: String; const AVSTLoop: Boolean = True);

procedure SetTextTag(const Tag: String);
procedure SetTextCustomTag(const Tag: String);
procedure SetTextQuotes;
procedure SetTextTagColor(const HexColor: String);

procedure SetAlignTo(const AAlign: TSubtitleHAlign);
procedure SetVAlignTo(const AVAlign: TSubtitleVAlign);

function GetSubtitleMarkedCount: Integer;
function GetSubtitleForcedCount: Integer;

// -----------------------------------------------------------------------------

var
  // incremented by SubtitleChanged: the auto backup is only saved when it
  // changed since the last one
  SubtitleChangeCount: Int64 = 0;

// -----------------------------------------------------------------------------

implementation

uses
  formMain, procVST, procUndo, procVST_Loops, procWorkspace, procFixSubtitles,
  UWSystem.Encoding, UWSystem.StrUtils, procMPV,
  UWSubtitleAPI.Tags, UWSubtitleAPI.Formats, procTranscription,
  UWSubtitles.Utils, Clipbrd, UWSystem.SysUtils, Math, ExtCtrls, RegExpr;

type

  { TMPVTrackDebounce }

  // When mpv handles the subtitles, rewriting the temporary track and reloading
  // it on every change (each key, each item inside loops) is very slow; the
  // changes are grouped and written once after a short pause instead.
  TMPVTrackDebounce = class
    procedure DoTimer(Sender: TObject);
  end;

var
  MPVTrackTimer: TTimer = NIL;
  MPVTrackDebounce: TMPVTrackDebounce = NIL;

procedure TMPVTrackDebounce.DoTimer(Sender: TObject);
begin
  MPVTrackTimer.Enabled := False;
  if MPVOptions.SubtitleHandleByMPV and MPVSaveSubtitleTempTrack then
    MPVReloadSubtitleTempTrack;
end;

// -----------------------------------------------------------------------------


procedure CopyToClipboard(const ACut: Boolean = False);
var
  Memo: TUWMemo;
  TimeEdit: TUWTimeEdit;
begin
  if frmMain.VST.Focused then
    VSTCopyEntriesToClipboard(frmMain.VST, ACut)
  else
  begin
    Memo := GetMemoFocused;
    if Memo <> NIL then
    begin
      if ACut then
        Memo.CutToClipboard
      else
        Memo.CopyToClipboard;
    end
    else
    begin
      TimeEdit := GetTimeEditFocused;
      if TimeEdit <> NIL then
        TimeEdit.CopyToClipboard;
    end;
  end;
end;

// -----------------------------------------------------------------------------

// the texts (or translations) of the entries copied from the list, when the
// clipboard has them (initial||final||text||translation||...), otherwise ''
function ClipboardEntriesText(const ATranslation: Boolean): String;
var
  s: TStringList;
  t1, t2: Integer;
  t: String;
begin
  Result := '';
  s := TStringList.Create;
  try
    SplitRegExpr('\|\|', Clipboard.AsText, s);
    while (s.Count > 4) and TryStrToInt(s[0], t1) and TryStrToInt(s[1], t2) do
    begin
      if ATranslation and (s[3] <> '') then
        t := s[3]
      else
        t := s[2];
      t := ReplaceRegExpr('\\~', t, sLineBreak, False);
      if Result = '' then
        Result := t
      else
        Result := Result + sLineBreak + t;
      s.Delete(0); s.Delete(0); s.Delete(0); s.Delete(0);
    end;
  finally
    s.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure PasteFromClipboard;
var
  Memo: TUWMemo;
  TimeEdit: TUWTimeEdit;
  t: String;
begin
  if frmMain.VST.Focused then
    VSTPasteEntriesFromClipboard(frmMain.VST)
  else
  begin
    Memo := GetMemoFocused;
    if Memo <> NIL then
    begin
      // entries copied from the list: only their texts, not our format
      t := ClipboardEntriesText(Memo = frmMain.mmoTranslation);
      if t <> '' then
        Memo.SelText := t
      else
        Memo.PasteFromClipboard;
    end
    else
    begin
      TimeEdit := GetTimeEditFocused;
      if TimeEdit <> NIL then
        TimeEdit.PasteFromClipboard;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure CopyCurrentVideoPosToClipboard;
begin
  with frmMain.MPV.Core do
    if IsMediaLoaded then
      Clipboard.AsText := GetTimeStr(VideoToEntryMS(GetMediaPosInMs));
end;

// -----------------------------------------------------------------------------

// the gap and overlap errors depend on the neighbours too: when an entry is
// inserted, deleted or its times change, the previous and next ones are checked
// again (before, only the changed entry was, so the gap of the previous one
// didn't turn red until that one was changed)
procedure CheckTimesErrorsAround(const AFrom, ATo: Integer);
var
  i: Integer;
begin
  if not AppOptions.AutoCheckErrors then Exit;
  for i := AFrom to ATo do
    if Subtitles.ValidIndex(i) then
      Subtitles.ItemPointer[i]^.ErrorType := CheckErrors(Subtitles, i, smText, AppOptions.CommonErrors - [etOCR], AppOptions.Conventions, [cmTimes], NIL, ClearTimesErrors(Subtitles.ItemPointer[i]^.ErrorType));
end;

// -----------------------------------------------------------------------------

function InsertSubtitle(const Index: Integer; const Item: TUWSubtitleItem; const AutoIncrementUndo: Boolean = True; const AUpdate: Boolean = True; const ExtraInfo: Pointer = NIL): Integer;
begin
  // ExtraInfo: NIL or a copy (Subtitles.CopyExtraInfo), the list owns it
  Result := Index;
  if Subtitles.ValidIndex(Result) then
    Subtitles.Insert(Result, Item, ExtraInfo)
  else
    Result := Subtitles.Add(Item, ExtraInfo);

  // on frames in frames mode (a selection or the cursor of the timeline, a
  // split at the cursor...), as the overload with the times does
  SnapSubtitleTimesToFrames(Result, Result);

  UndoInstance.AddUndo(utInsertLine, Result, Subtitles[Result], AutoIncrementUndo);

  frmMain.VST.RootNodeCount := Subtitles.Count;
  // an entry added without a subtitle open (no New, no file): from the
  // timeline without the welcome window, the list and the editing area stayed
  // disabled with the entry in them (#549)
  if not frmMain.VST.Enabled then
    EnableWorkArea;
  SubtitleChanged(True, True);

  if AUpdate then
  begin
    CheckTimesErrorsAround(Result-1, Result+1);
    UpdateValues(True);
  end;
end;

// -----------------------------------------------------------------------------

function InsertSubtitle(const Index: Integer; const InitialTime, FinalTime: Integer; const Text, Translation: String; const AutoIncrementUndo: Boolean = True; const AUpdate: Boolean = True): Integer;
var
  Item: TUWSubtitleItem;
  it, ft: Integer;
begin
  ClearSubtitleItem(Item);
  Item.InitialTime := InitialTime;
  Item.FinalTime   := FinalTime;
  Item.Text        := Text;
  Item.Translation := Translation;

  if Workspace.WorkMode = wmFrames then
  begin
    RoundFramesValue(InitialTime, FinalTime, Workspace.FPS.OutputFPS.FPS, it, ft);
    Item.InitialTime := it;
    Item.FinalTime   := ft;
  end;

  Result := InsertSubtitle(Index, Item, AutoIncrementUndo, AUpdate);
end;

// -----------------------------------------------------------------------------

procedure DeleteSubtitle(const Index: Integer; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True);
begin
  if not Subtitles.ValidIndex(Index) then Exit;
  UndoInstance.AddUndo(utDeleteLine, Index, Subtitles[Index], AutoIncrementUndo);

  Subtitles.Delete(Index);
  frmMain.VST.RootNodeCount := Subtitles.Count;
  SubtitleChanged(True, True);

  if AUpdate then
  begin
    CheckTimesErrorsAround(Index-1, Index);
    UpdateValues(True);
  end;
end;

// -----------------------------------------------------------------------------

function DeleteLineFromText(const Index, ALine: Integer): String;
var
  sl : TStrings;
begin
  Result := '';
  if not Subtitles.ValidIndex(Index) then Exit;

  sl := TStringList.Create;
  try
    sl.SkipLastLineBreak := True;
    Result := Subtitles.Text[Index];
    sl.Text := Result;
    if (ALine >= 0) and (ALine < sl.Count) then
    begin
      sl.Delete(ALine);
      Result := sl.Text;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure PushFirstLineToPreviousEntry(const Index: Integer);
var
  sl : TStrings;
begin
  if not Subtitles.ValidIndex(Index) or (Index < 1) then Exit;
  if Subtitles[Index].Text.IsEmpty then Exit;

  sl := TStringList.Create;
  try
    sl.SkipLastLineBreak := True;
    sl.Text := Subtitles[Index].Text;

    SetSubtitleText(Index-1, Subtitles[Index-1].Text + sLineBreak + sl[0], smText, False, False, False);
    sl.Delete(0);
    SetSubtitleText(Index, sl.Text, smText, False, False, False);

    UndoInstance.IncrementUndoGroup;
    SubtitleChanged(True, False);
    UpdateValues(True);
    DoAutoCheckErrors;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure PushLastLineToNextEntry(const Index: Integer);
var
  sl : TStrings;
begin
  if not Subtitles.ValidIndex(Index) or (Index = Subtitles.Count-1) then Exit;
  if Subtitles[Index].Text.IsEmpty then Exit;

  sl := TStringList.Create;
  try
    sl.SkipLastLineBreak := True;
    sl.Text := Subtitles[Index].Text;

    SetSubtitleText(Index+1, sl[sl.Count-1] + sLineBreak + Subtitles[Index+1].Text, smText, False, False, False);
    sl.Delete(sl.Count-1);
    SetSubtitleText(Index, sl.Text, smText, False, False, False);

    UndoInstance.IncrementUndoGroup;
    SubtitleChanged(True, False);
    UpdateValues(True);
    DoAutoCheckErrors;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure PullLastLineFromPreviousEntry(const Index: Integer);
var
  sl : TStrings;
begin
  if not Subtitles.ValidIndex(Index) or (Index < 1) then Exit;
  if Subtitles[Index-1].Text.IsEmpty then Exit;

  sl := TStringList.Create;
  try
    sl.SkipLastLineBreak := True;
    sl.Text := Subtitles[Index-1].Text;

    SetSubtitleText(Index, sl[sl.Count-1] + sLineBreak + Subtitles[Index].Text, smText, False, False, False);
    sl.Delete(sl.Count-1);
    SetSubtitleText(Index-1, sl.Text, smText, False, False, False);

    UndoInstance.IncrementUndoGroup;
    SubtitleChanged(True, False);
    UpdateValues(True);
    DoAutoCheckErrors;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure PullFirstLineFromNextEntry(const Index: Integer);
var
  sl : TStrings;
begin
  if not Subtitles.ValidIndex(Index) or (Index = Subtitles.Count-1) then Exit;
  if Subtitles[Index+1].Text.IsEmpty then Exit;

  sl := TStringList.Create;
  try
    sl.SkipLastLineBreak := True;
    sl.Text := Subtitles[Index+1].Text;

    SetSubtitleText(Index, Subtitles[Index].Text + sLineBreak + sl[0], smText, False, False, False);
    sl.Delete(0);
    SetSubtitleText(Index+1, sl.Text, smText, False, False, False);

    UndoInstance.IncrementUndoGroup;
    SubtitleChanged(True, False);
    UpdateValues(True);
    DoAutoCheckErrors;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure PushWord(const Index: Integer; const ALine: Integer; const AMode: TPushWordMode);
var
  sl : TStrings;
  words : TStringArray;
  i, ti, tf, pause : Integer;
begin
  if not Subtitles.ValidIndex(Index) or (ALine < 0) then Exit;
  if Subtitles[Index].Text.IsEmpty then Exit;

  sl := TStringList.Create;
  try
    sl.SkipLastLineBreak := True;
    sl.Text := Subtitles[Index].Text;

    if (AMode = pwmUp) or (AMode = pwmDown) then
      words := sl[ALine].Split(' ')
    else if (AMode = pwmToPrevious) then
      words := sl[0].Split(' ')
    else
      words := sl[sl.Count-1].Split(' ');

    if Length(words) > 0 then
    begin
      pause := GetCorrectTime(AppOptions.Conventions.MinPause, AppOptions.Conventions.PauseInFrames);

      case AMode of
        pwmUp,
        pwmToPrevious : begin
                          if AMode = pwmUp then
                          begin
                            sl[ALine] := Copy(sl[ALine], words[0].Length + 2);

                            if ALine > 0 then
                              sl[ALine-1] := sl[ALine-1] + ' ' + words[0]
                            else
                              sl.Insert(0, words[0]);

                            SetSubtitleText(Index, sl.Text, smText, False, False, False);
                          end
                          else
                          begin
                            sl[0] := Copy(sl[0], words[0].Length + 2);

                            if Index > 0 then
                            begin
                              SetSubtitleText(Index-1, Subtitles[Index-1].Text + ' ' + words[0], smText, False, False, False);
                              SetSubtitleText(Index, sl.Text, smText, False, False, False);
                            end
                            else
                            begin
                              ti  := Range(Subtitles[Index].InitialTime - AppOptions.Conventions.NewSubtitleMs - Pause, 0, Subtitles[Index].InitialTime);
                              tf  := ti + AppOptions.Conventions.NewSubtitleMs;

                              SetSubtitleText(Index, sl.Text, smText, False, False, False);
                              InsertSubtitle(Index, ti, tf, words[0], '', False, False);
                            end;
                          end;
                        end;

        pwmDown,
        pwmToNext : begin
                      i := Length(words)-1;
                      sl[ALine] := Copy(sl[ALine], 1, sl[ALine].Length - (words[i].Length + 1));

                      if AMode = pwmDown then
                      begin
                        if ALine < sl.Count-1 then
                          sl[ALine+1] := words[i] + ' ' + sl[ALine+1]
                        else
                          sl.Add(words[i]);

                        SetSubtitleText(Index, sl.Text, smText, False, False, False);
                      end
                      else
                      begin
                        if Index < Subtitles.Count-1 then
                        begin
                          SetSubtitleText(Index+1, words[i] + ' ' + Subtitles[Index+1].Text, smText, False, False, False);
                          SetSubtitleText(Index, sl.Text, smText, False, False, False);
                        end
                        else
                        begin
                          ti  := Subtitles[Index].FinalTime + Pause;
                          tf  := ti + AppOptions.Conventions.NewSubtitleMs;

                          SetSubtitleText(Index, sl.Text, smText, False, False, False);
                          InsertSubtitle(Index+1, ti, tf, words[i], '', False, False);
                        end;
                      end;
                    end;
      end;

      UndoInstance.IncrementUndoGroup;
      SubtitleChanged(True, False);
      UpdateValues(True);
      DoAutoCheckErrors;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function JoinNonEmpty(const A, B: String): String;
begin
  // avoid leaving a "ghost" line break when one of the parts is empty
  if A = '' then
    Result := B
  else if B = '' then
    Result := A
  else
    Result := A + sLineBreak + B;
end;

procedure MergeWithNext(const Index: Integer; const APrevious: Boolean = False);
begin
  if not Subtitles.ValidIndex(Index) or
    (APrevious and (Index <= 0)) or
    (not APrevious and (Index >= Subtitles.Count-1)) then
    Exit;

  if APrevious then
  begin
    SetSubtitleTexts(Index-1, JoinNonEmpty(Subtitles.Text[Index-1], Subtitles.Text[Index]), JoinNonEmpty(Subtitles.Translation[Index-1], Subtitles.Translation[Index]), False, False, False);
    SetSubtitleTime(Index-1, Subtitles[Index].FinalTime, TAG_CONTROL_FINALTIME, False, False);
  end
  else
  begin
    SetSubtitleTexts(Index+1, JoinNonEmpty(Subtitles.Text[Index], Subtitles.Text[Index+1]), JoinNonEmpty(Subtitles.Translation[Index], Subtitles.Translation[Index+1]), False, False, False);
    SetSubtitleTime(Index+1, Subtitles[Index].InitialTime, TAG_CONTROL_INITIALTIME, False, False);
  end;
  DeleteSubtitle(Index, False, False);

  UndoInstance.IncrementUndoGroup;
  SubtitleChanged(True, True);
  UpdateValues(True);
  DoAutoCheckErrors;
end;

// -----------------------------------------------------------------------------

function SetEndCueOneFrame(const AFinalTime: Integer; const ASubtract: Boolean = False): Integer;
begin
  Result := IncDecFrame(AFinalTime, Workspace.FPS.OutputFPS.FPS, 1, Workspace.SMPTE, not ASubtract);
end;

// -----------------------------------------------------------------------------

procedure ClearSubtitles(const AutoIncrementUndo: Boolean = True);
var
  i: Integer;
begin
  if Subtitles.Count = 0 then Exit;

  for i := Subtitles.Count-1 downto 0 do
  begin
    UndoInstance.AddUndo(utDeleteLine, i, Subtitles[i], False);
    Subtitles.Delete(i);
  end;

  if AutoIncrementUndo then
    UndoInstance.IncrementUndoGroup;

  frmMain.VST.RootNodeCount := Subtitles.Count;

  UpdateValues(True);
  SubtitleChanged(True, True);
end;

// -----------------------------------------------------------------------------

function CalcNewSubtitleFinalTime(const Index: Integer; const AInitialTime: Integer): Integer;
begin
  Result := AInitialTime + AppOptions.Conventions.MinDuration;
  if (Index >= 0) and (Index+1 < Subtitles.Count) then
  begin
    if Result >= Subtitles[Index+1].InitialTime then
      Result := Subtitles[Index+1].InitialTime - GetDefPause;
  end;
end;

// -----------------------------------------------------------------------------

procedure SubtitleChanged(const AText, ATranslation: Boolean);
begin
  Inc(SubtitleChangeCount);
  with SubtitleInfo do
  begin
    if AText        then Text.Changed        := True;
    if ATranslation then Translation.Changed := True;
  end;

  if MPVOptions.SubtitleHandleByMPV then
  begin
    if MPVTrackTimer = NIL then
    begin
      MPVTrackDebounce := TMPVTrackDebounce.Create;
      MPVTrackTimer := TTimer.Create(NIL);
      MPVTrackTimer.Enabled  := False;
      MPVTrackTimer.Interval := 300;
      MPVTrackTimer.OnTimer  := @MPVTrackDebounce.DoTimer;
    end;
    // restart the countdown
    MPVTrackTimer.Enabled := False;
    MPVTrackTimer.Enabled := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure SubtitleChangedReset(const ASubtitleMode: TSubtitleMode);
begin
  if ASubtitleMode = smText then
    SubtitleInfo.Text.Changed := False
  else
    SubtitleInfo.Translation.Changed := False;
end;

// -----------------------------------------------------------------------------

procedure SubtitleChangedReset;
begin
  SubtitleInfo.Text.Changed := False;
  SubtitleInfo.Translation.Changed := False;
end;

// -----------------------------------------------------------------------------

// In frames mode the times of an entry are always on a frame: the list, the
// time edits and the saved file (iTT, any hh:mm:ss:ff) show and write the
// frame they round to, but the duration, the CPS, the gaps and the checks
// (e.g. minimum duration) were calculated with the ms as they came: a time
// taken from the video while playing, from the cursor of the timeline, a
// shot change or "ms - 1" (split) can be anywhere between two frames. So an
// entry of 20 frames could be 819 ms (9.77 CPS and "too short" with 833 ms)
// until the file was saved and opened again (then 834 ms, 9.58 CPS).
// RoundTimeWithFrames is the same rounding the list and the files use.
function SnapTimeToFrame(const ATime: Integer): Integer;
begin
  if (Workspace.WorkMode = wmFrames) and (Workspace.FPS.OutputFPS.FPS > 0) and (ATime > 0) then
    Result := RoundTimeWithFrames(ATime, Workspace.FPS.OutputFPS.FPS)
  else
    Result := ATime;
end;

// The start and end of an entry, on frames. An entry of some ms that would be
// left without duration keeps one frame.
procedure SnapItemTimes(var AInitialTime, AFinalTime: Integer);
var
  it, ft: Integer;
begin
  it := SnapTimeToFrame(AInitialTime);
  ft := SnapTimeToFrame(AFinalTime);
  if (AFinalTime > AInitialTime) and (ft <= it) and (Workspace.WorkMode = wmFrames) and (Workspace.FPS.OutputFPS.FPS > 0) then
    ft := RoundTimeWithFrames(it, Workspace.FPS.OutputFPS.FPS, 1);
  AInitialTime := it;
  AFinalTime   := ft;
end;

// The entries AFrom..ATo, on frames, as they are (without undo: after an
// edit that has its own undo, e.g. a drag in the timeline). Nothing changes
// in time mode or when they are already on frames.
procedure SnapSubtitleTimesToFrames(const AFrom, ATo: Integer);
var
  i, it, ft: Integer;
begin
  if Workspace.WorkMode <> wmFrames then Exit;
  for i := AFrom to ATo do
    if Subtitles.ValidIndex(i) then
      with Subtitles.ItemPointer[i]^ do
      begin
        it := InitialTime;
        ft := FinalTime;
        SnapItemTimes(it, ft);
        InitialTime := it;
        FinalTime   := ft;
      end;
end;

// -----------------------------------------------------------------------------

procedure SetSubtitleTimes(const Index: Integer; const AInitialTime, AFinalTime: Integer; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True);
var
  it, ft: Integer;
begin
  if not Subtitles.ValidIndex(Index) then Exit;
  it := AInitialTime;
  ft := AFinalTime;
  SnapItemTimes(it, ft);
  // compare raw stored values: the InitialTime[]/FinalTime[] getters apply the
  // SMPTE conversion while the setters store the value as given
  if (Subtitles.ItemPointer[Index]^.InitialTime = it) and (Subtitles.ItemPointer[Index]^.FinalTime = ft) then
    Exit;

  UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index], AutoIncrementUndo);

  Subtitles.InitialTime[Index] := it;
  Subtitles.FinalTime[Index]   := ft;
  SubtitleChanged(True, True);

  if AUpdate then
  begin
    CheckTimesErrorsAround(Index-1, Index+1);
    UpdateCPSAndTexts(Index);
    if frmMain.VST.SelectedCount = 1 then frmMain.VST.Invalidate;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetSubtitleTime(const Index: Integer; const Time: Integer; const Tag: Integer; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True);
begin
  UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index], AutoIncrementUndo);

  case Tag of
    TAG_CONTROL_INITIALTIME : Subtitles.InitialTime[Index] := SnapTimeToFrame(Time);
    TAG_CONTROL_FINALTIME   : Subtitles.FinalTime[Index]   := SnapTimeToFrame(Time);
    TAG_CONTROL_DURATION    : begin
                                Subtitles.Duration[Index] := Time;
                                SnapSubtitleTimesToFrames(Index, Index);
                              end;
    TAG_CONTROL_PAUSE       : begin
                                Subtitles.Pause[Index] := Time;
                                SnapSubtitleTimesToFrames(Index+1, Index+1);
                              end;
  end;

  case Tag of
    TAG_CONTROL_INITIALTIME, TAG_CONTROL_FINALTIME:
    begin
      frmMain.tedDuration.SetValueOnly(GetSignedDuration(Index));
      frmMain.tedPause.SetValueOnly(Subtitles.Pause[Index]);
    end;
    TAG_CONTROL_DURATION: frmMain.tedFinal.SetValueOnly(Subtitles[Index].FinalTime);
  end;

  SubtitleChanged(True, True);

  if AUpdate then
  begin
    CheckTimesErrorsAround(Index-1, Index+1);
    UpdateCPSAndTexts(Index);
    if frmMain.VST.SelectedCount = 1 then frmMain.VST.Invalidate;
  end;
end;

// -----------------------------------------------------------------------------

// Alt/Option + the start or end time (keys, spin buttons or wheel) of one
// entry: when the change would cut into the minimum gap with the previous or
// next entry, that entry is moved too (its end or its start), as Alt/Option
// does when dragging an edge in the timeline (#515). The neighbour keeps at
// least one frame (or one ms) and both changes are one undo step. Without the
// modifier the list doesn't enforce the gap (gapless entries are allowed).
// The times are the raw stored values, like the ones of tedTimeChange.
// Returns the time set, limited when the neighbour can't shrink more.
function SetSubtitleTimePushingNeighbour(const Index: Integer; const Time: Integer; const Tag: Integer): Integer;
var
  Gap, MinLen, n, NewEdge : Integer;
  Neighbour : PUWSubtitleItem;
begin
  // on a frame first: the neighbour is moved from the time that is set
  Result := SnapTimeToFrame(Time);
  if not Subtitles.ValidIndex(Index) then Exit;

  Gap := GetDefPause;
  MinLen := 1;
  if (Workspace.WorkMode = wmFrames) and (Workspace.FPS.OutputFPS.FPS > 0) then
    MinLen := Max(1, FramesToTime(1, Workspace.FPS.OutputFPS.FPS));

  n := -1;
  NewEdge := 0;
  Neighbour := NIL;
  if (Tag = TAG_CONTROL_INITIALTIME) and Subtitles.ValidIndex(Index-1) then
  begin
    Neighbour := Subtitles.ItemPointer[Index-1];
    // only when the start moves back over the gap
    if (Result < Subtitles.ItemPointer[Index]^.InitialTime) and
       (Neighbour^.FinalTime > Result - Gap) and
       (Neighbour^.FinalTime <= Subtitles.ItemPointer[Index]^.InitialTime) then
    begin
      // the previous entry can't be shorter than MinLen
      if Result - Gap < Neighbour^.InitialTime + MinLen then
        Result := Min(Subtitles.ItemPointer[Index]^.InitialTime, Neighbour^.InitialTime + MinLen + Gap);
      NewEdge := Result - Gap;
      if NewEdge < Neighbour^.FinalTime then n := Index-1;
    end;
  end
  else if (Tag = TAG_CONTROL_FINALTIME) and Subtitles.ValidIndex(Index+1) then
  begin
    Neighbour := Subtitles.ItemPointer[Index+1];
    // only when the end moves forward over the gap
    if (Result > Subtitles.ItemPointer[Index]^.FinalTime) and
       (Neighbour^.InitialTime < Result + Gap) and
       (Neighbour^.InitialTime >= Subtitles.ItemPointer[Index]^.FinalTime) then
    begin
      if Result + Gap > Neighbour^.FinalTime - MinLen then
        Result := Max(Subtitles.ItemPointer[Index]^.FinalTime, Neighbour^.FinalTime - MinLen - Gap);
      NewEdge := Result + Gap;
      if NewEdge > Neighbour^.InitialTime then n := Index+1;
    end;
  end;

  // the neighbour can't shrink more: nothing to change
  if ((Tag = TAG_CONTROL_INITIALTIME) and (Result = Subtitles.ItemPointer[Index]^.InitialTime)) or
     ((Tag = TAG_CONTROL_FINALTIME) and (Result = Subtitles.ItemPointer[Index]^.FinalTime)) then
    Exit;

  // the neighbour first, in the same undo group as the entry
  if n <> -1 then
  begin
    UndoInstance.AddUndo(utSubtitleChange, n, Subtitles[n], False);
    if Tag = TAG_CONTROL_INITIALTIME then
      Neighbour^.FinalTime := SnapTimeToFrame(NewEdge)
    else
      Neighbour^.InitialTime := SnapTimeToFrame(NewEdge);
  end;

  SetSubtitleTime(Index, Result, Tag);
  if n <> -1 then
  begin
    CheckTimesErrorsAround(n-1, n+1);
    frmMain.VST.Invalidate;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetSubtitleText(const Index: Integer; const Text: String; const SubtitleMode: TSubtitleMode = smText; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True; const Resent: Boolean = True);
begin
  if ((SubtitleMode = smText) and (Subtitles.Text[Index] = Text)) or
    ((SubtitleMode = smTranslation) and (Subtitles.Translation[Index] = Text)) then
    Exit;

  if Resent then
    UndoInstance.AddUndoIfNotResent(utSubtitleChange, Index, Subtitles[Index], AutoIncrementUndo)
  else
    UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index], AutoIncrementUndo);

  if SubtitleMode = smText then
    Subtitles.Text[Index] := Text
  else
    Subtitles.Translation[Index] := Text;

  SubtitleChanged(SubtitleMode = smText, SubtitleMode = smTranslation);

  if AUpdate then
  begin
    if AppOptions.AutoCheckErrors then Subtitles.ItemPointer[Index]^.ErrorType := CheckErrors(Subtitles, Index, SubtitleMode, AppOptions.CommonErrors - [etOCR], AppOptions.Conventions, [cmTimes, cmTexts]);
    UpdateCPSAndTexts(Index);
    frmMain.VST.Invalidate;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetSubtitleTexts(const Index: Integer; const Text: String; const Translation: String; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True; const Resent: Boolean = True);
begin
  if (Subtitles.Text[Index] = Text) and (Subtitles.Translation[Index] = Translation) then
    Exit;

  if Resent then
    UndoInstance.AddUndoIfNotResent(utSubtitleChange, Index, Subtitles[Index], AutoIncrementUndo)
  else
    UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index], AutoIncrementUndo);

  Subtitles.Text[Index]        := Text;
  Subtitles.Translation[Index] := Translation;
  SubtitleChanged(True, True);

  if AUpdate then
  begin
    if AppOptions.AutoCheckErrors then
    begin
      Subtitles.ItemPointer[Index]^.ErrorType := CheckErrors(Subtitles, Index, smText, AppOptions.CommonErrors - [etOCR], AppOptions.Conventions, [cmTexts]);
      if Workspace.TranslatorMode then
        Subtitles.ItemPointer[Index]^.ErrorType += CheckErrors(Subtitles, Index, smTranslation, AppOptions.CommonErrors - [etOCR], AppOptions.Conventions, [cmTexts]);
    end;
    UpdateCPSAndTexts(Index);
    frmMain.VST.Invalidate;
  end;
end;

// -----------------------------------------------------------------------------

procedure SetSubtitleValues(const Index: Integer; const AInitialTime, AFinalTime: Integer; const Text: String; const AUpdate: Boolean = True; const AutoIncrementUndo: Boolean = True; const SubtitleMode: TSubtitleMode = smText);
var
  it, ft: Integer;
begin
  if not Subtitles.ValidIndex(Index) then Exit;
  it := AInitialTime;
  ft := AFinalTime;
  SnapItemTimes(it, ft);
  if (Subtitles.ItemPointer[Index]^.InitialTime = it) and
     (Subtitles.ItemPointer[Index]^.FinalTime = ft) and
     (((SubtitleMode = smText) and (Subtitles.Text[Index] = Text)) or
      ((SubtitleMode = smTranslation) and (Subtitles.Translation[Index] = Text))) then
    Exit;

  UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index], AutoIncrementUndo);

  Subtitles.InitialTime[Index] := it;
  Subtitles.FinalTime[Index]   := ft;
  if SubtitleMode = smTranslation then
    Subtitles.Translation[Index] := Text
  else
    Subtitles.Text[Index] := Text;
  SubtitleChanged(SubtitleMode = smText, SubtitleMode = smTranslation);

  if AUpdate then
  begin
    if AppOptions.AutoCheckErrors then Subtitles.ItemPointer[Index]^.ErrorType := CheckErrors(Subtitles, Index, smText, AppOptions.CommonErrors - [etOCR], AppOptions.Conventions, [cmTexts, cmTimes]);
    CheckTimesErrorsAround(Index-1, Index-1);
    CheckTimesErrorsAround(Index+1, Index+1);
    UpdateCPSAndTexts(Index);
    frmMain.VST.Invalidate;
  end;
end;

// -----------------------------------------------------------------------------

function GetCorrectTime(const ATime: Integer; AIsFrames: Boolean): Integer;
begin
  if AIsFrames then
    Result := FramesToTime(ATime, Workspace.FPS.OutputFPS.FPS)
  else
    Result := ATime;
end;

// -----------------------------------------------------------------------------

function GetCorrectPause(const AIndex: Integer): Integer;
//var
//  it, ft: Integer;
begin
  if Workspace.WorkMode = wmTime then
    Result := Subtitles.Pause[AIndex]
  else
  begin
    Result := FramesToTime(Subtitles.PauseFrames[AIndex, Workspace.FPS.OutputFPS.FPS], Workspace.FPS.OutputFPS.FPS);
//    RoundFramesValue(Subtitles[AIndex+1].InitialTime, Subtitles[AIndex].FinalTime, Workspace.FPS.OutputFPS, it, ft);
//    Result := it-ft;
  end;
end;

// -----------------------------------------------------------------------------

function GetTimeStr(const Time: Integer; const Trim: Boolean = False; const TimecodeMode: TTimecodeMode = tcDF): String;
begin
  if Workspace.WorkMode = wmTime then
    Result := TimeToString(Time, DefTimeFormat, Workspace.FPS.OutputFPS.FPS)
  else
  begin
    if TimecodeMode = tcNDF then
      Result := TimeToString(Time, DefFramesFormat, Workspace.FPS.OutputFPS.FPS)
    else
      Result := MSToHHMMSSFFTime(Time, Workspace.FPS.OutputFPS.FPS, Workspace.FPS.OutputFPS.Mode);
  end;

  if Trim then Result := TrimTimeString(Result);
end;

// -----------------------------------------------------------------------------

function GetInitialTimeStr(const Index: Integer; const Trim: Boolean = False): String;
var
  t: Integer;
begin
  if Subtitles.ValidIndex(Index) then
    t := Subtitles[Index].InitialTime
  else
    t := 0;

  Result := GetTimeStr(t, Trim)
end;

// -----------------------------------------------------------------------------

function GetFinalTimeStr(const Index: Integer; const Trim: Boolean = False): String;
var
  t: Integer;
begin
  if Subtitles.ValidIndex(Index) then
    t := Subtitles[Index].FinalTime
  else
    t := 0;

  Result := GetTimeStr(t, Trim);
end;

// -----------------------------------------------------------------------------

function GetDurationTimeStr(const Index: Integer; const Trim: Boolean = False; const TimecodeMode: TTimecodeMode = tcNDF): String;
var
  it, ft: Integer;
begin
  // Subtitles.Duration never goes below 0, show a final time before the
  // initial time as a negative duration (like the negative gap)
  if not Subtitles.ValidIndex(Index) then
  begin
    it := 0;
    ft := 0;
  end
  else if Workspace.WorkMode = wmTime then
  begin
    it := Subtitles[Index].InitialTime;
    ft := Subtitles[Index].FinalTime;
  end
  else
    RoundFramesValue(Subtitles[Index].InitialTime, Subtitles[Index].FinalTime, Workspace.FPS.OutputFPS.FPS, it, ft);

  if ft < it then
    Result := '-' + GetTimeStr(it-ft, Trim, TimecodeMode)
  else
    Result := GetTimeStr(ft-it, Trim, TimecodeMode);
end;

// -----------------------------------------------------------------------------

function GetSignedDuration(const Index: Integer): Integer;
begin
  if Subtitles.ValidIndex(Index) then
    Result := Subtitles[Index].FinalTime - Subtitles[Index].InitialTime
  else
    Result := 0;
end;

// -----------------------------------------------------------------------------

function GetPauseTimeStr(const Index: Integer; const Trim: Boolean = False): String;
var
  t: Integer;
begin
  // Subtitles.Pause never goes below 0, the list shows the overlap as a
  // negative gap so it can be seen when the next subtitle is breached
  if (Index >= 0) and (Index < Subtitles.Count-1) then
    t := Subtitles[Index+1].InitialTime - Subtitles[Index].FinalTime
  else
    t := 0;

  if t < 0 then
    Result := '-' + GetTimeStr(-t, Trim, tcNDF)
  else
    Result := GetTimeStr(t, Trim, tcNDF);
end;

// -----------------------------------------------------------------------------

function GetSubtitleText(const Index: Integer; const SubtitleMode: TSubtitleMode = smText): String;
begin
  if SubtitleMode = smText then
    Result := Subtitles[Index].Text
  else
    Result := Subtitles[Index].Translation;
end;

// -----------------------------------------------------------------------------

function GetMaxLinesOf(Text: String; const Separator: String = sLineBreak): Integer;
var
  Lines: TStringArray;
  i, l: Integer;
begin
  // split by any line break (CRLF/LF/CR) so the last line is also measured
  // and multibyte characters are counted correctly
  Result := 0;
  Lines  := RemoveTSTags(Text).Split([#13#10, #10, #13]);
  for i := 0 to High(Lines) do
  begin
    l := UTF8Length(Lines[i]);
    if Result < l then
      Result := l;
  end;
end;

// -----------------------------------------------------------------------------

function GetLengthForEachLine(Text: String; const Separator: String = sLineBreak; const LastSeparator: String = sLineBreak): String;
var
  Lines  : TStringArray;
  i, l   : Integer;
  TotLen : Integer;
begin
  Result := '';
  Lines  := RemoveTSTags(Text).Split([#13#10, #10, #13]);
  if Length(Lines) = 0 then Exit('0');

  TotLen := 0;
  for i := 0 to High(Lines) do
  begin
    l := UTF8Length(Lines[i]);
    Inc(TotLen, l);
    if i > 0 then Result := Result + Separator;
    Result := Result + IntToStr(l);
  end;

  if (Length(Lines) > 1) and (LastSeparator <> '') then
    Result := Result + LastSeparator + IntToStr(TotLen);
end;

// -----------------------------------------------------------------------------

function GetLengthForEachLineIntArray(Text: String; const Separator: String = sLineBreak; const LastSeparator: String = sLineBreak): TIntegerDynArray;
var
  sArray: TStringArray;
  i: Integer;
begin
  SetLength(Result, 0);
  sArray := GetLengthForEachLine(Text, Separator, LastSeparator).Split(sLineBreak, TStringSplitOptions.ExcludeEmpty);
  if Length(sArray) > 0 then
  begin
    SetLength(Result, Length(sArray));
    for i := 0 to High(sArray) do
      Result[i] := sArray[i].ToInteger;
  end;
end;

// -----------------------------------------------------------------------------

function GetTextLength(const Text: String): Integer;
begin
  Result := UTF8Length(RemoveTSTags(Text));
end;

// -----------------------------------------------------------------------------

procedure SelectSubtitleAndFocusMemo(const NextSibiling: Boolean; const WaveToo: Boolean = False);
begin
  with frmMain do
  begin
    if NextSibiling then
    begin
      if (VSTFocusedNode(VST) < Subtitles.Count) then VSTSelectNode(VST, VSTFocusedNode(VST)+1, True, True);
    end
    else
    begin
      if (VSTFocusedNode(VST) > 0) then VSTSelectNode(VST, VSTFocusedNode(VST)-1, True, True);
    end;

    if WaveToo then
      VSTDblClick(NIL)
    else
      FocusMemo;
  end;
end;

// -----------------------------------------------------------------------------

procedure GoToNextEntryAndPlay(const NextSibiling: Boolean = True);
var
  x: Integer;
begin
  with frmMain do
  begin
    SelectSubtitleAndFocusMemo(NextSibiling, True);
    x := VSTFocusedNode(VST);

    if x >= 0 then
    begin
      MPVSeekToEntryTime(Subtitles[x].InitialTime, Subtitles[x].FinalTime, True);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure GoToCurrentEntryTime(const AInitialTime: Boolean = True);
var
  x, t: Integer;
begin
  with frmMain do
  begin
    x := VSTFocusedNode(VST);

    if x >= 0 then
    begin
      if AInitialTime then
        t := Subtitles[x].InitialTime
      else
        t := Subtitles[x].FinalTime;

      MPV.Core.SetMediaPosInMs(EntryToVideoMS(t));
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure PlayCurrentEntry;
var
  x: Integer;
begin
  with frmMain do
  begin
    x := VSTFocusedNode(VST);

    if x >= 0 then
    begin
      MPVSeekToEntryTime(Subtitles[x].InitialTime, Subtitles[x].FinalTime, True);
    end;
  end;
end;

// -----------------------------------------------------------------------------

{function GetSubtitleIndexAtTime(MSecs: Cardinal): Integer;
var
  i: Integer;
begin
  Result := -1;

  if Subtitles.Count > 0 then
  begin
    if not MPVOptions.SubtitleHandleByMPV and (Workspace.WorkMode = wmFrames) then
      MSecs += 1;

    for i := 0 to Subtitles.Count-1 do
      with Subtitles[i] do
      begin
        if (InitialTime <= MSecs) and (FinalTime > MSecs) then
        begin
          Result := i;
          SubtitleInfo.LastSubtitle.ShowIndex := Result;
          Break;
        end;
      end;
  end;
end;}

function GetSubtitleIndexAtTime(MSecs: Cardinal): Integer;
var
  Idx, i, Lim: Integer;
  Item: PUWSubtitleItem;
begin
  Result := -1;
  if Subtitles.Count = 0 then Exit;

  if not MPVOptions.SubtitleHandleByMPV and (Workspace.WorkMode = wmFrames) then
    MSecs += 1;

  // Binary search for the first entry starting after MSecs, then walk back:
  // with overlaps (a long sign) the covering entry may be several positions
  // before. Like the old linear search, the lowest covering index wins.
  Idx := Subtitles.FindInsertPos(MSecs, -1);
  if Idx > Subtitles.Count-1 then Idx := Subtitles.Count-1;
  Lim := Max(0, Idx - 64);

  for i := Idx downto Lim do
  begin
    Item := Subtitles.ItemPointer[i];
    if (Item <> NIL) and (Item^.InitialTime <= MSecs) and (Item^.FinalTime > MSecs) then
      Result := i;
  end;

  if Result >= 0 then
    SubtitleInfo.LastSubtitle.ShowIndex := Result;
end;

// -----------------------------------------------------------------------------

function GetSubtitleTextAtTime(const MSecs: Cardinal): String;
var
  i: Integer;
  s: String;
begin
  Result := '';

  i := GetSubtitleIndexAtTime(MSecs);
  if i >= 0 then
    with Subtitles[i] do
    begin
      Result := Text;
      case MPVOptions.SubtitleToShow of
        TSubtitleMode.smText        : Result := Text;
        TSubtitleMode.smTranslation : Result := Translation;
      end;
      // the overlay is rendered by libass: escape the braces that are not
      // ASS tags, otherwise that text would be hidden as a comment
      Result := EscapeNonTagBraces(Result);
      Result := ReplaceString(Result, sLineBreak, #10) + #10 + ' ';
      s := '';
      if Align <> shaNone then
      begin
        case Align of
          shaLeft : case VAlign of
                      svaCenter : s := '{\an4}';
                      svaTop    : s := '{\an7}';
                    else
                      s := '{\an1}';
                    end;
          shaCenter : case VAlign of
                        svaCenter : s := '{\an5}';
                        svaTop    : s := '{\an8}';
                      else
                        s := '{\an2}';
                      end;
          shaRight : case VAlign of
                       svaCenter : s := '{\an6}';
                       svaTop    : s := '{\an9}';
                     else
                       s := '{\an3}';
                     end;
        end;
      end
      else if VAlign <> svaBottom then
      begin
        case VAlign of
          svaCenter : s := '{\an5}';
          svaTop    : s := '{\an8}';
        else
          s := '{\an2}';
        end;
      end;

      if frmMain.actShowActorOnPreview.Checked and not Actor.IsEmpty then
        Result := '[' + Actor + '] ' + Result;

      if not s.IsEmpty then
        Result := s + Result + '{\an0}';
    end;
end;

// -----------------------------------------------------------------------------

procedure InsertMemoText(const AText: String; const AVSTLoop: Boolean = True);
var
  Memo : TUWMemo;
begin
  // the transcription is kept hidden in the other views
  if (Workspace.ViewMode <> vmTranscription) or not Assigned(Workspace.Transcription.Memo) then
  begin
    Memo := GetMemoFocused;
    if Memo <> NIL then
      Memo.SelText := AText
    else
      VSTDoLoop(frmMain.VST, @ApplyUnicodeChar, dlSelected, True, True);
  end
  else
  begin
    TranscriptionInsertText(AText);
  end;
end;

// -----------------------------------------------------------------------------

procedure SetTag(const Tag, TagFormat: String; const Len: Integer);
var
  Memo : TUWMemo;
  i, l : Integer;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then Exit;

  i := Memo.SelStart;
  l := Memo.SelLength;
  if Memo.SelText <> '' then
    Memo.SelText := Format(TagFormat, [Tag, Memo.SelText, Tag])
  else
    Memo.Text := Format(TagFormat, [Tag, Memo.Text, Tag]);

  Memo.SelStart  := i+Len;
  Memo.SelLength := l;
end;

// -----------------------------------------------------------------------------

procedure SetTextTag(const Tag: String);
begin
  SetTag(Tag, '{\%s1}%s{\%s0}', 5);
end;

// -----------------------------------------------------------------------------

procedure SetTextCustomTag(const Tag: String);
begin
  SetTag(Tag, '%s%s%s', Tag.Length);
end;

// -----------------------------------------------------------------------------

procedure SetTextQuotes;
var
  Memo : TUWMemo;
  st   : TQuoteStyle;
  i, l : Integer;
begin
  // quotation marks with the quote style of the settings
  Memo := GetMemoFocused;
  if Memo = NIL then Exit;

  if (AppOptions.QuoteStyle < 0) or (AppOptions.QuoteStyle > High(QuoteStyles)) then
    st := QuoteStyles[0]
  else
    st := QuoteStyles[AppOptions.QuoteStyle];

  i := Memo.SelStart;
  l := Memo.SelLength;
  if Memo.SelText <> '' then
    Memo.SelText := st.DOpen + Memo.SelText + st.DClose
  else
    Memo.Text := st.DOpen + Memo.Text + st.DClose;

  Memo.SelStart  := i + UTF8Length(st.DOpen);
  Memo.SelLength := l;
end;

// -----------------------------------------------------------------------------

procedure SetTextTagColor(const HexColor: String);
var
  Memo : TUWMemo;
  i    : Integer;
begin
  Memo := GetMemoFocused;
  if Memo = NIL then Exit;

  i := Memo.SelStart;
  if Memo.SelText <> '' then
    Memo.SelText := Format('{\%s&%s&}%s{\%s}', [tst_Color, HexColor, Memo.SelText, tst_Color])
  else
    Memo.Text := Format('{\%s&%s&}%s{\%s}', [tst_Color, HexColor, Memo.Text, tst_Color]);

  Memo.SelStart := i+12;
end;

// -----------------------------------------------------------------------------

procedure SetAlignTo(const AAlign: TSubtitleHAlign);
var
  p: PUWSubtitleItem;
begin
  with frmMain do
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyAlign, dlSelected, True, True)
    else
    begin
      p := Subtitles.ItemPointer[VSTFocusedNode(VST)];
      if Assigned(p) then
      begin
        p^.Align := AAlign;
        SubtitleChanged(True, True);
      end;
    end;
end;

// -----------------------------------------------------------------------------

procedure SetVAlignTo(const AVAlign: TSubtitleVAlign);
var
  p: PUWSubtitleItem;
begin
  with frmMain do
    if GetMemoFocused = NIL then
      VSTDoLoop(VST, @ApplyVAlign, dlSelected, True, True)
    else
    begin
      p := Subtitles.ItemPointer[VSTFocusedNode(VST)];
      if Assigned(p) then
      begin
        p^.VAlign := AVAlign;
        SubtitleChanged(True, True);
      end;
    end;
end;

// -----------------------------------------------------------------------------

function GetSubtitleMarkedCount: Integer;
var
  i: Integer;
begin
  Result := 0;

  for i := 0 to Subtitles.Count-1 do
    if Subtitles[i].Marked then
      Inc(Result);
end;

// -----------------------------------------------------------------------------

function GetSubtitleForcedCount: Integer;
var
  i: Integer;
begin
  Result := 0;

  for i := 0 to Subtitles.Count-1 do
    if Subtitles[i].Forced then
      Inc(Result);
end;

// -----------------------------------------------------------------------------

finalization
  FreeAndNil(MPVTrackTimer);
  FreeAndNil(MPVTrackDebounce);

// -----------------------------------------------------------------------------

end.

