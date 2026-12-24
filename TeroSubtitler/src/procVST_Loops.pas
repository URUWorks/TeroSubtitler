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

unit procVST_Loops;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Types, LCLIntf, LazUTF8,
  UWSubtitleAPI, procTypes;

procedure ApplyCheckErrors(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyCheckErrorsTimesOnly(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTextFromMemo(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTranslationFromMemo(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyText(const Item: PUWSubtitleItem; const Index: Integer; const NewSubtitleText, NewSubtitleTranslation: String; const Resent: Boolean = True);
procedure ApplyClearText(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyActor(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyStyle(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyFontBold(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyFontItalic(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyFontStrikeOut(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyFontUnderline(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyFontColor(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyFontClear(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyAddQuotationMarks(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyRemoveLeadingChar(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyAlign(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyVAlign(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTimeInitialFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTimeFinalFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTimeDurationFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTimePauseFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTimeInitialFromMPV(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySetTimeFinalFromMPV(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyUnbreakSubtitles(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyAutoBreakSubtitles(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyChangeInputFPS(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyChangeFPS(const Item: PUWSubtitleItem; const Index: Integer);
function ExtendLengthToNextTime(const Index: Integer): Integer;
function ExtendLengthToPreviousTime(const Index: Integer): Integer;
procedure ApplyExtendLengthToNext(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyExtendLengthToPrevious(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyExtendStartToShotChange(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyExtendEndToShotChange(const Item: PUWSubtitleItem; const Index: Integer);
// the new start/end of Extend start/end to shot change, or -1 when there is
// no shot change, or the previous/next entry is in the way (the action is
// greyed out then, tester list of 24/12)
function ExtendStartToShotChangeTime(const SC: TIntegerDynArray; const Index: Integer): Integer;
function ExtendEndToShotChangeTime(const SC: TIntegerDynArray; const Index: Integer): Integer;
procedure ApplyAutomaticDuration(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyDefaultPause(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyShiftTimeMore(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyShiftTimeLess(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyReverseText(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyFixRTLPunctuation(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyEndCueAddOneFrame(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyEndCueSubtractOneFrame(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplySwapTexts(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyUnicodeChar(const Item: PUWSubtitleItem; const Index: Integer);
procedure ApplyRemoveUnicodeControlChars(const Item: PUWSubtitleItem; const Index: Integer);

var
  StyleToApply: String = ''; // ApplyStyle

// -----------------------------------------------------------------------------

implementation

uses
  StrUtils, formMain, procUndo, procSubtitle, procWorkspace, procFixSubtitles,
  UWSubtitleAPI.Tags, UWSubtitles.Utils, UWSystem.TimeUtils, UWSystem.StrUtils, procConventions, procMPV;

// -----------------------------------------------------------------------------

procedure ApplyCheckErrors(const Item: PUWSubtitleItem; const Index: Integer);
begin
  Item^.ErrorType := CheckErrors(Subtitles, Index, smText, AppOptions.CommonErrors, AppOptions.Conventions, [cmTexts, cmTimes]);
  if Workspace.TranslatorMode then
    Item^.ErrorType := Item^.ErrorType + CheckErrors(Subtitles, Index, smTranslation, AppOptions.CommonErrors, AppOptions.Conventions, [cmTexts, cmTimes]);
end;

// -----------------------------------------------------------------------------

procedure ApplyCheckErrorsTimesOnly(const Item: PUWSubtitleItem; const Index: Integer);
begin
  Item^.ErrorType := CheckErrors(Subtitles, Index, smText, AppOptions.CommonErrors, AppOptions.Conventions, [cmTimes], NIL, ClearTimesErrors(Item^.ErrorType));
end;

// -----------------------------------------------------------------------------

procedure ApplySetTextFromMemo(const Item: PUWSubtitleItem; const Index: Integer);
begin
  SetSubtitleText(Index, frmMain.mmoText.Text, smText, False, frmMain.VST.SelectedCount = 1, False);
end;

// -----------------------------------------------------------------------------

procedure ApplySetTranslationFromMemo(const Item: PUWSubtitleItem; const Index: Integer);
begin
  SetSubtitleText(Index, frmMain.mmoTranslation.Text, smTranslation, False, frmMain.VST.SelectedCount = 1, False);
end;

// -----------------------------------------------------------------------------

procedure ApplyText(const Item: PUWSubtitleItem; const Index: Integer; const NewSubtitleText, NewSubtitleTranslation: String; const Resent: Boolean = True);
begin
  SetSubtitleTexts(Index, NewSubtitleText, NewSubtitleTranslation, False, False, Resent);
end;

// -----------------------------------------------------------------------------

procedure ApplyClearText(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, '', '', False);
end;

// -----------------------------------------------------------------------------

procedure ApplyActor(const Item: PUWSubtitleItem; const Index: Integer);
begin
  UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index]);

  with frmMain do
    Item^.Actor := cboActor.Text;
end;

// -----------------------------------------------------------------------------

// the style chosen in the styles editor (formStyles)
procedure ApplyStyle(const Item: PUWSubtitleItem; const Index: Integer);
begin
  if Item^.Style = StyleToApply then Exit;

  UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index]);
  Item^.Style := StyleToApply;
end;

// -----------------------------------------------------------------------------

function ApplyTag(const Text: String; const Tag: Char): String;
var
  sTag, eTag: String;
begin
  if Text <> '' then
  begin
    sTag := tst_StartTag + '\' + Tag + '1' + tst_EndTag;
    eTag := tst_StartTag + '\' + Tag + '0' + tst_EndTag;

    if AnsiStartsText(sTag, Text) and AnsiEndsText(eTag, Text) then
      Result := Copy(Text, Length(sTag)+1, Length(Text) - (Length(sTag)+Length(eTag)))
    else
    begin
      Result := UTF8StringReplace(Text,sTag,'',[rfReplaceAll,rfIgnoreCase]);
      Result := UTF8StringReplace(Result,eTag,'',[rfReplaceAll,rfIgnoreCase]);
      Result := sTag + Result + eTag;
    end;
  end
  else
    Result := '';
end;

// -----------------------------------------------------------------------------

function ApplyTagColor(const Text: String; const Color: String): String;
begin
  if Text <> '' then
    Result := Format('%s\%s&%s&%s%s%s\%s%s',
      [tst_StartTag, tst_Color, Color, tst_EndTag, Text, tst_StartTag, tst_Color, tst_EndTag])
  else
    Result := '';
end;

// -----------------------------------------------------------------------------

function ApplyCustomTag(const Text: String; const Tag: String): String;
begin
  if Text <> '' then
    Result := Format('%s%s%s', [Tag, Text, Tag])
  else
    Result := '';
end;

// -----------------------------------------------------------------------------

procedure ApplyFontBold(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, ApplyTag(Text, tst_Bold), ApplyTag(Translation, tst_Bold), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyFontItalic(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, ApplyTag(Text, tst_Italic), ApplyTag(Translation, tst_Italic), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyFontStrikeOut(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, ApplyTag(Text, tst_StrikeOut), ApplyTag(Translation, tst_StrikeOut), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyFontUnderline(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, ApplyTag(Text, tst_Underline), ApplyTag(Translation, tst_Underline), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyFontColor(const Item: PUWSubtitleItem; const Index: Integer);
var
  AColor: String;
begin
  with frmMain, SubtitleInfo do
    AColor := Format('%s%s%s', [IntToHex(LCLIntf.GetBValue(LastSubtitle.Color), 2),
               IntToHex(LCLIntf.GetGValue(LastSubtitle.Color), 2),
               IntToHex(LCLIntf.GetRValue(LastSubtitle.Color), 2)]);

  with Item^ do
    ApplyText(Item, Index, ApplyTagColor(Text, AColor), ApplyTagColor(Translation, AColor), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyFontClear(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, RemoveTSTags(Text), RemoveTSTags(Translation), False);
end;

// -----------------------------------------------------------------------------

function ApplyQuotes(const Text: String): String;
var
  st: TQuoteStyle;
begin
  // with the quote style of the settings
  if (AppOptions.QuoteStyle < 0) or (AppOptions.QuoteStyle > High(QuoteStyles)) then
    st := QuoteStyles[0]
  else
    st := QuoteStyles[AppOptions.QuoteStyle];

  if Text <> '' then
    Result := st.DOpen + Text + st.DClose
  else
    Result := '';
end;

// -----------------------------------------------------------------------------

procedure ApplyAddQuotationMarks(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, ApplyQuotes(Text), ApplyQuotes(Translation), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyRemoveLeadingChar(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, RemoveLeadingChar(Text,['-'],[' ']), RemoveLeadingChar(Translation,['-'],[' ']), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyAlign(const Item: PUWSubtitleItem; const Index: Integer);
begin
  UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index]);

  with frmMain do
    if actAlignToLeft.Checked then
      Item^.Align := shaLeft
    else if actAlignToCenter.Checked then
      Item^.Align := shaCenter
    else if actAlignToRight.Checked then
      Item^.Align := shaRight
    else
      Item^.Align := shaNone;
end;

// -----------------------------------------------------------------------------

procedure ApplyVAlign(const Item: PUWSubtitleItem; const Index: Integer);
begin
  UndoInstance.AddUndo(utSubtitleChange, Index, Subtitles[Index]);

  with frmMain do
    if actVAlignToMiddle.Checked then
      Item^.VAlign := svaCenter
    else if actVAlignToTop.Checked then
      Item^.VAlign := svaTop
    else
      Item^.VAlign := svaBottom;
end;

// -----------------------------------------------------------------------------

procedure ApplySetTimeInitialFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with frmMain do
    SetSubtitleTime(Index, tedInitial.Value, tedInitial.Tag);
end;

// -----------------------------------------------------------------------------

procedure ApplySetTimeFinalFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with frmMain do
    SetSubtitleTime(Index, tedFinal.Value, tedFinal.Tag);
end;

// -----------------------------------------------------------------------------

procedure ApplySetTimeDurationFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with frmMain do
    SetSubtitleTime(Index, tedDuration.Value, tedDuration.Tag);
end;

// -----------------------------------------------------------------------------

procedure ApplySetTimePauseFromSpin(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with frmMain do
    SetSubtitleTime(Index, tedPause.Value, tedPause.Tag);
end;

// -----------------------------------------------------------------------------

procedure ApplySetTimeInitialFromMPV(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with frmMain do
    SetSubtitleTime(Index, MPVGetEntryPosInMs, tedInitial.Tag);
end;

// -----------------------------------------------------------------------------

procedure ApplySetTimeFinalFromMPV(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with frmMain do
    SetSubtitleTime(Index, MPVGetEntryPosInMs, tedFinal.Tag);
end;

// -----------------------------------------------------------------------------

procedure ApplyUnbreakSubtitles(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, UnbreakSubtitles(Text), UnbreakSubtitles(Translation), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyAutoBreakSubtitles(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^, AppOptions.Conventions do
    ApplyText(Item, Index, AutoBreakSubtitle(Text, GetAutoBreakCPL(AppOptions.Conventions, Text)), AutoBreakSubtitle(Translation, GetAutoBreakCPL(AppOptions.Conventions, Translation)), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyChangeInputFPS(const Item: PUWSubtitleItem; const Index: Integer);
var
  it, ft : Integer;
begin
  //UndoInstance.AddUndo(utSubtitleChange, Index, Item^, False, False);
  with Item^ do
  begin
    it          := TimeToFrames(InitialTime, GetInputFPS);
    ft          := TimeToFrames(FinalTime, GetInputFPS);
    InitialTime := FramesToTime(it, Workspace.FPS.InputFPS.FPS);
    FinalTime   := FramesToTime(ft, Workspace.FPS.InputFPS.FPS);
  end;
end;

// -----------------------------------------------------------------------------

procedure ApplyChangeFPS(const Item: PUWSubtitleItem; const Index: Integer);
var
  it, ft : Integer;
begin
  //UndoInstance.AddUndo(utSubtitleChange, Index, Item^, False, False);
  with Item^ do
  begin
    it          := TimeToFrames(InitialTime, Workspace.FPS.OutputFPS.FPS);
    ft          := TimeToFrames(FinalTime, Workspace.FPS.OutputFPS.FPS);
    InitialTime := FramesToTime(it, GetFPS);
    FinalTime   := FramesToTime(ft, GetFPS);
  end;
end;

// -----------------------------------------------------------------------------

// The new end of "Extend final time to next" and the new start of "Extend
// initial time to previous" (minimum gap of the profile, on a frame in
// frames mode), or -1 when the entry is already there, has no neighbour or
// would end before it starts: then the action is greyed out (tester list of
// 16/12) and does nothing
function ExtendLengthToNextTime(const Index: Integer): Integer;
begin
  Result := -1;
  if not Subtitles.ValidIndex(Index) or not Subtitles.ValidIndex(Index+1) then Exit;
  Result := SnapTimeToFrame(Integer(Subtitles[Index+1].InitialTime) - GetDefPause);
  if (Result = Integer(Subtitles[Index].FinalTime)) or (Result <= Integer(Subtitles[Index].InitialTime)) then
    Result := -1;
end;

// -----------------------------------------------------------------------------

function ExtendLengthToPreviousTime(const Index: Integer): Integer;
begin
  Result := -1;
  if not Subtitles.ValidIndex(Index) or (Index = 0) then Exit;
  Result := SnapTimeToFrame(Integer(Subtitles[Index-1].FinalTime) + GetDefPause);
  if (Result = Integer(Subtitles[Index].InitialTime)) or (Result >= Integer(Subtitles[Index].FinalTime)) then
    Result := -1;
end;

// -----------------------------------------------------------------------------

procedure ApplyExtendLengthToNext(const Item: PUWSubtitleItem; const Index: Integer);
var
  NewTime: Integer;
begin
  NewTime := ExtendLengthToNextTime(Index);
  if NewTime >= 0 then
    SetSubtitleTime(Index, NewTime, frmMain.tedFinal.Tag, False, False);
end;

// -----------------------------------------------------------------------------

procedure ApplyExtendLengthToPrevious(const Item: PUWSubtitleItem; const Index: Integer);
var
  NewTime: Integer;
begin
  NewTime := ExtendLengthToPreviousTime(Index);
  if NewTime >= 0 then
    SetSubtitleTime(Index, NewTime, frmMain.tedInitial.Tag, False, False);
end;

// -----------------------------------------------------------------------------

// Extend start/end to shot change: the start goes back to the previous shot
// change (+ in cue of the profile) and the end forward to the next one
// (- out cue), as Fix Subtitles snaps them. Not over the previous/next entry
// (min gap): then the entry is left as it is.

function ExtendStartToShotChangeTime(const SC: TIntegerDynArray; const Index: Integer): Integer;
var
  k, InCue, MinTime: Integer;
begin
  Result := -1;
  if (Length(SC) = 0) or not Subtitles.ValidIndex(Index) then Exit;

  InCue := FramesToTime(AppOptions.Conventions.ShotcutInCues, Workspace.FPS.OutputFPS.FPS);
  if Index > 0 then
    MinTime := Subtitles[Index-1].FinalTime + GetDefPause
  else
    MinTime := 0;

  for k := High(SC) downto 0 do
    if (SC[k] + InCue) < Subtitles[Index].InitialTime then
    begin
      Result := SC[k] + InCue;
      Break;
    end;

  if (Result < MinTime) or (Result = Subtitles[Index].InitialTime) then
    Result := -1;
end;

// -----------------------------------------------------------------------------

function ExtendEndToShotChangeTime(const SC: TIntegerDynArray; const Index: Integer): Integer;
var
  k, OutCue, MaxTime: Integer;
begin
  Result := -1;
  if (Length(SC) = 0) or not Subtitles.ValidIndex(Index) then Exit;

  OutCue := FramesToTime(AppOptions.Conventions.ShotcutOutCues, Workspace.FPS.OutputFPS.FPS);
  if Index < (Subtitles.Count-1) then
    MaxTime := Subtitles[Index+1].InitialTime - GetDefPause
  else
    MaxTime := MaxInt;

  for k := 0 to High(SC) do
    if (SC[k] - OutCue) > Subtitles[Index].FinalTime then
    begin
      Result := SC[k] - OutCue;
      Break;
    end;

  if (Result <= 0) or (Result > MaxTime) or (Result = Subtitles[Index].FinalTime) then
    Result := -1;
end;

// -----------------------------------------------------------------------------

procedure ApplyExtendStartToShotChange(const Item: PUWSubtitleItem; const Index: Integer);
var
  NewTime: Integer;
begin
  NewTime := ExtendStartToShotChangeTime(frmMain.WAVE.GetSceneChangeList, Index);
  if NewTime >= 0 then
    SetSubtitleTime(Index, NewTime, frmMain.tedInitial.Tag, False, False);
end;

// -----------------------------------------------------------------------------

procedure ApplyExtendEndToShotChange(const Item: PUWSubtitleItem; const Index: Integer);
var
  NewTime: Integer;
begin
  NewTime := ExtendEndToShotChangeTime(frmMain.WAVE.GetSceneChangeList, Index);
  if NewTime >= 0 then
    SetSubtitleTime(Index, NewTime, frmMain.tedFinal.Tag, False, False);
end;

// -----------------------------------------------------------------------------

procedure ApplyAutomaticDuration(const Item: PUWSubtitleItem; const Index: Integer);
var
  NewTime: Integer;
begin
  with Subtitles[Index] do
    NewTime := InitialTime + AutomaticDurations(Text, Subtitles.Duration[Index], 60, 50, 50, TAutomaticDurationMode.dmAlwaysNew);

  if NewTime <> Subtitles[Index].FinalTime then
    SetSubtitleTime(Index, NewTime, frmMain.tedFinal.Tag);
end;

// -----------------------------------------------------------------------------

procedure ApplyDefaultPause(const Item: PUWSubtitleItem; const Index: Integer);
begin
  if Index > 0 then
  begin
    if Subtitles.Pause[Index] < GetDefPause then
      SetSubtitleTime(Index, GetDefPause, frmMain.tedPause.Tag);
  end;
end;

// -----------------------------------------------------------------------------

procedure ApplyShiftTimeMore(const Item: PUWSubtitleItem; const Index: Integer);
var
  it, ft: Integer;
begin
  with Item^ do
  begin
    ShiftTime(InitialTime, FinalTime, AppOptions.ShiftTimeMS, it, ft);
    SetSubtitleTimes(Index, it, ft, False, False);
  end;
end;

// -----------------------------------------------------------------------------

procedure ApplyShiftTimeLess(const Item: PUWSubtitleItem; const Index: Integer);
var
  it, ft: Integer;
begin
  with Item^ do
  begin
    ShiftTime(InitialTime, FinalTime, -AppOptions.ShiftTimeMS, it, ft);
    SetSubtitleTimes(Index, it, ft, False, False);
  end;
end;

// -----------------------------------------------------------------------------

procedure ApplyReverseText(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, ReverseText(Text), ReverseText(Translation), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyFixRTLPunctuation(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, FixRTLPunctuation(Text), FixRTLPunctuation(Translation), False);
end;

// -----------------------------------------------------------------------------

procedure ApplyEndCueAddOneFrame(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    SetSubtitleTime(Index, SetEndCueOneFrame(FinalTime), frmMain.tedFinal.Tag, False, False);
end;

// -----------------------------------------------------------------------------

procedure ApplyEndCueSubtractOneFrame(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    SetSubtitleTime(Index, SetEndCueOneFrame(FinalTime, True), frmMain.tedFinal.Tag, False, False);
end;

// -----------------------------------------------------------------------------

procedure ApplySwapTexts(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^ do
    ApplyText(Item, Index, Translation, Text, False);
end;

// -----------------------------------------------------------------------------

procedure ApplyUnicodeChar(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^, AppOptions do
    ApplyText(Item, Index, LastUnicodeChar + ' ' + Text, LastUnicodeChar + ' ' + Translation, False);
end;

// -----------------------------------------------------------------------------

procedure ApplyRemoveUnicodeControlChars(const Item: PUWSubtitleItem; const Index: Integer);
begin
  with Item^, AppOptions do
    ApplyText(Item, Index, RemoveUnicodeControlChars(Text), RemoveUnicodeControlChars(Translation), False);
end;

// -----------------------------------------------------------------------------

end.

