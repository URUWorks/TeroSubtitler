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

unit formShiftTimes;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  UWRadioButton, UWLayout, UWTimeEdit, LCLTranslator, procTypes;

type

  { TfrmShiftTimes }

  TfrmShiftTimes = class(TForm)
    btnApply: TButton;
    btnClose: TButton;
    cboOffset: TComboBox;
    lblOffset: TLabel;
    lblScope: TLabel;
    lyoSimple1: TUWLayout;
    rbnAllTheSubtitles: TUWRadioButton;
    rbnAbsolute: TUWRadioButton;
    rbnFromTheSelectedSubtitle: TUWRadioButton;
    rbnRelative: TUWRadioButton;
    rbnOnlySelectedSubtitles: TUWRadioButton;
    tedOffset: TUWTimeEdit;
    lyoMode: TUWLayout;
    procedure btnApplyClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private

  public

  end;

var
  frmShiftTimes: TfrmShiftTimes;

// ADelta up to the minimum pause with the entries that don't move (also for
// Set delay)
function LimitShiftDelta(const ADelta: Integer; const ASelection: TVSTDoLoopSelection): Integer;

// -----------------------------------------------------------------------------

implementation

uses
  procVST, procWorkspace, procSubtitle, procColorTheme, formMain,
  UWSubtitles.Utils, UWSubtitleAPI, procMPV, LCLIntf, LCLType, Math,
  laz.VirtualTrees;

{$R *.lfm}

// -----------------------------------------------------------------------------

var
  // the shift of every entry, the same for all of them (absolute or relative
  // to the video), limited by LimitShiftDelta
  ShiftDelta: Integer = 0;

// -----------------------------------------------------------------------------

procedure ApplyTimeOffset(const Item: PUWSubtitleItem; const Index: Integer);
var
  it, ft: Integer;
begin
  ShiftTime(Item^.InitialTime, Item^.FinalTime, ShiftDelta, it, ft);
  SetSubtitleTimes(Index, it, ft, False, False);
end;

// -----------------------------------------------------------------------------

// The entries that move stop at the minimum pause of the convention with the
// ones that don't move (tester list of 31/12: with several entries selected,
// "Only selected entries" put them over the next/previous ones; with one entry
// "From the selected entry" moves the following ones too, so it didn't happen).
// The same as VSTShiftSelectedTimes, Shift + arrows and dragging in the
// timeline. An entry already inside the pause can't get closer.
function LimitShiftDelta(const ADelta: Integer; const ASelection: TVSTDoLoopSelection): Integer;
var
  i, First, Gap: Integer;
  Moves: array of Boolean;
  Node: PVirtualNode;
begin
  Result := ADelta;
  if (ADelta = 0) or (ASelection = dlAll) or (Subtitles.Count < 2) then Exit;

  Moves := NIL;
  SetLength(Moves, Subtitles.Count);
  if ASelection = dlCurrentToLast then
  begin
    First := EnsureRange(VSTFocusedNode(frmMain.VST), 0, Subtitles.Count-1);
    for i := First to Subtitles.Count-1 do Moves[i] := True;
  end
  else
  begin
    Node := frmMain.VST.GetFirstSelected;
    while Assigned(Node) do
    begin
      if Subtitles.ValidIndex(Node^.Index) then Moves[Node^.Index] := True;
      Node := frmMain.VST.GetNextSelected(Node);
    end;
  end;

  Gap := GetDefPause;
  for i := 0 to Subtitles.Count-1 do
    if Moves[i] then
    begin
      if (Result < 0) and (i > 0) and not Moves[i-1] then
        Result := Max(Result, Min(Subtitles[i-1].FinalTime + Gap - Subtitles[i].InitialTime, 0));
      if (Result > 0) and (i < Subtitles.Count-1) and not Moves[i+1] then
        Result := Min(Result, Max(Subtitles[i+1].InitialTime - Gap - Subtitles[i].FinalTime, 0));
    end;
end;

// -----------------------------------------------------------------------------

{ TfrmShiftTimes }

// -----------------------------------------------------------------------------

procedure TfrmShiftTimes.FormCreate(Sender: TObject);
begin
  tedOffset.FPS      := GetFPS;
  tedOffset.TimeMode := GetTimeEditMode;

  if frmMain.MPV.Core.IsMediaLoaded then
    rbnRelative.Checked := True
  else
  begin
    rbnAbsolute.Checked := True;
    rbnRelative.Enabled := False;
  end;

  if (frmMain.VST.SelectedCount = 1) then
    rbnFromTheSelectedSubtitle.Checked := True
  else if (frmMain.VST.SelectedCount > 1) then
    rbnOnlySelectedSubtitles.Checked := True
  else
    rbnAllTheSubtitles.Checked := True;

  {$IFNDEF WINDOWS}
  PrepareCustomControls(Self);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TfrmShiftTimes.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  frmShiftTimes := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmShiftTimes.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmShiftTimes.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmShiftTimes.btnApplyClick(Sender: TObject);
var
  SelLoop: TVSTDoLoopSelection;
  v: Integer;
begin
  if rbnAllTheSubtitles.Checked then
    SelLoop := dlAll
  else if rbnFromTheSelectedSubtitle.Checked then
    SelLoop := dlCurrentToLast
  else
    SelLoop := dlSelected;

  if cboOffset.ItemIndex = 0 then
    v := tedOffset.Value
  else
    v := -tedOffset.Value;

  // relative: the time typed is where the video is now
  if not rbnAbsolute.Checked then
    v := v - MPVGetEntryPosInMs;

  // Alt/Option: without limit, as in the timeline
  if ssAlt in GetKeyShiftState then
    ShiftDelta := v
  else
    ShiftDelta := LimitShiftDelta(v, SelLoop);

  if ShiftDelta <> v then Beep;
  if ShiftDelta <> 0 then
    VSTDoLoop(frmMain.VST, @ApplyTimeOffset, SelLoop, True, True);

  Close;
end;

// -----------------------------------------------------------------------------

end.

