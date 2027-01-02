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

unit formDelay;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  UWTimeEdit, UWRadioButton;

type

  { TfrmDelay }

  TfrmDelay = class(TForm)
    btnApply: TButton;
    btnClose: TButton;
    cboMode: TComboBox;
    lblScope: TLabel;
    rbnAllTheSubtitles: TUWRadioButton;
    rbnFromTheSelectedSubtitle: TUWRadioButton;
    rbnOnlySelectedSubtitles: TUWRadioButton;
    tedTime: TUWTimeEdit;
    procedure btnApplyClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private

  public

  end;

var
  frmDelay: TfrmDelay;

// -----------------------------------------------------------------------------

implementation

// -----------------------------------------------------------------------------

uses procTypes, procVST, procSubtitle, procWorkspace, UWSubtitleAPI,
  UWSubtitles.Utils, UWSystem.SysUtils, formMain, formShiftTimes, LCLIntf,
  LCLType, LCLTranslator;

var
  // the delay applied: up to the minimum pause (see btnApplyClick)
  DelayValue: Integer = 0;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmDelay }

// -----------------------------------------------------------------------------

procedure TfrmDelay.FormCreate(Sender: TObject);
begin
  tedTime.FPS := GetFPS;
  tedTime.TimeMode := GetTimeEditMode;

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

procedure TfrmDelay.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  frmDelay := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmDelay.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmDelay.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure ApplyDelay(const Item: PUWSubtitleItem; const Index: Integer);
var
  d: Integer;
begin
  with Item^, frmDelay do
  begin
    d := DelayValue;
    SetSubtitleTimes(Index, SetDelay(InitialTime, d), SetDelay(FinalTime, d), False, False);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmDelay.btnApplyClick(Sender: TObject);
var
  SelLoop: TVSTDoLoopSelection;
  d: Integer;
begin
  if tedTime.Value > 0 then
  begin
    if rbnAllTheSubtitles.Checked then
      SelLoop := dlAll
    else if rbnFromTheSelectedSubtitle.Checked then
      SelLoop := dlCurrentToLast
    else
      SelLoop := dlSelected;

    // the entries that move stop at the minimum pause with the ones that
    // don't (Alt/Option: without limit), as Shift times and the timeline
    // (tester list of 31/12: with several entries selected they went over
    // the next/previous one)
    DelayValue := iff(cboMode.ItemIndex = 0, tedTime.Value, -tedTime.Value);
    if not (ssAlt in GetKeyShiftState) then
    begin
      d := LimitShiftDelta(DelayValue, SelLoop);
      if d <> DelayValue then Beep;
      DelayValue := d;
    end;
    if DelayValue <> 0 then
      VSTDoLoop(frmMain.VST, @ApplyDelay, SelLoop, True, True);
  end;
  Close;
end;

// -----------------------------------------------------------------------------

end.

