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

unit procMacWindowPath;

{$mode objfpc}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}

interface

procedure MacWindowPathInstall;

// -----------------------------------------------------------------------------

implementation

// LCL Cocoa gives every window with a title bar icon (bsSingle, bsSizeable)
// the app bundle as its represented URL, so right-clicking (or Cmd+clicking)
// the title of any window showed the path of the app (Tero Subtitler >
// Applications > Macintosh HD), and choosing it did nothing. Only the main
// window represents a file (the project or the subtitle, see SetCaption in
// procWorkspace):
// the others have none, each time they are shown. (The setting that stops
// it in LCL Cocoa has another name in each Lazarus version.)

{$IFDEF LCLCocoa}
uses
  Classes, Forms, CocoaAll;

type
  TMacWindowPath = class
    procedure FormVisibleChanged(Sender: TObject; AForm: TCustomForm);
    procedure ActiveFormChanged(Sender: TObject; AForm: TCustomForm);
    procedure ClearAsync(Data: PtrInt);
  end;

var
  Fix: TMacWindowPath = NIL;

// -----------------------------------------------------------------------------

procedure ClearPath(const AForm: TCustomForm);
var
  win: NSWindow;
begin
  if (AForm = NIL) or (AForm = Application.MainForm) or
    not AForm.HandleAllocated then Exit;
  try
    win := NSView(AForm.Handle).window;
    if Assigned(win) and Assigned(win.representedURL) then
      win.setRepresentedURL(NIL);
  except
  end;
end;

// -----------------------------------------------------------------------------

// Visible changes before LCL creates the window of a form shown for the first
// time (its handle didn't exist yet, so the path stayed: tester list of
// 31/12), and LCL Cocoa sets the path again when the border style or icons
// change. So it's cleared again once the window is there, and every time a
// window becomes the active one.

procedure TMacWindowPath.FormVisibleChanged(Sender: TObject; AForm: TCustomForm);
begin
  if (AForm = NIL) or not AForm.Visible or (AForm = Application.MainForm) then Exit;
  ClearPath(AForm);
  Application.QueueAsyncCall(@ClearAsync, PtrInt(AForm));
end;

// -----------------------------------------------------------------------------

procedure TMacWindowPath.ActiveFormChanged(Sender: TObject; AForm: TCustomForm);
begin
  ClearPath(AForm);
end;

// -----------------------------------------------------------------------------

procedure TMacWindowPath.ClearAsync(Data: PtrInt);
var
  i: Integer;
begin
  // the form may have been closed and freed meanwhile
  for i := 0 to Screen.CustomFormCount-1 do
    if PtrInt(Screen.CustomForms[i]) = Data then
    begin
      ClearPath(Screen.CustomForms[i]);
      Break;
    end;
end;

// -----------------------------------------------------------------------------

procedure MacWindowPathInstall;
begin
  if Fix <> NIL then Exit;
  Fix := TMacWindowPath.Create;
  Screen.AddHandlerFormVisibleChanged(@Fix.FormVisibleChanged);
  Screen.AddHandlerActiveFormChanged(@Fix.ActiveFormChanged);
end;

// -----------------------------------------------------------------------------

finalization
  if Fix <> NIL then
  begin
    if Screen <> NIL then
    begin
      Screen.RemoveHandlerFormVisibleChanged(@Fix.FormVisibleChanged);
      Screen.RemoveHandlerActiveFormChanged(@Fix.ActiveFormChanged);
    end;
    if Application <> NIL then Application.RemoveAsyncCalls(Fix);
    Fix.Free;
  end;

{$ELSE}

procedure MacWindowPathInstall;
begin
end;

{$ENDIF}

// -----------------------------------------------------------------------------

end.
