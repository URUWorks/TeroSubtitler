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
  end;

var
  Fix: TMacWindowPath = NIL;

// -----------------------------------------------------------------------------

procedure TMacWindowPath.FormVisibleChanged(Sender: TObject; AForm: TCustomForm);
var
  win: NSWindow;
begin
  if (AForm = NIL) or not AForm.Visible or not AForm.HandleAllocated or
    (AForm = Application.MainForm) then Exit;
  try
    win := NSView(AForm.Handle).window;
    if Assigned(win) then win.setRepresentedURL(NIL);
  except
  end;
end;

// -----------------------------------------------------------------------------

procedure MacWindowPathInstall;
begin
  if Fix <> NIL then Exit;
  Fix := TMacWindowPath.Create;
  Screen.AddHandlerFormVisibleChanged(@Fix.FormVisibleChanged);
end;

// -----------------------------------------------------------------------------

finalization
  if Fix <> NIL then
  begin
    if Screen <> NIL then
      Screen.RemoveHandlerFormVisibleChanged(@Fix.FormVisibleChanged);
    Fix.Free;
  end;

{$ELSE}

procedure MacWindowPathInstall;
begin
end;

{$ENDIF}

// -----------------------------------------------------------------------------

end.
