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

unit procArrowKeys;

// [macOS] The lists (virtual trees) of the windows beeped with the arrow keys
// and Page Up/Down, Home, End (tester list of 31/12: after Start OCR of DVD
// subtitles, up/down to check the result). LCL Cocoa passes these keys to
// Cocoa before sending LM_KEYDOWN, Cocoa finds no handler for moveUp: /
// moveDown: and beeps, though the tree moves the focus afterwards. The main
// window already handled them at CN_KEYDOWN (TfrmMain.VSTWindowProc): the
// same for the trees of every window, from CheckColorTheme(Form)

{$mode ObjFPC}{$H+}

interface

uses
  Classes, Controls, Forms;

// the trees of AForm (once each); nothing on the other widgetsets
procedure FixArrowKeysBeep(const AForm: TCustomForm);

implementation

{$IFDEF LCLCocoa}
uses
  LMessages, LCLType, laz.VirtualTrees;

type
  TArrowKeysHook = class(TComponent)
  private
    FControl : TWinControl;
    FOldProc : TWndMethod;
    procedure NewProc(var TheMessage: TLMessage);
  public
    constructor CreateFor(const AControl: TWinControl);
    destructor Destroy; override;
  end;

// -----------------------------------------------------------------------------

constructor TArrowKeysHook.CreateFor(const AControl: TWinControl);
begin
  // owned by the tree: freed with it
  inherited Create(AControl);
  FControl := AControl;
  FOldProc := AControl.WindowProc;
  AControl.WindowProc := @NewProc;
end;

// -----------------------------------------------------------------------------

destructor TArrowKeysHook.Destroy;
begin
  if Assigned(FControl) and not (csDestroying in FControl.ComponentState) then
    FControl.WindowProc := FOldProc;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TArrowKeysHook.NewProc(var TheMessage: TLMessage);
var
  Msg: TLMessage;
begin
  FOldProc(TheMessage); // KeyPreview, OnKeyDown, shortcuts

  if (TheMessage.Msg = CN_KEYDOWN) and (TheMessage.Result = 0) and
    (TLMKeyDown(TheMessage).CharCode in [VK_UP, VK_DOWN, VK_LEFT, VK_RIGHT,
    VK_PRIOR, VK_NEXT, VK_HOME, VK_END]) then
  begin
    Msg := TheMessage;
    Msg.Msg := LM_KEYDOWN;
    Msg.Result := 0;
    FOldProc(Msg);
    TheMessage.Result := 1;
  end;
end;

// -----------------------------------------------------------------------------

procedure HookTrees(const AParent: TWinControl);
var
  i, j: Integer;
  c: TControl;
  Hooked: Boolean;
begin
  for i := 0 to AParent.ControlCount-1 do
  begin
    c := AParent.Controls[i];
    if c is TBaseVirtualTree then
    begin
      // once (the form can be shown again)
      Hooked := False;
      for j := 0 to c.ComponentCount-1 do
        if c.Components[j] is TArrowKeysHook then
        begin
          Hooked := True;
          Break;
        end;
      if not Hooked then
        TArrowKeysHook.CreateFor(TWinControl(c));
    end
    else if c is TWinControl then
      HookTrees(TWinControl(c));
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure FixArrowKeysBeep(const AForm: TCustomForm);
begin
  {$IFDEF LCLCocoa}
  if Assigned(AForm) then HookTrees(AForm);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

end.
