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

unit procTextEditMenu;

// Undo, Redo, Cut, Copy, Paste and Select all for a text field of a modal
// dialog (Notes...). [macOS] Cocoa shows no right-click menu for a memo
// without a PopupMenu, and while a modal window is shown the main menu is
// disabled, so Cmd+X, C, V, A, Z and Shift+Cmd+Z did nothing either
// (tester list of 26/12)

{$mode ObjFPC}{$H+}

interface

uses
  Classes, Controls, StdCtrls, Menus, LCLType;

type

  { TTextEditMenu }

  TTextEditMenu = class(TPopupMenu)
  private
    procedure DoPopupMenu(Sender: TObject);
    procedure DoItemClick(Sender: TObject);
    function TargetEdit: TCustomEdit;
  public
    constructor Create(AOwner: TComponent); override;
  end;

// the menu of AEdit (one menu can be shared by several fields)
procedure AttachTextEditMenu(const AEdit: TCustomEdit);
// [macOS] the shortcuts of the Edit menu, in the KeyDown of AEdit: True if
// the key was one of them (and it's set to 0). False on the other systems,
// where the text field handles them itself
function TextEditKey(const AEdit: TCustomEdit; var Key: Word; const Shift: TShiftState): Boolean;

// -----------------------------------------------------------------------------

implementation

uses
  Forms, procMacTextView, formMain;

const
  tiUndo = 0; tiRedo = 1; tiCut = 2; tiCopy = 3; tiPaste = 4; tiSelectAll = 5;

// -----------------------------------------------------------------------------

procedure EditUndo(const AEdit: TCustomEdit);
begin
  {$IFDEF DARWIN}
  MacTextUndo(AEdit);
  {$ELSE}
  if AEdit.CanUndo then AEdit.Undo;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure EditRedo(const AEdit: TCustomEdit);
begin
  // only macOS has a redo for a text field
  MacTextRedo(AEdit);
end;

// -----------------------------------------------------------------------------

function EditCanUndo(const AEdit: TCustomEdit): Boolean;
begin
  {$IFDEF DARWIN}
  Result := MacTextCanUndo(AEdit);
  {$ELSE}
  Result := AEdit.CanUndo;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

{ TTextEditMenu }

// -----------------------------------------------------------------------------

constructor TTextEditMenu.Create(AOwner: TComponent);

  procedure Add(const ACaption: String; const ATag: Integer);
  var
    mnu: TMenuItem;
  begin
    mnu := TMenuItem.Create(Self);
    mnu.Caption := ACaption;
    mnu.Tag     := ATag;
    if ACaption <> '-' then mnu.OnClick := @DoItemClick;
    Items.Add(mnu);
  end;

begin
  inherited Create(AOwner);
  OnPopup := @DoPopupMenu;

  // the captions of the main menu (translated)
  if Assigned(frmMain) then
    with frmMain do
    begin
      Add(actUndo.Caption, tiUndo);
      Add(actRedo.Caption, tiRedo);
      Add('-', -1);
      Add(actCut.Caption, tiCut);
      Add(actCopy.Caption, tiCopy);
      Add(actPaste.Caption, tiPaste);
      Add('-', -1);
      Add(actSelectAll.Caption, tiSelectAll);
    end;
end;

// -----------------------------------------------------------------------------

function TTextEditMenu.TargetEdit: TCustomEdit;
begin
  if PopupComponent is TCustomEdit then
    Result := TCustomEdit(PopupComponent)
  else
    Result := NIL;
end;

// -----------------------------------------------------------------------------

procedure TTextEditMenu.DoPopupMenu(Sender: TObject);
var
  e: TCustomEdit;
  i: Integer;
  sel: Boolean;
begin
  e := TargetEdit;
  if e = NIL then Exit;
  if e.CanFocus then e.SetFocus;
  sel := e.SelLength > 0;
  for i := 0 to Items.Count-1 do
    case Items[i].Tag of
      tiUndo      : Items[i].Enabled := EditCanUndo(e);
      tiRedo      : Items[i].Enabled := MacTextCanRedo(e);
      tiCut       : Items[i].Enabled := sel and not e.ReadOnly;
      tiCopy      : Items[i].Enabled := sel;
      tiPaste     : Items[i].Enabled := not e.ReadOnly;
      tiSelectAll : Items[i].Enabled := e.Text <> '';
    end;
end;

// -----------------------------------------------------------------------------

procedure TTextEditMenu.DoItemClick(Sender: TObject);
var
  e: TCustomEdit;
begin
  e := TargetEdit;
  if e = NIL then Exit;
  case TMenuItem(Sender).Tag of
    tiUndo      : EditUndo(e);
    tiRedo      : EditRedo(e);
    tiCut       : if not e.ReadOnly then e.CutToClipboard;
    tiCopy      : e.CopyToClipboard;
    tiPaste     : if not e.ReadOnly then e.PasteFromClipboard;
    tiSelectAll : e.SelectAll;
  end;
end;

// -----------------------------------------------------------------------------

procedure AttachTextEditMenu(const AEdit: TCustomEdit);
var
  f: TCustomForm;
  i: Integer;
  m: TTextEditMenu;
begin
  if AEdit = NIL then Exit;
  // one menu for each window, owned by it
  f := GetParentForm(AEdit);
  m := NIL;
  if f <> NIL then
    for i := 0 to f.ComponentCount-1 do
      if f.Components[i] is TTextEditMenu then
      begin
        m := TTextEditMenu(f.Components[i]);
        Break;
      end;
  if m = NIL then
    m := TTextEditMenu.Create(f);
  AEdit.PopupMenu := m;
end;

// -----------------------------------------------------------------------------

function TextEditKey(const AEdit: TCustomEdit; var Key: Word; const Shift: TShiftState): Boolean;
begin
  Result := False;
  {$IFDEF DARWIN}
  if AEdit = NIL then Exit;
  if Shift = [ssMeta] then
    case Key of
      VK_Z : EditUndo(AEdit);
      VK_X : if not AEdit.ReadOnly then AEdit.CutToClipboard;
      VK_C : AEdit.CopyToClipboard;
      VK_V : if not AEdit.ReadOnly then AEdit.PasteFromClipboard;
      VK_A : AEdit.SelectAll;
    else
      Exit;
    end
  else if (Shift = [ssMeta, ssShift]) and (Key = VK_Z) then
    EditRedo(AEdit)
  else
    Exit;
  Key := 0;
  Result := True;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

end.
