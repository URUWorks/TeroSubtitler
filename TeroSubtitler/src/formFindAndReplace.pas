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

unit formFindAndReplace;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  LCLType, UWCheckBox, UWRadioButton, LCLTranslator, procTypes, Menus;

type

  { TfrmFindAndReplace }

  TfrmFindAndReplace = class(TForm)
    btnClose: TButton;
    btnFind: TButton;
    btnReplace: TButton;
    btnFindNext: TButton;
    btnReplaceAll: TButton;
    btnFindPrev: TButton;
    chkCaseSensitive: TUWCheckBox;
    chkPreserveCaseOnReplace: TUWCheckBox;
    chkRegularExpression: TUWCheckBox;
    chkWholeWord: TUWCheckBox;
    chkReplaceWith: TUWCheckBox;
    lblOptions: TLabel;
    lblScope: TLabel;
    lblSource: TLabel;
    lblTextToFind: TLabel;
    mmoTextToFind: TMemo;
    mmoReplaceWith: TMemo;
    pnlLocation: TPanel;
    pnlScope: TPanel;
    rbnText: TUWRadioButton;
    rbnAllTheSubtitles: TUWRadioButton;
    rbnFromTheSelectedSubtitle: TUWRadioButton;
    rbnTranslation: TUWRadioButton;
    rbnSearchBoth: TUWRadioButton;
    procedure btnCloseClick(Sender: TObject);
    procedure btnFindClick(Sender: TObject);
    procedure btnFindNextClick(Sender: TObject);
    procedure btnFindPrevClick(Sender: TObject);
    procedure btnReplaceAllClick(Sender: TObject);
    procedure btnReplaceClick(Sender: TObject);
    procedure chkReplaceWithChange(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure mmoReplaceWithKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure mmoTextToFindKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
  private
    FPopup: TPopupMenu;
    procedure CreateTextPopup;
    procedure PopupPopup(Sender: TObject);
    procedure PopupItemClick(Sender: TObject);
    {$IFDEF DARWIN}
    function TextUndoKey(const AMemo: TMemo; var Key: Word; const Shift: TShiftState): Boolean;
    {$ENDIF}
  public
    function FindSource: TFindSource;
  end;

var
  frmFindAndReplace: TfrmFindAndReplace;

// -----------------------------------------------------------------------------

implementation

uses procVST, procWorkspace, procConfig, procMacTextView, formMain;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

function FindModeFromBoolean(const AFromBegining: Boolean): TFindMode;
begin
  if AFromBegining then
    Result := fmBegin
  else
    Result := fmCurrent;
end;

// -----------------------------------------------------------------------------

{ TfrmFindAndReplace }

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.FormCreate(Sender: TObject);
begin
  chkReplaceWithChange(Sender);

  if (frmMain.VST.SelectedCount = 1) then
    rbnFromTheSelectedSubtitle.Checked := True
  else
    rbnAllTheSubtitles.Checked := True;

  rbnSearchBoth.Checked := True;

  {$IFNDEF WINDOWS}
  PrepareCustomControls(Self);
  {$ENDIF}

  {$IFDEF DARWIN}
  CreateTextPopup;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// [macOS] the text boxes had no right-click menu (Cocoa shows none for a memo
// without a PopupMenu): Undo, Redo, Cut, Copy, Paste and Select all, with
// the captions of the main menu
const
  piUndo = 0; piRedo = 1; piCut = 2; piCopy = 3; piPaste = 4; piSelectAll = 6;

procedure TfrmFindAndReplace.CreateTextPopup;

  procedure Add(const ACaption: String; const ATag: Integer);
  var
    mnu: TMenuItem;
  begin
    mnu := TMenuItem.Create(FPopup);
    mnu.Caption := ACaption;
    mnu.Tag     := ATag;
    if ACaption <> '-' then mnu.OnClick := @PopupItemClick;
    FPopup.Items.Add(mnu);
  end;

begin
  FPopup := TPopupMenu.Create(Self);
  FPopup.OnPopup := @PopupPopup;
  with frmMain do
  begin
    Add(actUndo.Caption, piUndo);
    Add(actRedo.Caption, piRedo);
    Add('-', -1);
    Add(actCut.Caption, piCut);
    Add(actCopy.Caption, piCopy);
    Add(actPaste.Caption, piPaste);
    Add('-', -1);
    Add(actSelectAll.Caption, piSelectAll);
  end;
  mmoTextToFind.PopupMenu  := FPopup;
  mmoReplaceWith.PopupMenu := FPopup;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.PopupPopup(Sender: TObject);
var
  m: TMemo;
  i: Integer;
  sel: Boolean;
begin
  if not (FPopup.PopupComponent is TMemo) then Exit;
  m := TMemo(FPopup.PopupComponent);
  if m.CanFocus then m.SetFocus;
  sel := m.SelLength > 0;
  for i := 0 to FPopup.Items.Count-1 do
    case FPopup.Items[i].Tag of
      piUndo      : FPopup.Items[i].Enabled := MacTextCanUndo(m);
      piRedo      : FPopup.Items[i].Enabled := MacTextCanRedo(m);
      piCut       : FPopup.Items[i].Enabled := sel and not m.ReadOnly;
      piCopy      : FPopup.Items[i].Enabled := sel;
      piPaste     : FPopup.Items[i].Enabled := not m.ReadOnly;
      piSelectAll : FPopup.Items[i].Enabled := m.Text <> '';
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.PopupItemClick(Sender: TObject);
var
  m: TMemo;
begin
  if not (FPopup.PopupComponent is TMemo) then Exit;
  m := TMemo(FPopup.PopupComponent);
  case TMenuItem(Sender).Tag of
    piUndo      : MacTextUndo(m);
    piRedo      : MacTextRedo(m);
    piCut       : m.CutToClipboard;
    piCopy      : m.CopyToClipboard;
    piPaste     : m.PasteFromClipboard;
    piSelectAll : m.SelectAll;
  end;
end;

// -----------------------------------------------------------------------------

{$IFDEF DARWIN}
// Cmd+Z and Shift+Cmd+Z when the main menu didn't take them: its Undo and Redo
// are disabled if there is nothing to undo in the entries
function TfrmFindAndReplace.TextUndoKey(const AMemo: TMemo; var Key: Word;
  const Shift: TShiftState): Boolean;
begin
  Result := (Key = VK_Z) and ((Shift = [ssMeta]) or (Shift = [ssMeta, ssShift]));
  if not Result then Exit;
  Key := 0;
  if ssShift in Shift then
    MacTextRedo(AMemo)
  else
    MacTextUndo(AMemo);
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  SaveFormSettings(Self, Format('%d,%d,%d,%d', [chkCaseSensitive.Checked.ToInteger, chkPreserveCaseOnReplace.Checked.ToInteger, chkWholeWord.Checked.ToInteger, chkRegularExpression.Checked.ToInteger]));

  CloseAction := caFree;
  frmFindAndReplace := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.FormShow(Sender: TObject);
var
  s: String;
  AParamArray: TStringArray;
begin
  CheckColorTheme(Self);

  //I did not understand why these do not get their values from the IDE
  pnlLocation.Color := Color;
  pnlScope.Color := Color;
  pnlLocation.BevelColor := Color;
  pnlScope.BevelColor := Color;

  s := LoadFormSettings(Self);
  if not s.IsEmpty then
  begin
    AParamArray := s.Split(',');
    if Length(AParamArray) = 4 then
    begin
      chkCaseSensitive.Checked := AParamArray[0].ToBoolean;
      chkPreserveCaseOnReplace.Checked := AParamArray[1].ToBoolean;
      chkWholeWord.Checked := AParamArray[2].ToBoolean;
      chkRegularExpression.Checked := AParamArray[3].ToBoolean;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.mmoTextToFindKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
begin
  {$IFDEF DARWIN}
  if TextUndoKey(TMemo(Sender), Key, Shift) then Exit;
  {$ENDIF}
  if (Key = VK_RETURN) and (Shift = []) then
  begin
    Key := 0;
    btnFind.Click;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.mmoReplaceWithKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
begin
  {$IFDEF DARWIN}
  if TextUndoKey(TMemo(Sender), Key, Shift) then Exit;
  {$ENDIF}
  if (Key = VK_RETURN) and (Shift = []) then
  begin
    Key := 0;
    btnReplace.Click;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.chkReplaceWithChange(Sender: TObject);
begin
  with chkReplaceWith do
  begin
    mmoReplaceWith.Enabled := Checked;

    btnReplaceAll.Top      := btnClose.Top;  //NOTE: btnReplaceAll.Top := does NOT work properly in GTK if set any other place
    btnReplace.Top         := btnClose.Top;
    btnReplaceAll.Visible  := Checked;
    btnReplace.Visible     := Checked;
    btnFindNext.Visible    := not Checked;
    btnFind.Visible        := not Checked;
    btnFindPrev.Visible    := not Checked;
  end;
end;

// -----------------------------------------------------------------------------

function TfrmFindAndReplace.FindSource: TFindSource;
begin
  Result := fsTextAndTranslation;
  // Find next/previous (F3) with the window closed: it was read from NIL
  if frmFindAndReplace = NIL then Exit;
  if frmFindAndReplace.rbnText.Checked then exit (fsText);
  if frmFindAndReplace.rbnTranslation.Checked then exit (fsTranslation);
end;

procedure TfrmFindAndReplace.btnFindClick(Sender: TObject);
begin
  VSTFind(mmoTextToFind.Text, chkCaseSensitive.Checked, fmBegin, FindSource, False, '',
    False, False, chkWholeWord.Checked, chkRegularExpression.Checked);
  //Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.btnFindNextClick(Sender: TObject);
begin
  VSTFindNext(chkCaseSensitive.Checked, chkWholeWord.Checked, chkRegularExpression.Checked);
  //Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.btnFindPrevClick(Sender: TObject);
begin
  VSTFindPrevious(chkCaseSensitive.Checked, chkWholeWord.Checked, chkRegularExpression.Checked);
  //Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.btnReplaceAllClick(Sender: TObject);
begin
  VSTFind(mmoTextToFind.Text, chkCaseSensitive.Checked, FindModeFromBoolean(rbnAllTheSubtitles.Checked), FindSource,
    True, mmoReplaceWith.Text, True, chkPreserveCaseOnReplace.Checked, chkWholeWord.Checked, chkRegularExpression.Checked);

  //Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmFindAndReplace.btnReplaceClick(Sender: TObject);
begin
  VSTFind(mmoTextToFind.Text, chkCaseSensitive.Checked, FindModeFromBoolean(rbnAllTheSubtitles.Checked), FindSource,
    True, mmoReplaceWith.Text, False, chkPreserveCaseOnReplace.Checked, chkRegularExpression.Checked);

  //Close;
end;

// -----------------------------------------------------------------------------

end.

