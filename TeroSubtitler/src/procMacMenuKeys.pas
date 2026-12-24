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

unit procMacMenuKeys;

{$mode objfpc}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}

interface

uses
  Forms;

function MacMenuPerformKeyEquivalent: Boolean;
procedure MacMenuKeysInstall(const AForm: TCustomForm);

// -----------------------------------------------------------------------------

implementation

// Menu shortcuts through the macOS main menu.
//
// The LCL runs the action shortcuts itself (form OnShortCut, main menu and
// action lists) before Cocoa sees the key, so the top menu never flashes like
// in native apps. Passing the current key event to the main menu first makes
// NSMenu flash the top menu and select the item, which runs the same LCL
// action. If no enabled item has that shortcut, nothing changes.
//
// It's done in an application "key down before" handler, which the LCL calls
// before any shortcut check: from the form OnShortCut it was too late when a
// control has a popup menu with the same shortcuts (the memo, Cmd+C/V/X/A...).
//
// While a modal dialog is shown (the native open/save panels too), the LCL
// disables the main menu items but they keep their key equivalents. In a
// native panel the text fields edit through the standard Edit menu actions
// (selectAll:, copy:...), and a disabled Tero item with the same shortcut
// (Select all, Cmd+A) is found first and the key does nothing. So the
// standard edit shortcuts are removed from the main menu items while a modal
// is shown and restored after.
//
// The Help key (#513). The Macs have no Insert key: at its place there is Help,
// and the Insert of a PC keyboard (Kanex, Logitech...) is Help too. AppKit
// takes that key for itself before the window and LCL see it: on 10.11 it
// enters the context help mode (the "?" cursor) and on newer versions it beeps.
// The shortcuts with Ins (Insert entry, Shift+Ins Insert entry before) never
// ran. LCL lets the app see every event before Cocoa does
// (CocoaConfigApplication.events.highestHandler, called when the event is
// taken from the queue): the Help key is run as Insert in the active form
// (its shortcuts and actions, as a key down of Insert) and AppKit never gets
// it. Only for the windows of Tero: in a native panel (open/save) the key is
// left to Cocoa.
//
// Hide Tero Subtitler (Cmd+H), Hide Others and Show All. These items of the
// application menu are created by the LCL. While a modal dialog is shown
// (Waveform extraction, Settings...) the LCL disables every item of the main
// menu, these too, and their target (the item itself) doesn't say that it
// works when modal: Tero couldn't be hidden while a dialog was open (10.11
// beeps, 15 does nothing). Their target is changed to an object that works
// when modal, the application menu gets a delegate that enables them again
// every time it's opened or searched for a key (the original delegate of the
// LCL is still called), and Cmd+H / Option+Cmd+H are run directly while a
// modal is shown.

{$IFDEF DARWIN}
uses
  Classes, Controls, LCLType, LMessages, Menus, CocoaAll, CocoaConfig,
  cocoa_extra, CocoaUtils, SysUtils, procShortCut;

const
  kVK_Help = $72; // the Help key (Insert of a PC keyboard)

type

  { TMacMenuKeys }

  TMacMenuKeys = class
  public
    Form: TCustomForm;
    procedure KeyDownBefore(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure ModalBegin(Sender: TObject);
    procedure ModalEnd(Sender: TObject);
    procedure InstallAppMenu(Data: PtrInt);
    function HighestHandler(event: NSEvent): Boolean;
  end;

  { TTeroAppMenuHelper }

  TTeroAppMenuHelper = objcclass(NSObject, NSMenuDelegateProtocol)
  public
    OrigDelegate: NSObject; // the delegate of the LCL (not retained, like NSMenu does)
    procedure menuNeedsUpdate(AMenu: NSMenu); message 'menuNeedsUpdate:';
    procedure menuDidClose(AMenu: NSMenu); message 'menuDidClose:';
    procedure teroMenuTracking(notification: NSNotification); message 'teroMenuTracking:';
    procedure teroHideApp(sender: id); message 'teroHideApp:';
    procedure teroHideOthers(sender: id); message 'teroHideOthers:';
    procedure teroShowAll(sender: id); message 'teroShowAll:';
    function worksWhenModal: LCLObjCBoolean; message 'worksWhenModal';
  end;

  TSavedKeyEquivalent = record
    Item : TMenuItem;
    Key  : NSString;
  end;

var
  FMenuKeys: TMacMenuKeys = NIL;
  FSavedKeys: array of TSavedKeyEquivalent;
  FLastHelpKey: NSEvent = NIL;
  FLastHideKey: NSEvent = NIL;
  FAppMenuHelper: TTeroAppMenuHelper = NIL;

// -----------------------------------------------------------------------------

function MacMenuPerformKeyEquivalent: Boolean;
var
  Event : NSEvent;
  Menu  : NSMenu;
begin
  Result := False;
  if NSApp = NIL then Exit;

  Event := NSApp.currentEvent;
  if (Event = NIL) or (Event.type_ <> NSKeyDown) then Exit;
  // only keys with a modifier (Cmd, Ctrl, Option): plain keys are typing
  if (Event.modifierFlags and (NSCommandKeyMask or NSControlKeyMask or NSAlternateKeyMask)) = 0 then Exit;

  Menu := NSApp.mainMenu;
  if Menu = NIL then Exit;

  Result := Menu.performKeyEquivalent(Event);
end;

// -----------------------------------------------------------------------------

{ Hide/Hide Others/Show All of the application menu }

// -----------------------------------------------------------------------------

function AppSubMenu: NSMenu;
var
  Menu: NSMenu;
begin
  Result := NIL;
  if NSApp = NIL then Exit;
  Menu := NSApp.mainMenu;
  if (Menu = NIL) or (Menu.numberOfItems = 0) then Exit;
  if Menu.itemAtIndex(0).hasSubmenu then
    Result := Menu.itemAtIndex(0).submenu;
end;

// -----------------------------------------------------------------------------

function IsItemOfClass(const AItem: NSMenuItem; const AClassName: String): Boolean;
var
  C: pobjc_class;
begin
  C := NSClassFromString(NSSTR(AClassName));
  Result := (C <> NIL) and AItem.isKindOfClass(C);
end;

// -----------------------------------------------------------------------------

// Toggle Full Screen, that the LCL adds to the application menu (tester list
// of 21/12): the green button of the window does it, and the Full Screen of
// the system is removed from the other menus too (procMacSystemMenus)
procedure RemoveFullScreenItem(const AMenu: NSMenu);
var
  i  : Integer;
  it : NSMenuItem;
begin
  for i := AMenu.numberOfItems-1 downto 0 do
  begin
    it := AMenu.itemAtIndex(i);
    if (it <> NIL) and not it.isSeparatorItem and
      ((it.action = objcselector('toggleFullScreen:')) or
       (Pos('FULLSCREEN', UpperCase(NSStringToString(it.className))) > 0)) then
    begin
      AMenu.removeItemAtIndex(i);
      // the separator left over (repeated or at the end)
      if (i < AMenu.numberOfItems) and AMenu.itemAtIndex(i).isSeparatorItem and
        ((i = 0) or AMenu.itemAtIndex(i-1).isSeparatorItem or (i = AMenu.numberOfItems-1)) then
        AMenu.removeItemAtIndex(i)
      else if (i > 0) and (i = AMenu.numberOfItems) and AMenu.itemAtIndex(i-1).isSeparatorItem then
        AMenu.removeItemAtIndex(i-1);
    end;
  end;
end;

// -----------------------------------------------------------------------------

// the target, action and enabled state of the hide items. The LCL disables
// them again at every modal, so it's done each time the menu is used
procedure UpdateHideItems(const AMenu: NSMenu);
var
  i  : Integer;
  it : NSMenuItem;
  ItemAction: SEL;
begin
  if (AMenu = NIL) or (FAppMenuHelper = NIL) then Exit;
  RemoveFullScreenItem(AMenu);
  for i := 0 to AMenu.numberOfItems-1 do
  begin
    it := AMenu.itemAtIndex(i);
    if it = NIL then Continue;
    if IsItemOfClass(it, 'TCocoaMenuItem_HideApp') then
      ItemAction := objcselector('teroHideApp:')
    else if IsItemOfClass(it, 'TCocoaMenuItem_HideOthers') then
      ItemAction := objcselector('teroHideOthers:')
    else if IsItemOfClass(it, 'TCocoaMenuItem_ShowAllApp') then
      ItemAction := objcselector('teroShowAll:')
    else
      Continue;

    if Pointer(it.target) <> Pointer(FAppMenuHelper) then
    begin
      it.setTarget(FAppMenuHelper);
      it.setAction(ItemAction);
    end;
    it.setEnabled(True);
  end;
end;

// -----------------------------------------------------------------------------

// installed at launch, on each modal and every time the menu bar is opened: the
// main menu (and its application menu) can be created again by the LCL, then
// it's done again on the new one. Only on modals it wasn't enough: until the
// first dialog the menu still had Toggle Full Screen
procedure AppMenuInstall;
var
  Menu: NSMenu;
begin
  if FAppMenuHelper = NIL then
  begin
    FAppMenuHelper := TTeroAppMenuHelper.alloc.init;
    // sent when the menu bar is clicked, before its menus are shown
    NSNotificationCenter.defaultCenter.addObserver_selector_name_object(FAppMenuHelper,
      objcselector('teroMenuTracking:'), NSSTR('NSMenuDidBeginTrackingNotification'), NIL);
  end;

  Menu := AppSubMenu;
  if Menu = NIL then Exit;

  if Pointer(Menu.delegate) <> Pointer(FAppMenuHelper) then
  begin
    FAppMenuHelper.OrigDelegate := NSObject(Pointer(Menu.delegate));
    Menu.setDelegate(FAppMenuHelper);
  end;
  UpdateHideItems(Menu);
end;

// -----------------------------------------------------------------------------

{ TTeroAppMenuHelper }

// -----------------------------------------------------------------------------

procedure TTeroAppMenuHelper.menuNeedsUpdate(AMenu: NSMenu);
begin
  if Assigned(OrigDelegate) and OrigDelegate.respondsToSelector(objcselector('menuNeedsUpdate:')) then
    OrigDelegate.performSelector_withObject(objcselector('menuNeedsUpdate:'), AMenu);
  UpdateHideItems(AMenu);
end;

// -----------------------------------------------------------------------------

procedure TTeroAppMenuHelper.menuDidClose(AMenu: NSMenu);
begin
  if Assigned(OrigDelegate) and OrigDelegate.respondsToSelector(objcselector('menuDidClose:')) then
    OrigDelegate.performSelector_withObject(objcselector('menuDidClose:'), AMenu);
end;

// -----------------------------------------------------------------------------

procedure TTeroAppMenuHelper.teroMenuTracking(notification: NSNotification);
begin
  // only the menu bar, not the popup menus
  if (NSApp <> NIL) and (Pointer(notification.object_) = Pointer(NSApp.mainMenu)) then
    AppMenuInstall;
end;

// -----------------------------------------------------------------------------

procedure TTeroAppMenuHelper.teroHideApp(sender: id);
begin
  // like the item of the LCL: Application.Minimize hides the app (NSApp.hide)
  Application.Minimize;
end;

// -----------------------------------------------------------------------------

procedure TTeroAppMenuHelper.teroHideOthers(sender: id);
begin
  NSApp.hideOtherApplications(sender);
end;

// -----------------------------------------------------------------------------

procedure TTeroAppMenuHelper.teroShowAll(sender: id);
begin
  NSApp.unhideAllApplications(sender);
end;

// -----------------------------------------------------------------------------

function TTeroAppMenuHelper.worksWhenModal: LCLObjCBoolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

// Cmd+H and Option+Cmd+H while a modal is shown. True: the event is handled
function HandleHideKey(event: NSEvent): Boolean;
var
  Mods : NSUInteger;
  Keys : NSString;
begin
  Result := False;
  if (Application = NIL) or (Application.ModalLevel = 0) then Exit;
  if event.type_ <> NSKeyDown then Exit;

  Keys := event.charactersIgnoringModifiers;
  if (Keys = NIL) or (Keys.length <> 1) then Exit;
  if LowerCase(Keys.UTF8String) <> 'h' then Exit;

  Mods := event.modifierFlags and (NSCommandKeyMask or NSAlternateKeyMask or NSControlKeyMask or NSShiftKeyMask);
  if (Mods <> NSCommandKeyMask) and (Mods <> (NSCommandKeyMask or NSAlternateKeyMask)) then Exit;

  Result := True;
  // the same event can be seen twice (peek and take): run it only once
  if event = FLastHideKey then Exit;
  if Assigned(FLastHideKey) then FLastHideKey.release;
  FLastHideKey := event;
  FLastHideKey.retain;

  if Mods = NSCommandKeyMask then
    Application.Minimize
  else
    NSApp.hideOtherApplications(NIL);
end;

// -----------------------------------------------------------------------------

{ TMacMenuKeys }

// -----------------------------------------------------------------------------

procedure TMacMenuKeys.KeyDownBefore(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (Key = VK_UNKNOWN) or ([ssMeta, ssCtrl, ssAlt] * Shift = []) then Exit;
  // only keys of the main form controls, not of other forms (dialogs)
  if not (Sender is TControl) or (GetParentForm(TControl(Sender)) <> Form) then Exit;
  // Option/Cmd+arrows... move the caret in a text field (see TfrmMain.IsShortcut)
  if IsTextControl(TControl(Sender)) and IsTextEditingKey(Key, Shift) then Exit;

  if MacMenuPerformKeyEquivalent then
    Key := VK_UNKNOWN;
end;

// -----------------------------------------------------------------------------

// see "The Help key" above. True: the event is handled, Cocoa doesn't get it
function TMacMenuKeys.HighestHandler(event: NSEvent): Boolean;
var
  F   : TCustomForm;
  Msg : TLMKey;
  Win : NSWindow;
begin
  Result := False;
  if (event = NIL) then Exit;
  if (event.type_ <> NSKeyDown) and (event.type_ <> NSKeyUp) then Exit;
  // Hide Tero Subtitler while a dialog is shown
  if HandleHideKey(event) then Exit(True);
  if event.keyCode <> kVK_Help then Exit;

  // only in a form of Tero that is the key window (not in a native panel)
  F := Screen.ActiveCustomForm;
  if (F = NIL) or not F.HandleAllocated or (NSApp = NIL) then Exit;
  Win := NSView(F.Handle).window;
  if (Win = NIL) or (Win <> NSApp.keyWindow) then Exit;

  Result := True;
  // the key up: nothing else to do
  if (event.type_ = NSKeyUp) then Exit;

  // the same event can be seen twice: when Cocoa looks at the queue (peek)
  // and when it takes it. Run the shortcut only once
  if event = FLastHelpKey then Exit;
  if Assigned(FLastHelpKey) then FLastHelpKey.release;
  FLastHelpKey := event;
  FLastHelpKey.retain;

  // as a key down of Insert: Shift and Ctrl are read from the keyboard state
  // (GetKeyState), Option from the key data
  FillChar(Msg, SizeOf(Msg), 0);
  Msg.Msg := LM_KEYDOWN;
  Msg.CharCode := VK_INSERT;
  if (event.modifierFlags and NSAlternateKeyMask) <> 0 then
    Msg.KeyData := KF_ALTDOWN shl 16;
  F.IsShortcut(Msg);
end;

// -----------------------------------------------------------------------------

function IsStandardEditKey(const AItem: NSMenuItem): Boolean;
var
  k: String;
  m: NSUInteger;
begin
  Result := False;
  if (AItem.keyEquivalent = NIL) then Exit;
  k := AItem.keyEquivalent.UTF8String;
  m := AItem.keyEquivalentModifierMask and (NSCommandKeyMask or NSShiftKeyMask or NSControlKeyMask or NSAlternateKeyMask);
  // Cmd+A/C/V/X/Z and Shift+Cmd+Z (redo)
  if m = NSCommandKeyMask then
    Result := (k = 'a') or (k = 'c') or (k = 'v') or (k = 'x') or (k = 'z') or (k = 'Z')
  else if m = (NSCommandKeyMask or NSShiftKeyMask) then
    Result := (k = 'z') or (k = 'Z');
end;

// -----------------------------------------------------------------------------

procedure TMacMenuKeys.ModalBegin(Sender: TObject);

  procedure Scan(const AItem: TMenuItem);
  var
    i: Integer;
    it: NSMenuItem;
  begin
    for i := 0 to AItem.Count-1 do
    begin
      if AItem[i].HandleAllocated then
      begin
        it := NSMenuItem(AItem[i].Handle);
        if (it <> NIL) and IsStandardEditKey(it) then
        begin
          SetLength(FSavedKeys, Length(FSavedKeys)+1);
          FSavedKeys[High(FSavedKeys)].Item := AItem[i];
          FSavedKeys[High(FSavedKeys)].Key  := it.keyEquivalent;
          FSavedKeys[High(FSavedKeys)].Key.retain;
          it.setKeyEquivalent(NSSTR(''));
        end;
      end;
      Scan(AItem[i]);
    end;
  end;

begin
  // Hide/Hide Others/Show All must keep working while the dialog is shown
  AppMenuInstall;

  if (Length(FSavedKeys) > 0) or (Form = NIL) or (Form.Menu = NIL) then Exit;
  Scan(Form.Menu.Items);
end;

// -----------------------------------------------------------------------------

procedure TMacMenuKeys.ModalEnd(Sender: TObject);
var
  i: Integer;
  it: NSMenuItem;
begin
  for i := 0 to High(FSavedKeys) do
  begin
    with FSavedKeys[i] do
    begin
      // only if the shortcut wasn't changed (or removed) while the modal was
      // shown, e.g. in the shortcuts settings
      if (Item.ShortCut <> 0) and Item.HandleAllocated then
      begin
        it := NSMenuItem(Item.Handle);
        if (it <> NIL) and ((it.keyEquivalent = NIL) or (it.keyEquivalent.length = 0)) then
          it.setKeyEquivalent(Key);
      end;
      Key.release;
    end;
  end;
  SetLength(FSavedKeys, 0);
end;

// -----------------------------------------------------------------------------

procedure TMacMenuKeys.InstallAppMenu(Data: PtrInt);
begin
  AppMenuInstall;
end;

// -----------------------------------------------------------------------------

procedure MacMenuKeysInstall(const AForm: TCustomForm);
begin
  if Assigned(FMenuKeys) or (AForm = NIL) then Exit;

  FMenuKeys := TMacMenuKeys.Create;
  FMenuKeys.Form := AForm;
  Application.AddOnKeyDownBeforeHandler(@FMenuKeys.KeyDownBefore);
  Application.AddOnModalBeginHandler(@FMenuKeys.ModalBegin);
  Application.AddOnModalEndHandler(@FMenuKeys.ModalEnd);
  // the Help key as Insert, before Cocoa takes it
  CocoaConfigApplication.events.highestHandler := @FMenuKeys.HighestHandler;
  // the application menu, now and when the main menu is already set
  AppMenuInstall;
  Application.QueueAsyncCall(@FMenuKeys.InstallAppMenu, 0);
end;
{$ELSE}
// -----------------------------------------------------------------------------

function MacMenuPerformKeyEquivalent: Boolean;
begin
  Result := False;
end;

// -----------------------------------------------------------------------------

procedure MacMenuKeysInstall(const AForm: TCustomForm);
begin
end;
{$ENDIF}

// -----------------------------------------------------------------------------

end.
