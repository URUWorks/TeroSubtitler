{*
 *  URUWorks TimeEdit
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
 *  Copyright (C) 2001-2026 URUWorks, uruworks@gmail.com.
 *}

unit UWTimeEdit;

//------------------------------------------------------------------------------

{$mode ObjFPC}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}
{.$DEFINE INSIDECONTROL} // TUpDown inside or next to

interface

uses
  Classes, Controls, StdCtrls, ComCtrls, LCLType, LMessages, SysUtils, Forms,
  Graphics, Menus, UWSystem.TimeUtils, LazarusPackageIntf;

type

  { TUWTimeEdit }

  TUWTimeEditMode        = (temTime, temFrames);
  TUWTimeEditChangeEvent = procedure(Sender: TObject; const NewTime: Cardinal) of object;

  TUWTimeEdit = class(TCustomEdit)
  private
    FUpDown      : TUpDown;
    {$IFNDEF INSIDECONTROL}
    FSpinSpacing : Integer;
    {$ENDIF}
    FTimeMode     : TUWTimeEditMode;
    FValue        : Integer;
    FFPS          : Double;
    FSMPTE        : Boolean;
    FTimecodeMode : TTimecodeMode;
    FTimeStep     : Word;
    FFrameStep    : Word;
    FChangeEvent  : TUWTimeEditChangeEvent;
    FPopup        : TPopupMenu;
    FLastClick    : QWord; // csDoubleClicks is off, detect it ourselves
    FAllowNegative: Boolean; // SetValueOnly may show a negative value (e.g. an invalid duration)
    {$IFDEF DARWIN}
    FMacMenuCount : Integer; // see DoContextPopup
    {$ENDIF}
    function ValueToText(const AValue: Integer): String;
    procedure ClearNegative;
    procedure PopupCopyClick(Sender: TObject);
    procedure PopupPasteClick(Sender: TObject);
    function GetContextMenu: TPopupMenu;
    {$IFDEF DARWIN}
    procedure MacPrepareContextMenu;
    procedure MacSetMenuDelegate(const AMenu: TPopupMenu);
    {$ENDIF}
    function IsSecondClick(const Button: TMouseButton): Boolean;
    function ValueToClipboardText: String;
    procedure SetFPS(const AFPS: Double);
    procedure SetTimeMode(const ATimeMode: TUWTimeEditMode);
    procedure SetValueFromString(const S: String);
    procedure SetValue(const NewValue: Integer);
    procedure UpdateValue(const FireChangeEvent: Boolean = True);
    procedure SetSel(const Start, Len: Integer);
    procedure DoTimeDown;
    procedure DoTimeUp;
    procedure UpDownClick(Sender: TObject; Button: TUDBtnType);
    {$IFDEF INSIDECONTROL}
    procedure UpDownMouseEnter(Sender: TObject);
    procedure UpDownMouseLeave(Sender: TObject);
    {$ELSE}
    procedure SetSpinSpacing(const Value: Integer);
    procedure DoPositionSpin;
    {$ENDIF}
  protected
    {$IFDEF INSIDECONTROL}
    procedure CreateParams(var Params: TCreateParams); override;
    function ChildClassAllowed(ChildClass: TClass): Boolean; override;
    procedure AdjustClientRect(var ARect: TRect); override;
    {$ENDIF}
    procedure DoContextPopup(MousePos: TPoint; var Handled: Boolean); override;
    {$IFDEF UNIX}
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    {$IFDEF DARWIN}
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    {$ENDIF}
    {$ELSE}
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    {$ENDIF}
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
    procedure CMVisibleChanged(var Msg: TLMessage); message CM_VISIBLECHANGED;
    procedure CMEnabledChanged(var Msg: TLMessage); message CM_ENABLEDCHANGED;
    {$IFNDEF INSIDECONTROL}
    procedure SetParent(AParent: TWinControl); override;
    procedure Loaded; override;
    {$ELSE}
    procedure MouseEnter; override;
    procedure MouseLeave; override;
    {$ENDIF}
    procedure DblClick; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure CopyToClipboard; override;
    procedure PasteFromClipboard; override;
    procedure SetValueOnly(const NewValue: Integer);
    procedure SetFPSValueOnly(const AFPS: Double);
    procedure ReAdjustWidth;
    property SMPTE        : Boolean                read FSMPTE        write FSMPTE;
    property TimecodeMode : TTimecodeMode          read FTimecodeMode write FTimecodeMode;
    property AllowNegative: Boolean                read FAllowNegative write FAllowNegative;
  published
    property Value        : Integer                read FValue       write SetValue;
    property FPS          : Double                 read FFPS         write SetFPS;
    property FrameStep    : Word                   read FFrameStep   write FFrameStep;
    property TimeStep     : Word                   read FTimeStep    write FTimeStep;
    property TimeMode     : TUWTimeEditMode        read FTimeMode    write SetTimeMode;
    property OnTimeChange : TUWTimeEditChangeEvent read FChangeEvent write FChangeEvent;

    property Align;
    property Alignment;
    property Anchors;
    property BorderSpacing;
    property BorderStyle;
    property CharCase;
    property Color;
    property Constraints;
    property DragCursor;
    property DragKind;
    property DragMode;
    property EchoMode;
    property Enabled;
    property Font;
    property HideSelection;
    property Hint;
    property ParentBidiMode;
    property OnChangeBounds;
    property OnClick;
    property OnContextPopup;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEditingDone;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnKeyDown;
    property OnKeyPress;
    property OnKeyUp;
    property OnMouseDown;
    property PopupMenu;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseWheel;
    property OnMouseWheelDown;
    property OnMouseWheelUp;
    property OnResize;
    property OnStartDrag;
    property ParentColor;
    property ParentFont;
    property ParentShowHint;
    property ShowHint;
    property TabStop;
    property TabOrder;
    property TextHint;
    property Visible;
  end;

procedure Register;

//------------------------------------------------------------------------------

implementation

uses
  UWSystem.SysUtils, Math, Clipbrd, LCLIntf, LCLStrConsts
  {$IFDEF DARWIN}, CocoaAll{$ENDIF};

const
  OneSecond = 1000;
  OneMinute = OneSecond * 60;
  OneHour   = OneMinute * 60;
  MaxTime   = 86399999; // 23:59:59.999

{$IFDEF DARWIN}
type

  { TUWTimeEditFieldMenu }

  // see MacPrepareContextMenu: the field editor asks its delegate (the text
  // field that it edits) for the menu to show.
  // The parameters start with A: "menu" is a method of NSResponder and, in
  // mode ObjFPC, a parameter with the name of a member of the class is a
  // duplicate identifier (the package didn't compile on macOS)
  TUWTimeEditFieldMenu = objccategory(NSTextField)
    function uwTextView_menu_forEvent_atIndex(AView: NSTextView; AMenu: NSMenu;
      AEvent: NSEvent; ACharIndex: NSUInteger): NSMenu;
      message 'textView:menu:forEvent:atIndex:';
  end;

  { TUWTimeEditMenuDelegate }

  // the delegate of the Cocoa menu of the popup of the time boxes: macOS adds
  // its own items (AutoFill, Services...) to the context menus of the text
  // fields, also to ours, and they are removed before the menu is shown.
  // It also counts the menus shown, see DoContextPopup
  TUWTimeEditMenuDelegate = objcclass(NSObject, NSMenuDelegateProtocol)
  public
    Popup: TPopupMenu;
    procedure menuNeedsUpdate(AMenu: NSMenu); message 'menuNeedsUpdate:';
    procedure menuWillOpen(AMenu: NSMenu); message 'menuWillOpen:';
    procedure uwRemoveSystemItems(AMenu: NSMenu); message 'uwRemoveSystemItems:';
  end;

var
  // the text fields of the time boxes that were given our menu
  FMacMenuFields: TFPList = NIL;
  // the delegates (NSMenu doesn't retain its delegate)
  FMacMenuDelegates: TFPList = NIL;
  // menus of the time boxes shown by Cocoa or by the LCL
  FMacMenuShownCount: Integer = 0;

// -----------------------------------------------------------------------------

procedure TUWTimeEditMenuDelegate.uwRemoveSystemItems(AMenu: NSMenu);
var
  i, j : Integer;
  it   : NSMenuItem;
  Own  : Boolean;
begin
  if (AMenu = NIL) or (Popup = NIL) then Exit;
  // the items of the LCL: their handles, or (if Cocoa shows a copy of the
  // menu) items with the action of the LCL. The separators are left and
  // cleaned after
  for i := AMenu.numberOfItems-1 downto 0 do
  begin
    it  := AMenu.itemAtIndex(i);
    Own := it.isSeparatorItem or (it.action = objcselector('lclItemSelected:'));
    if not Own then
      for j := 0 to Popup.Items.Count-1 do
        if Popup.Items[j].HandleAllocated and (NSMenuItem(Popup.Items[j].Handle) = it) then
        begin
          Own := True;
          Break;
        end;
    if not Own then AMenu.removeItemAtIndex(i);
  end;
  // separators left over: at the start, at the end or repeated
  for i := AMenu.numberOfItems-1 downto 0 do
  begin
    it := AMenu.itemAtIndex(i);
    if it.isSeparatorItem and ((i = 0) or (i = AMenu.numberOfItems-1) or
      AMenu.itemAtIndex(i-1).isSeparatorItem) then
      AMenu.removeItemAtIndex(i);
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEditMenuDelegate.menuNeedsUpdate(AMenu: NSMenu);
begin
  uwRemoveSystemItems(AMenu);
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEditMenuDelegate.menuWillOpen(AMenu: NSMenu);
begin
  Inc(FMacMenuShownCount);
  uwRemoveSystemItems(AMenu);
end;

// -----------------------------------------------------------------------------

function TUWTimeEditFieldMenu.uwTextView_menu_forEvent_atIndex(AView: NSTextView;
  AMenu: NSMenu; AEvent: NSEvent; ACharIndex: NSUInteger): NSMenu;
begin
  // a time box: its menu (Tero's). Any other text field: the one of Cocoa
  if Assigned(FMacMenuFields) and (FMacMenuFields.IndexOf(Pointer(Self)) >= 0) and
    Assigned(Self.menu) then
  begin
    Result := Self.menu;
    Result.setAllowsContextMenuPlugIns(False);
  end
  else
    Result := AMenu;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{ TUWTimeEdit }

// -----------------------------------------------------------------------------

constructor TUWTimeEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  ControlStyle := ControlStyle - [csDoubleClicks];

  Constraints.MinWidth  := 90;
  Constraints.MinHeight := 21;
  Width         := 90;
  Height        := 23;
  FFPS          := 25;
  FSMPTE        := False;
  FTimecodeMode := tcNDF;
  FValue        := 0;
  FAllowNegative := False;
  FTimeStep     := 1;
  FFrameStep    := 1;
  FTimeMode     := TUWTimeEditMode.temTime;
  Text          := '00:00:00.000';

  AutoSelect  := False;
  AutoSize    := False;
  Alignment   := taCenter;
  Font.Style  := [fsBold];

  {$IFNDEF INSIDECONTROL}
  FSpinSpacing := 0;
  {$ELSE}
  ChildSizing.SetGridSpacing(0);
  {$ENDIF}

  FUpDown := TUpDown.Create(Self);
  with FUpDown do
  begin
    {$IFNDEF INSIDECONTROL}
    ControlStyle := ControlStyle + [csNoDesignSelectable];
    {$ENDIF}
    SetSubComponent(True);
    Width     := 14;
    Height    := Self.Height;
    Increment := 1;
    Wrap      := True;
    Flat      := True;
    Visible   := False;
    OnClick   := @UpDownClick;
    {$IFDEF INSIDECONTROL}
    OnMouseEnter := @UpDownMouseEnter;
    OnMouseLeave := @UpDownMouseLeave;
    {$ENDIF}
  end;

  ReAdjustWidth;
end;

// -----------------------------------------------------------------------------

destructor TUWTimeEdit.Destroy;
begin
  FreeAndNIL(FUpDown);

  inherited Destroy;
end;

// -----------------------------------------------------------------------------

{$IFDEF INSIDECONTROL}
procedure TUWTimeEdit.CreateParams(var Params: TCreateParams);
begin
  inherited CreateParams(Params);
  Params.Style := Params.Style or WS_CLIPCHILDREN;
end;

// -----------------------------------------------------------------------------

function TUWTimeEdit.ChildClassAllowed(ChildClass: TClass): Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.AdjustClientRect(var ARect: TRect);
begin
  inherited;
  with FUpDown do
  begin
    Align   := alNone;
    Anchors := [akLeft, akTop];
    Parent  := Self.Parent;
    Left    := Self.Left + Self.Width - Width;
    Top     := Self.Top;
    Height  := Self.Height;
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.DoContextPopup(MousePos: TPoint; var Handled: Boolean);
var
  Menu: TPopupMenu;
begin
  Handled := True; // our own popup instead of the default one
  if not Enabled then Exit;

  {$IFDEF DARWIN}
  // macOS: Cocoa already showed our menu on the mouse down of this click
  // (see MacPrepareContextMenu), the LCL asks for it again on the mouse up:
  // two menus, one after the other (tester list of 14/12)
  if FMacMenuCount <> FMacMenuShownCount then
  begin
    FMacMenuCount := FMacMenuShownCount;
    Exit;
  end;
  {$ENDIF}

  // focus first, the actions of a custom popup act on the focused control
  if CanSetFocus and not Focused then SetFocus;

  Menu := GetContextMenu;
  Menu.PopupComponent := Self;
  {$IFDEF DARWIN}
  MacSetMenuDelegate(Menu);
  {$ENDIF}
  Menu.PopUp;
  {$IFDEF DARWIN}
  FMacMenuCount := FMacMenuShownCount;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// the popup of the app (PopupMenu) or our own Copy/Paste one
function TUWTimeEdit.GetContextMenu: TPopupMenu;
var
  Item: TMenuItem;
begin
  // a custom popup assigned by the app wins
  if Assigned(PopupMenu) then Exit(PopupMenu);

  if FPopup = NIL then
  begin
    FPopup := TPopupMenu.Create(Self);
    Item := TMenuItem.Create(FPopup);
    Item.Caption := rsDoCopy;
    Item.OnClick := @PopupCopyClick;
    FPopup.Items.Add(Item);
    Item := TMenuItem.Create(FPopup);
    Item.Caption := rsDoPaste;
    Item.OnClick := @PopupPasteClick;
    FPopup.Items.Add(Item);
  end;

  FPopup.Items[1].Enabled := not ReadOnly and Clipboard.HasFormat(PredefinedClipboardFormat(pcfText));
  Result := FPopup;
end;

// -----------------------------------------------------------------------------

{$IFDEF DARWIN}
procedure TUWTimeEdit.MacSetMenuDelegate(const AMenu: TPopupMenu);
var
  m: NSMenu;
  d: TUWTimeEditMenuDelegate;
begin
  m := NSMenu(AMenu.Handle);
  if (m = NIL) or (Assigned(m.delegate) and NSObject(m.delegate).isKindOfClass(TUWTimeEditMenuDelegate)) then Exit;
  d := TUWTimeEditMenuDelegate.alloc.init;
  d.Popup := AMenu;
  if FMacMenuDelegates = NIL then FMacMenuDelegates := TFPList.Create;
  FMacMenuDelegates.Add(d); // kept, NSMenu doesn't retain it
  m.setDelegate(d);
end;

// -----------------------------------------------------------------------------

{$ENDIF}

{$IFDEF DARWIN}
// macOS: LCL shows the popup of a control on the mouse up of the right click
// (DoContextPopup). But once the time box has the focus (always after the
// first click) the click goes to the field editor of the window (the text
// view that edits the NSTextField), and its rightMouseDown shows the menu of
// Cocoa (Cut/Copy/Paste, Spelling...) on the mouse down and keeps the mouse
// up: the popup of Tero never appeared, and the Paste of Cocoa wrote the text
// without the checks of the time box. The same with Control+click.
// The text field is given our menu (Cocoa menu of the TPopupMenu): the field
// editor and the text field show it instead of theirs. LCL sends the mouse
// down before Cocoa handles it, so it's ready before Cocoa shows it.
// On macOS 10.11 the field editor shows the menu of the text field, but on
// newer versions (15) it builds its own one (Cut/Copy/Paste, Spelling,
// Services...). Before showing it, it asks its delegate, the text field
// (textView:menu:forEvent:atIndex:, TUWTimeEditFieldMenu): the time boxes
// answer with their menu.
procedure TUWTimeEdit.MacPrepareContextMenu;
var
  Menu: TPopupMenu;
  v: NSObject;
begin
  if not HandleAllocated then Exit;
  Menu := GetContextMenu;
  // the actions of the popup of the app act on PopupComponent
  Menu.PopupComponent := Self;
  // without the items that macOS adds, and counting it when it's shown
  MacSetMenuDelegate(Menu);
  // Cocoa shows this NSMenu itself (not TPopupMenu.PopUp, which makes a new
  // one each time): macOS 14+ adds AutoFill and Services to it after the
  // delegate has removed the system items (they stayed on 15, not on 10.11).
  // Without context menu plug-ins it adds neither of them
  if Menu.HandleAllocated then
    NSMenu(Menu.Handle).setAllowsContextMenuPlugIns(False);
  // a menu shown from now on is the one of this click
  FMacMenuCount := FMacMenuShownCount;
  v := NSObject(Handle);
  if Assigned(v) and v.isKindOfClass(NSView) then
  begin
    NSView(v).setMenu(NSMenu(Menu.Handle));
    if v.isKindOfClass(NSTextField) then
    begin
      if FMacMenuFields = NIL then FMacMenuFields := TFPList.Create;
      if FMacMenuFields.IndexOf(Pointer(v)) < 0 then FMacMenuFields.Add(Pointer(v));
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited MouseDown(Button, Shift, X, Y);
  if Enabled and ((Button = mbRight) or ((Button = mbLeft) and (ssCtrl in Shift))) then
    MacPrepareContextMenu;
end;

// -----------------------------------------------------------------------------
{$ENDIF}

procedure TUWTimeEdit.PopupCopyClick(Sender: TObject);
begin
  CopyToClipboard;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.PopupPasteClick(Sender: TObject);
begin
  PasteFromClipboard;
end;

// -----------------------------------------------------------------------------

function TUWTimeEdit.IsSecondClick(const Button: TMouseButton): Boolean;
var
  t: QWord;
begin
  Result := False;
  if Button <> mbLeft then Exit;
  t := GetTickCount64;
  Result := (FLastClick > 0) and (t - FLastClick <= QWord(GetDoubleClickTime));
  if Result then
    FLastClick := 0 // a third click starts again
  else
    FLastClick := t;
end;

// -----------------------------------------------------------------------------

function TUWTimeEdit.ValueToClipboardText: String;
var
  v: Integer;
begin
  v := Abs(FValue);
  if FTimeMode = TUWTimeEditMode.temFrames then
    Result := TimeToString(v, 'hh:mm:ss:ff', FFPS)
  else
    Result := TimeToString(v, Format('hh:mm:ss%szzz', [DefaultFormatSettings.DecimalSeparator]));

  if FValue < 0 then Result := '-' + Result;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.CopyToClipboard;
begin
  Clipboard.AsText := ValueToClipboardText;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.PasteFromClipboard;
var
  S: String;
  i, c: Integer;
begin
  if not Clipboard.HasFormat(PredefinedClipboardFormat(pcfText)) then
    Exit;

  S := Trim(Clipboard.AsText);
  // same text we would copy, keep the exact value (frames are rounded)
  if (S = '') or (S = ValueToClipboardText) then Exit;

  // hh:mm:ss:ff (or hh:mm:ss;ff) has frames in the last field, not ms
  c := 0;
  for i := 1 to Length(S) do
    if S[i] in [':', ';', ',', '.'] then Inc(c);

  i := LastDelimiter(':;,.', S);
  if (c = 3) and (S[i] in [':', ';']) and (FFPS > 0) then
    Value := StringToTime(S, False, FFPS)
  else
    Value := StringToTime(S);
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetSel(const Start, Len: Integer);
begin
  SelStart  := Start;
  SelLength := Len;
end;

// -----------------------------------------------------------------------------
{$IFDEF UNIX}
procedure TUWTimeEdit.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
{$ELSE}
procedure TUWTimeEdit.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
{$ENDIF}
begin
  // only the left button moves the selection, a right click keeps it
  // (e.g. the whole time code selected to copy it from the popup)
  if Button <> mbLeft then Exit;

  // negative value (read only, e.g. an invalid duration): the positions
  // below don't match because of the sign, select the whole text
  if FValue < 0 then
  begin
    SetSel(0, Length(Text));
    Abort;
  end;

  // double click: select the whole time code
  if IsSecondClick(Button) then
  begin
    SetSel(0, Length(Text));
    Abort;
  end;

  // 01 34 67 901
  //   2  5  8
  // 00:00:00,000 times
  // 00:00:00:00  frames
  // if clicked on colon or comma, then fix cursor position
  case SelStart of
     0..1  : SetSel(0, 2);
     3..4  : SetSel(3, 2);
     6..7  : SetSel(6, 2);
     2, 5  : SetSel(SelStart + 1, 2);
  else
    if FTimeMode = TUWTimeEditMode.temTime then
      SetSel(9, 3)
    else
      SetSel(9, 2);
  end;

  Abort;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.KeyDown(var Key: Word; Shift: TShiftState);
const
  MINMASK = '00:00:00.000';
  MAXMASK = '23:59:59.999';

var
  s        : String;
  SelSt    : Integer;
  KeyChar  : Char;

  FMINMASK : String;
  FMAXMASK : String;

  Msg      : TLMKey;
  Frm      : TCustomForm;
  isSC     : Boolean = False;
begin
  if Key = VK_ESCAPE then Exit;

  try
    if Key = VK_TAB then
    begin
      PerformTab(True);
      Exit;
    end;

    // negative value: arrows don't move inside the text, editing it starts
    // from zero (it can't be typed over because of the sign)
    if FValue < 0 then
    begin
      if (Key = VK_LEFT) or (Key = VK_RIGHT) or (Key = VK_DOWN) then
        Exit
      else if ((Key = VK_UP) or ((Key >= VK_0) and (Key <= VK_9)) or ((Key >= VK_NUMPAD0) and (Key <= VK_NUMPAD9)))
        and not (ssCtrl in Shift) and not (ssAlt in Shift) and not (ssMeta in Shift) then
        ClearNegative;
    end;

    case Key of
      VK_LEFT  : if (SelStart > 0) then
                 begin
                   if SelStart in [3, 6, 9] then
                      SelStart := SelStart - 3
                   else if SelStart in [1, 4, 7, 10] then
                     SelStart := SelStart - 1
                   else if (FTimeMode = TUWTimeEditMode.temTime) and (SelStart in [11]) then
                     SelStart := SelStart - 2
                   else
                     SelStart := 0;

                   if (FTimeMode = TUWTimeEditMode.temTime) and (SelStart = 9) then
                     SelLength := 3
                   else
                     SelLength := 2;
                 end;

      VK_RIGHT : if (SelStart < 11) then
                 begin
                   if SelStart in [0, 3, 6] then
                     SelStart := SelStart + 3
                   else if SelStart in [1, 4, 7] then
                     SelStart := SelStart + 2
                   else if SelStart in [10] then
                     SelStart := 9
                   else if (FTimeMode = TUWTimeEditMode.temTime) and (SelStart in [11]) then
                     SelStart := 9;

                   if (FTimeMode = TUWTimeEditMode.temTime) and (SelStart = 9) then
                     SelLength := 3
                   else
                     SelLength := 2;
                 end;

       VK_UP   : DoTimeUp;
       VK_DOWN : DoTimeDown;
    else
      SelSt   := SelStart;
      s       := Text;

      if (Key >= VK_0) and (Key <= VK_9)
        and not (ssCtrl in Shift) and not (ssAlt in Shift) and not (ssMeta in Shift) then
        KeyChar := Chr(Ord('0') + (Key - VK_0))
      else if (Key >= VK_NUMPAD0) and (Key <= VK_NUMPAD9)
              and not (ssCtrl in Shift) and not (ssAlt in Shift) and not (ssMeta in Shift) then
        KeyChar := Chr(Ord('0') + (Key - VK_NUMPAD0))
      else
      begin
        Frm := GetParentForm(Self);
        if Assigned(Frm) then
        begin
          Msg.Msg      := LM_KEYDOWN;
          Msg.CharCode := Key;
          Msg.KeyData  := 0;
          Msg.Unused   := 0;
          isSC := Frm.IsShortCut(Msg);
        end;
        Exit;
      end;

      if (FTimeMode = TUWTimeEditMode.temTime) then
      begin
        if KeyChar > MAXMASK[SelSt+1] then
          s[SelSt+1] := MAXMASK[SelSt+1]
        else if KeyChar < MINMASK[SelSt+1] then
          s[SelSt+1] := MINMASK[SelSt+1]
        else
          s[SelSt+1] := KeyChar;

        SetValueFromString(s);
      end
      else
      begin
        FMINMASK := '00:00:00:00';
        FMAXMASK := MSToHHMMSSFFMax(MaxTime, FFPS);

        if ((SelSt+1)=11) and (Text[10] < FMAXMASK[10]) then
          s[SelSt+1] := KeyChar
        else if KeyChar > FMAXMASK[SelSt+1] then
          s[SelSt+1] := FMAXMASK[SelSt+1]
        else if KeyChar < FMINMASK[SelSt+1] then
          s[SelSt+1] := FMINMASK[SelSt+1]
        else
          s[SelSt+1] := KeyChar;

        SetValueFromString(s);
      end;

      // put cursor to next position
      // 01 34 67 901
      //   2  5  8
      // 00:00:00,000 times
      // 00:00:00:00  frames
      case SelSt of
        1, 4, 7  : SelStart := SelSt + 2;
        0,2,3,5,
        6,8,9    : SelStart := SelSt + 1;
        10       : if (FTimeMode = TUWTimeEditMode.temTime) then SelStart := SelSt + 1;
      else
        SelStart := 0;
      end;

      SelLength := 1;
    end;

    if Assigned(FChangeEvent) then FChangeEvent(Self, FValue);
  finally
    if not isSC then
      Key := VK_UNKNOWN;

    inherited KeyDown(Key, Shift);
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.DoTimeDown;

  procedure DecHour;
  begin
    if FValue >= OneHour then
    begin
      Value := FValue - OneHour;
      SetSel(0, 2);
    end
    else
      SetSel(3, 2);
  end;

  procedure DecMin;
  begin
    if FValue >= OneMinute then
    begin
      Value := FValue - OneMinute;
      SetSel(3, 2);
    end
    else
      SetSel(6, 2);
  end;

  procedure DecSec;
  begin
    if FValue >= OneSecond then
    begin
      Value := FValue - OneSecond;
      SetSel(6, 2);
    end
    else
      SetSel(9, 3);
  end;

  procedure DecMSec;
  begin
    if FValue > 10 then
      Value := FValue - FTimeStep
    else
      Value := 0;

    SetSel(9, 3);
  end;

  procedure DecFrame;
  var
    f: Double;
  begin
    Value := IncDecFrame(FValue, FFPS, FFrameStep, FTimecodeMode = tcDF, False);
    SetSel(9, 2);
  end;

begin
  if FValue > 0 then
  begin
    if SelLength <= 1 then
    begin
      if (FTimeMode = TUWTimeEditMode.temTime) then
        SetSel(9, 3)
      else
        SetSel(9, 2);
    end;

    case SelStart of
      0..1  : DecHour;
      3..4  : DecMin;
      6..7  : DecSec;
      9..11 : if FTimeMode = TUWTimeEditMode.temTime then
                DecMSec
              else
                DecFrame;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.DoTimeUp;
var
  f: Double;
begin
  if FValue < 0 then ClearNegative; // e.g. spin or wheel over a negative duration

  if SelLength <= 1 then
  begin
    if FTimeMode = TUWTimeEditMode.temTime then
      SetSel(9, 3)
    else
      SetSel(9, 2);
  end;

  case SelStart of
     0..1  : begin
               Value := FValue + OneHour;
               SetSel(0, 2);
             end;
     3..4  : begin
               Value := FValue + OneMinute;
               SetSel(3, 2);
             end;
     6..7  : begin
               Value := FValue + OneSecond;
               SetSel(6, 2);
             end;
     9..11 : if FTimeMode = TUWTimeEditMode.temTime then
             begin
               Value := FValue + FTimeStep;
               SetSel(9, 3);
             end
             else
             begin
               Value := IncDecFrame(FValue, FFPS, FFrameStep, FTimecodeMode = tcDF);
               SetSel(9, 2);
             end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetValue(const NewValue: Integer);
begin
  if FValue <> NewValue then
  begin
    FValue := NewValue;
    Constrain(FValue, 0, MaxTime);
    UpdateValue;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetValueOnly(const NewValue: Integer);
begin
  //if FValue <> NewValue then
  //begin
    FValue := NewValue;
    if FAllowNegative then
      Constrain(FValue, -MaxTime, MaxTime)
    else
      Constrain(FValue, 0, MaxTime);
    UpdateValue(False);
  //end;
end;

// -----------------------------------------------------------------------------

function TUWTimeEdit.ValueToText(const AValue: Integer): String;
begin
  if FTimeMode = TUWTimeEditMode.temFrames then
    Result := MSToHHMMSSFFTime(AValue, FFPS, FTimecodeMode) //TimeToString(FValue, 'hh:mm:ss:ff', FFPS)
  else
    Result := TimeToString(AValue, Format('hh:mm:ss%szzz', [DefaultFormatSettings.DecimalSeparator]), FFPS); //Text := TimeToString(FValue, 'hh:mm:ss.zzz');
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.ClearNegative;
begin
  // start editing a negative value from zero, at the frames/ms position
  FValue := 0;
  Text := ValueToText(0);
  if FTimeMode = TUWTimeEditMode.temTime then
    SetSel(9, 3)
  else
    SetSel(9, 2);
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.UpdateValue(const FireChangeEvent: Boolean = True);
begin
  // the time functions work with positive values only, add the sign
  if FValue < 0 then
    Text := '-' + ValueToText(-FValue)
  else
    Text := ValueToText(FValue);

  if FireChangeEvent and Assigned(FChangeEvent) then FChangeEvent(Self, FValue);
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetFPS(const AFPS: Double);
begin
  FFPS := AFPS;
  UpdateValue;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetFPSValueOnly(const AFPS: Double);
begin
  FFPS := AFPS;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetTimeMode(const ATimeMode: TUWTimeEditMode);
begin
  FTimeMode := ATimeMode;
  UpdateValue;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetValueFromString(const S: String);
begin
  if FTimeMode = TUWTimeEditMode.temFrames then
    FValue := SMPTEStringToMS(S, FFPS, TimecodeMode = tcDF) //StringToTime(S, False, FFPS)
  else
    FValue := StringToTime(S);

  Text := S;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.UpDownClick(Sender: TObject; Button: TUDBtnType);
begin
  if not Focused then
  begin
    SetFocus;
    SelLength := 0;
  end;

  if Button = btNext then
    DoTimeUp
  else
    DoTimeDown;
end;

// -----------------------------------------------------------------------------

function TUWTimeEdit.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
begin
  if WheelDelta > 0 then
    DoTimeUp
  else
    DoTimeDown;

  Result := True;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.CMVisibleChanged(var Msg: TLMessage);
begin
  inherited CMVisiblechanged(Msg);

  if FUpDown <> NIL then FUpDown.Visible := Visible;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.CMEnabledChanged(var Msg: TLMessage);
begin
  inherited CMEnabledChanged(Msg);

  if FUpDown <> NIL then FUpDown.Enabled := Enabled;
end;

// -----------------------------------------------------------------------------

{$IFNDEF INSIDECONTROL}
procedure TUWTimeEdit.SetParent(AParent: TWinControl);
begin
  inherited SetParent(AParent);
  DoPositionSpin;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.Loaded;
begin
  inherited Loaded;
  DoPositionSpin;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.DblClick;
begin
  // ignorar
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.SetSpinSpacing(const Value: Integer);
begin
  if Value = FSpinSpacing then Exit;
  FSpinSpacing := Value;
  DoPositionSpin;
end;

// -----------------------------------------------------------------------------

procedure TUWTimeEdit.DoPositionSpin;
begin
  if Parent <> NIL then
    Parent.DisableAlign;

  if FUpDown <> NIL then
  begin
    FUpDown.Parent  := Parent;
    FUpDown.Visible := Visible;
    FUpDown.AnchorToCompanion(akLeft, FSpinSpacing, Self);
    FUpDown.AnchorVerticalCenterTo(Self);
  end;

  if Parent <> NIL then
    Parent.EnableAlign;
end;
{$ELSE}
// -----------------------------------------------------------------------------

procedure TUWTimeEdit.MouseEnter;
begin
  inherited MouseEnter;
  FUpDown.Visible := True;
end;

procedure TUWTimeEdit.MouseLeave;
begin
  inherited MouseLeave;
  FUpDown.Visible := False;
end;

// ------------------------------------------------------------------------------

procedure TUWTimeEdit.UpDownMouseEnter(Sender: TObject);
begin
  if not FUpDown.Visible then
    FUpDown.Visible := True;
end;

// ------------------------------------------------------------------------------

procedure TUWTimeEdit.UpDownMouseLeave(Sender: TObject);
begin
  if FUpDown.Visible then
    FUpDown.Visible := False;
end;
{$ENDIF}

// ------------------------------------------------------------------------------

procedure TUWTimeEdit.ReAdjustWidth;
var
  lbl: TLabel;
begin
  if Text <> '' then
  begin
    lbl := TLabel.Create(NIL);
    try
      lbl.Font     := Font;
      lbl.AutoSize := True;
      lbl.Caption  := Text;
      {$IFDEF INSIDECONTROL}
      if Alignment = taCenter then
        Width := lbl.Width + (FUpDown.Width*4)
      else
        Width := lbl.Width + (FUpDown.Width*2);
      {$ELSE}
      Width := lbl.Width;
      {$ENDIF}
     finally
       lbl.Free;
     end;
  end;
end;

// -----------------------------------------------------------------------------

procedure RegisterTeroControlsUnit;
begin
  RegisterComponents('URUWorks Tero', [TUWTimeEdit]);
end;

// -----------------------------------------------------------------------------

procedure Register;
begin
  RegisterUnit('UWTimeEdit', @RegisterTeroControlsUnit);
end;

// -----------------------------------------------------------------------------

{$IFDEF DARWIN}
finalization
  FreeAndNil(FMacMenuFields);
  FreeAndNil(FMacMenuDelegates); // the delegates themselves live as long as the app
{$ENDIF}

end.
