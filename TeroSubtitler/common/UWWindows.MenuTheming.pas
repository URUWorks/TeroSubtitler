{*
 *  URUWorks Windows Menu Theming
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
 *  a modification of the original TWin32MenuStyler.
 *  Copyright (C) Alexey Torgashin, uvviewsoft.com
 *}

unit UWWindows.MenuTheming;

{$IFDEF WINDOWS}
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Windows, SysUtils, Classes, Graphics, Menus, Forms, Types, LCLType, LCLProc,
  Registry, ImgList, CommCtrl;

type

  { TUWCustomMenuTheme }

  TUWCustomMenuTheme = record
    ColorBk                    : TColor;
    ColorBkSelected            : TColor;
    ColorBkSelectedDisabled    : TColor; // used only if <> clNone
    ColorSelBorder             : TColor; // used only if <> clNone
    ColorFont                  : TColor;
    ColorFontSelected          : TColor; // used only if <> clNone
    ColorFontDisabled          : TColor;
    ColorFontShortcut          : TColor;
    ColorCheckedIconBk         : TColor; // behind the icon of a checked item
    ColorCheckedIconBorder     : TColor;
    CharCheckmark              : WideChar;
    CharRadiomark              : WideChar;
    CharSubmenu                : WideChar;
    FontName                   : String;
    FontSize                   : Integer; // 0 = the menu font of the system (scaled with the DPI)
    //indents in percents of average char width
    IndentMinPercents          : Integer; // indent from edges to separator line
    IndentBigPercents          : Integer; // indent from left edge to caption
    IndentIconPercents         : Integer; // indents around the icon
    IndentRightPercents        : Integer; // indent from right edge to end of shortcut text
    IndentSubmenuArrowPercents : Integer; // indent from right edge to submenu '>' char
  end;

  { TUWMenuTheming }

   TUWMenuTheming = class
   private
     procedure SetMenuFont(const ACanvas: TCanvas);
     procedure HandleMenuDrawItem(Sender: TObject; ACanvas: TCanvas; ARect: TRect; AState: TOwnerDrawState);
     procedure HandleMenuMeasureItem(Sender: TObject; ACanvas: TCanvas; var AWidth, AHeight: Integer);
     procedure ApplyBackColor(h: HMENU; AReset: Boolean = False);
     procedure ApplyToMenu(const AMenu: TMenu);
     procedure ApplyToForm(const AForm: TForm);
     procedure ResetMenu(const AMenu: TMenu);
     procedure ResetForm(const AForm: TForm);
     procedure FixMenuBarThemingWhiteLine(const AForm: TForm; const AReset: Boolean = False);
     procedure DoPopupMenuHandler(Sender: TObject);
   public
     AlwaysShowAccelerators: Boolean;
     Theme: TUWCustomMenuTheme;
     constructor Create;
     procedure Apply(const AForm: TForm; const AValue: Boolean); overload;
     procedure Apply(const AForm: TForm; const AValue: Boolean; const ATheme: TUWCustomMenuTheme); overload;
   end;

// the colors of the menus: the dark one (the default of the instance) and
// the light one, of the light mode of the app
function GetMenuTheme(const ADark: Boolean): TUWCustomMenuTheme;

var
  MenuThemingInstance: TUWMenuTheming = NIL;

// -----------------------------------------------------------------------------

implementation

const
  CSubClassId = 1;

var
  SubClassValid: Boolean = False;
  // menu background brush: one for all the menus (it was created on every
  // popup and never deleted, a GDI object leak)
  MenuBrush      : HBRUSH = 0;
  MenuBrushColor : TColor = clNone;

// -----------------------------------------------------------------------------

function NewWndProc(Wnd: HWND; uMsg: UINT; wParam: WPARAM; lParam: LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
const
  OBJID_MENU = LONG($FFFFFFFD);

var
  dc: HDC;
  Brush: TBrush;
  ClientRect, WindowRect: TRect;
  mbi: MENUBARINFO;
begin
  Result := DefSubclassProc(Wnd, uMsg, wParam, lParam);

  case uMsg of
     WM_NCPAINT,
     WM_NCACTIVATE:
     begin
       FillChar(mbi{%H-}, SizeOf(mbi), 0);
       mbi.cbSize := SizeOf(mbi);
       if not GetMenuBarInfo(Wnd, OBJID_MENU, 0, @mbi) then
         Exit;

       dc := GetWindowDC(Wnd);
       try
         GetClientRect(Wnd, ClientRect);
         MapWindowPoints(Wnd, 0, ClientRect, 2);
         GetWindowRect(Wnd, WindowRect);
         OffsetRect(ClientRect, -WindowRect.Left, -WindowRect.Top);
         ClientRect.Bottom := ClientRect.Top;
         Dec(ClientRect.Top);

         Brush := TBrush.Create;
         Brush.Color := MenuThemingInstance.Theme.ColorBk;
         FillRect(dc, ClientRect, Brush.Reference.Handle);
         FreeAndNil(Brush);
       finally
         ReleaseDC(Wnd, dc);
       end;
     end;
  end;
end;

// -----------------------------------------------------------------------------

{ TUWMenuTheming }

// -----------------------------------------------------------------------------

// the colors of the menus. The light one keeps the look of the menus drawn
// by Windows (the background and the highlight are the ones of its theme),
// and draws the frame behind the icon of a checked item with a blue border:
// without it, the checked items with an icon have no visible state (the
// check background of the system theme is transparent, #506)
function GetMenuTheme(const ADark: Boolean): TUWCustomMenuTheme;
begin
  with Result do
  begin
    CharCheckmark              := #$2713;
    CharRadiomark              := #$25CF;
    CharSubmenu                := #$2BC8;
    FontName                   := 'default';
    FontSize                   := 0;
    IndentMinPercents          := 50;
    IndentBigPercents          := 550;
    IndentIconPercents         := 40;
    IndentRightPercents        := 250;
    IndentSubmenuArrowPercents := 150;

    if ADark then
    begin
      ColorBk                 := RGBToColor(40, 40, 40);
      ColorBkSelected         := RGBToColor(83, 83, 83); //RGBToColor(20, 115, 230);
      ColorFont               := RGBToColor(240, 240, 240);
      ColorFontSelected       := clNone;
      ColorFontDisabled       := clMedGray;
      ColorCheckedIconBk      := RGBToColor(45, 75, 110);
      ColorCheckedIconBorder  := RGBToColor(95, 145, 205);
    end
    else
    begin
      // the popup menu (249,249,249) and the hot item (the accent blue of
      // Windows at 40%) of the system theme, in opaque colors
      ColorBk                 := RGBToColor(249, 249, 249);
      ColorBkSelected         := RGBToColor(153, 209, 255);
      ColorFont               := RGBToColor(0, 0, 0);
      ColorFontSelected       := clNone; // black text, like the native menu
      ColorFontDisabled       := RGBToColor(128, 128, 128);
      ColorCheckedIconBk      := RGBToColor(220, 232, 250);
      ColorCheckedIconBorder  := RGBToColor(0, 120, 215);
    end;

    ColorBkSelectedDisabled    := clNone;
    ColorSelBorder             := clNone;
    ColorFontShortcut          := clNone;
  end;
end;

// -----------------------------------------------------------------------------

constructor TUWMenuTheming.Create;
begin
  Theme := GetMenuTheme(True);

  with TRegistry.Create do
  try
    RootKey := HKEY_CURRENT_USER;
    if OpenKey('Control Panel\Accessibility\Keyboard Preference', False) then
      AlwaysShowAccelerators := ReadString('On')='1';
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.Apply(const AForm: TForm; const AValue: Boolean);
var
  C: TComponent;
begin
  if AValue then
  begin
    if OnMenuPopupHandler <> @DoPopupMenuHandler then
      OnMenuPopupHandler := @DoPopupMenuHandler;

    ApplyToForm(AForm);

    for C in AForm do
      if (C is TPopupMenu) then
        ApplyToMenu(TMenu(C));
  end
  else
  begin
    OnMenuPopupHandler := NIL;
    ResetForm(AForm);

    for C in AForm do
      if (C is TPopupMenu) then
        ResetMenu(TMenu(C));
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.Apply(const AForm: TForm; const AValue: Boolean; const ATheme: TUWCustomMenuTheme);
begin
  Theme := ATheme;
  Apply(AForm, AValue);
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.ApplyBackColor(h: HMENU; AReset: Boolean = False);
var
  mi: TMENUINFO;
begin
  FillChar(mi{%H-}, SizeOf(TMENUINFO), 0);
  mi.cbSize := SizeOf(TMENUINFO);
  GetMenuInfo(h, @mi);
  mi.fMask := MIM_BACKGROUND or MIM_APPLYTOSUBMENUS;

  if AReset then
    mi.hbrBack := 0
  else
  begin
    // a new color (theme change): the old brush may still be in use by a
    // menu, so it's not deleted (once per theme change)
    if (MenuBrush = 0) or (MenuBrushColor <> Theme.ColorBk) then
    begin
      MenuBrush      := CreateSolidBrush(ColorToRGB(Theme.ColorBk));
      MenuBrushColor := Theme.ColorBk;
    end;
    mi.hbrBack := MenuBrush;
  end;

  SetMenuInfo(h, @mi);
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.ApplyToMenu(const AMenu: TMenu);
begin
  with AMenu do
  begin
    OwnerDraw     := True;
    OnDrawItem    := @HandleMenuDrawItem;
    OnMeasureItem := @HandleMenuMeasureItem;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.ApplyToForm(const AForm: TForm);
begin
  if Assigned(AForm.Menu) then
  begin
    ApplyToMenu(AForm.Menu);
    FixMenuBarThemingWhiteLine(AForm);
    ApplyBackColor(GetMenu(AForm.Handle));
    DrawMenuBar(AForm.Handle);
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.ResetMenu(const AMenu: TMenu);
begin
  with AMenu do
  begin
    OwnerDraw     := False;
    OnDrawItem    := NIL;
    OnMeasureItem := NIL;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.ResetForm(const AForm: TForm);
begin
  if Assigned(AForm.Menu) then
  begin
    ResetMenu(AForm.Menu);
    FixMenuBarThemingWhiteLine(AForm, True);
    ApplyBackColor(GetMenu(AForm.Handle), True);
    DrawMenuBar(AForm.Handle);
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.SetMenuFont(const ACanvas: TCanvas);
begin
  if Theme.FontSize > 0 then
  begin
    ACanvas.Font.Name := Theme.FontName;
    ACanvas.Font.Size := Theme.FontSize;
  end
  else
    ACanvas.Font.Assign(Screen.MenuFont); // the one the OS measured the items with
  ACanvas.Font.Style := [];
end;

// -----------------------------------------------------------------------------

procedure DrawMark(const ACanvas: TCanvas; const ARect: TRect; const ARadio: Boolean);
var
  s, x, y, w: Integer;
begin
  // a square of the height of the text, centered
  s := (ARect.Bottom - ARect.Top) * 6 div 10;
  if s < 6 then s := 6;
  x := ARect.Left + ((ARect.Right - ARect.Left) - s) div 2;
  y := ARect.Top + ((ARect.Bottom - ARect.Top) - s) div 2;
  w := s div 7;
  if w < 1 then w := 1;

  ACanvas.Pen.Color   := ACanvas.Font.Color;
  ACanvas.Brush.Color := ACanvas.Font.Color;
  if ARadio then
  begin
    ACanvas.Pen.Width := 1;
    ACanvas.Ellipse(x + s div 4, y + s div 4, x + s - s div 4, y + s - s div 4);
  end
  else
  begin
    ACanvas.Pen.Width := w + 1;
    ACanvas.MoveTo(x, y + s div 2);
    ACanvas.LineTo(x + s * 4 div 10, y + s - s div 6);
    ACanvas.LineTo(x + s, y + s div 6);
    ACanvas.Pen.Width := 1;
  end;
end;

// -----------------------------------------------------------------------------

procedure DrawSubmenuArrow(const ACanvas: TCanvas; const ARect: TRect);
var
  h, x, y: Integer;
begin
  // a triangle pointing right, half the height of the text
  h := (ARect.Bottom - ARect.Top) div 2;
  if h < 4 then h := 4;
  x := ARect.Right - h div 2;
  y := ARect.Top + ((ARect.Bottom - ARect.Top) - h) div 2;
  ACanvas.Pen.Width   := 1;
  ACanvas.Pen.Color   := ACanvas.Font.Color;
  ACanvas.Brush.Color := ACanvas.Font.Color;
  ACanvas.Polygon([Point(x, y), Point(x + h div 2, y + h div 2), Point(x, y + h)]);
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.HandleMenuDrawItem(Sender: TObject; ACanvas: TCanvas; ARect: TRect; AState: TOwnerDrawState);

const
  cSampleShort = '0';
  cSampleTall  = 'Wj';

var
  mi: TMenuItem;
  Images: TCustomImageList;
  IconW: Integer;
  dx, dxCell, dxMin, dxBig, dxIcon, Y: Integer;
  ExtCell, ExtTall, Ext2: Types.TSize;
  NDrawFlags: UINT;
  bSel, bDisabled, bInBar, bHasSubmenu: Boolean;
  BufW: UnicodeString;
  R: TRect;
begin
  mi          := Sender as TMenuItem;
  IconW       := 0;
  bSel        := odSelected in AState;
  bDisabled   := odDisabled in AState;
  bInBar      := mi.IsInMenuBar;
  bHasSubmenu := (not bInBar) and (mi.Count>0);

  if bSel and (mi.Caption <> '-') then
  begin
    if bDisabled and (Theme.ColorBkSelectedDisabled <> clNone) then
      ACanvas.Brush.Color := Theme.ColorBkSelectedDisabled
    else
      ACanvas.Brush.Color := Theme.ColorBkSelected;

    if Theme.ColorSelBorder <> clNone then
      ACanvas.Pen.Color := Theme.ColorSelBorder
    else
      ACanvas.Pen.Color := ACanvas.Brush.Color;

    ACanvas.Rectangle(ARect);
  end
  else
  begin
    ACanvas.Brush.Color := Theme.ColorBk;
    ACanvas.FillRect(ARect);
  end;

  SetMenuFont(ACanvas);

  Windows.GetTextExtentPoint(ACanvas.Handle, PChar(cSampleShort), Length(cSampleShort), ExtCell);
  dxCell := ExtCell.cx;
  dxMin  := dxCell * Theme.IndentMinPercents div 100;
  dxBig  := dxCell * Theme.IndentBigPercents div 100;

  if Assigned(mi.Bitmap) then
    IconW := mi.Bitmap.Width;

  Images := mi.GetParentMenu.Images;
  if Assigned(Images) then
    IconW:= Max(IconW, Images.Width);

  // the margin of the icon: from the left edge to the icon, and (a bit
  // more) from the icon to the caption. It was the same 0.8 of a digit for
  // both sides with the icon centred, a few pixels: on Windows 10 (no inner
  // padding in the popup, as Windows 11 has) the frame of a checked item
  // touched the border of the menu and the caption the icon
  dxIcon := Max(4, dxCell * Theme.IndentIconPercents * 2 div 100);

  // the caption right after the icon: the fixed percent (550% of the width
  // of a digit) left a too big gap between the icon and the text, so the
  // gutter is now the width of the icon of the menu plus the margins (the
  // same for all the items of a menu, they are aligned)
  if IconW > 0 then
    dxBig := dxIcon + IconW + dxIcon * 3 div 2;

  if mi.IsLine then
  begin
    ACanvas.Pen.Color := Theme.ColorFontDisabled;
    Y := (ARect.Top+ARect.Bottom) div 2;
    ACanvas.Line(ARect.Left+dxBig, Y, ARect.Right-dxMin, Y);
    Exit;
  end;

  if bDisabled then
    ACanvas.Font.Color := Theme.ColorFontDisabled
  else
  if bSel and (Theme.ColorFontSelected<>clNone) then
    ACanvas.Font.Color := Theme.ColorFontSelected
  else
    ACanvas.Font.Color := Theme.ColorFont;

  Windows.GetTextExtentPoint(ACanvas.Handle, PChar(cSampleTall), Length(cSampleTall), ExtTall);

  if bInBar then
    dx := dxCell
  else
    dx := dxBig;

  Y := (ARect.Top+ARect.Bottom-ExtTall.cy) div 2;

  if AlwaysShowAccelerators then
    NDrawFlags:= 0
  else
  if odNoAccel in AState then
    NDrawFlags := DT_HIDEPREFIX
  else
    NDrawFlags := 0;

  BufW     := UTF8Decode(mi.Caption);
  R.Left   := ARect.Left+dx;
  R.Top    := Y;
  R.Right  := ARect.Right;
  R.Bottom := ARect.Bottom;
  Windows.SetBkMode(ACanvas.Handle, TRANSPARENT);
  Windows.DrawTextW(ACanvas.Handle, PWideChar(BufW), Length(BufW), R, NDrawFlags);

  // a checked item with an icon: a frame behind the icon (as Windows does),
  // the check mark itself has no room there
  if (not bInBar) and mi.Checked and
    ((Assigned(mi.Bitmap) and (mi.Bitmap.Width > 0)) or (Assigned(Images) and (mi.ImageIndex >= 0))) then
  begin
    if Assigned(mi.Bitmap) and (mi.Bitmap.Width > 0) then
    begin
      R.Left   := ARect.Left + dxIcon;
      R.Top    := (ARect.Top+ARect.Bottom-mi.Bitmap.Height) div 2;
      R.Right  := R.Left + mi.Bitmap.Width;
      R.Bottom := R.Top + mi.Bitmap.Height;
    end
    else
    begin
      R.Left   := ARect.Left + dxIcon;
      R.Top    := (ARect.Top+ARect.Bottom-Images.Height) div 2;
      R.Right  := R.Left + Images.Width;
      R.Bottom := R.Top + Images.Height;
    end;
    InflateRect(R, 2, 2);
    ACanvas.Brush.Color := Theme.ColorCheckedIconBk;
    ACanvas.Pen.Color   := Theme.ColorCheckedIconBorder;
    ACanvas.Rectangle(R);
  end;

  if (not bInBar) and Assigned(mi.Bitmap) and (mi.Bitmap.Width > 0) then
  begin
    ACanvas.Draw(ARect.Left + dxIcon,
                (ARect.Top+ARect.Bottom-mi.Bitmap.Height) div 2,
                 mi.Bitmap);
  end
  else if (not bInBar) and Assigned(Images) and (mi.ImageIndex>=0) then
  begin
    Images.Draw(ACanvas,
                ARect.Left + dxIcon,
               (ARect.Top+ARect.Bottom-Images.Height) div 2,
                mi.ImageIndex, not bDisabled);
  end
  else if (not bInBar) and mi.Checked then
  begin
    // drawn, not a character: the glyph depends on the font (another one
    // with a different size, or a box, with some system languages)
    R.Left   := ARect.Left + ((dx-dxCell) div 4);
    R.Top    := Y;
    R.Right  := R.Left + ExtTall.cy;
    R.Bottom := Y + ExtTall.cy;
    DrawMark(ACanvas, R, mi.RadioItem);
  end;

  if mi.ShortCut <> 0 then
  begin
    if bDisabled then
      ACanvas.Font.Color:= Theme.ColorFontDisabled
    else if Theme.ColorFontShortcut <> clNone then
      ACanvas.Font.Color:= Theme.ColorFontShortcut
    else
      ACanvas.Font.Color:= Theme.ColorFont;

    Windows.SetBkMode(ACanvas.Handle, TRANSPARENT);

    BufW := UTF8Decode(ShortCutToText(mi.Shortcut));
    Windows.GetTextExtentPointW(ACanvas.Handle, PWideChar(BufW), Length(BufW), Ext2);
    Windows.TextOutW(ACanvas.Handle,
      ARect.Right - Ext2.cx - dxCell*Theme.IndentRightPercents div 100,
      Y, PWideChar(BufW), Length(BufW));
  end;

  if bHasSubmenu then
  begin
    if bDisabled then
      ACanvas.Font.Color := Theme.ColorFontDisabled
    else
      ACanvas.Font.Color := Theme.ColorFont;

    // drawn, not a character (see the check mark), at any DPI
    R.Right  := ARect.Right - dxCell*Theme.IndentSubmenuArrowPercents div 100;
    R.Left   := R.Right - ExtTall.cy;
    R.Top    := Y;
    R.Bottom := Y + ExtTall.cy;
    DrawSubmenuArrow(ACanvas, R);
  end;

  // block the OS drawing over the item: its submenu arrow (black, and wider
  // than our room with a high DPI) and its check mark
  Windows.ExcludeClipRect(ACanvas.Handle, ARect.Left, ARect.Top, ARect.Right, ARect.Bottom);
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.HandleMenuMeasureItem(Sender: TObject; ACanvas: TCanvas; var AWidth, AHeight: Integer);
var
  mi: TMenuItem;
  S: String;
  Size: TSize;
begin
  // the system menu font: the OS already measured the item with it
  if Theme.FontSize <= 0 then Exit;

  mi := Sender as TMenuItem;
  S  := mi.Caption;

  if S.Equals('-') then Exit;

  SetMenuFont(ACanvas);

  if not mi.IsInMenuBar then
  begin
    S := '     ' + S;

    if mi.ShortCut <> 0 then
      S += '  ' + ShortCutToText(mi.ShortCut);

    if mi.Count > 0 then
      S += ' >';
  end;

  Size    := ACanvas.TextExtent(S);
  AWidth  := Max(AWidth, Size.cx);
  AHeight := Max(AHeight, Size.cy);
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.FixMenuBarThemingWhiteLine(const AForm: TForm; const AReset: Boolean = False);
begin
  if not AReset then
    SubClassValid := SetWindowSubclass(AForm.Handle, @NewWndProc, CSubClassId, DWORD_PTR(AForm))
  else if SubClassValid then
  begin
    RemoveWindowSubclass(AForm.Handle, @NewWndProc, CSubClassId);
    SubClassValid := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWMenuTheming.DoPopupMenuHandler(Sender: TObject);
begin
  ApplyBackColor(TMenu(Sender).Handle);
end;

// -----------------------------------------------------------------------------

initialization
  MenuThemingInstance := TUWMenuTheming.Create;

// -----------------------------------------------------------------------------

finalization
  FreeAndNil(MenuThemingInstance);
  OnMenuPopupHandler := NIL;

// -----------------------------------------------------------------------------
{$ELSE}
interface
implementation
{$ENDIF}

end.

