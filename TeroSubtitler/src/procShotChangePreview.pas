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

unit procShotChangePreview;

// The frame of a shot change, in a small window above the timeline while the
// mouse is over its line: there is no need to show the row of thumbnails
// (View > Show thumbnails) to see where each shot starts

// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Types, Controls, Graphics, Forms, LCLType, Math;

type

  { TShotChangePreviewWindow }

  TShotChangePreviewWindow = class(THintWindow)
  private
    FBitmap : TBitmap;
    FText   : String;
    FX, FY, FBelowY : Integer;
    function GetPad: Integer;
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // shown centered on AScreenX, with its bottom on AScreenY (or its top
    // on ABelowY, if there is no room above)
    procedure ShowAt(const AScreenX, AScreenY, ABelowY: Integer; const AText: String);
    // the bitmap changed (loaded after it was shown): the new size
    procedure Refresh;
    property Bitmap: TBitmap read FBitmap;
  end;

// -----------------------------------------------------------------------------

implementation

// -----------------------------------------------------------------------------

{ TShotChangePreviewWindow }

// -----------------------------------------------------------------------------

constructor TShotChangePreviewWindow.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FBitmap   := TBitmap.Create;
  FText     := '';
  FX        := 0;
  FY        := 0;
  FBelowY   := 0;
  AutoHide  := False;
  Color     := Application.HintColor;
end;

// -----------------------------------------------------------------------------

destructor TShotChangePreviewWindow.Destroy;
begin
  FBitmap.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

function TShotChangePreviewWindow.GetPad: Integer;
begin
  Result := Max(Scale96ToScreen(4), 2);
end;

// -----------------------------------------------------------------------------

procedure TShotChangePreviewWindow.Paint;
var
  p, th, tw: Integer;
  R: TRect;
begin
  R := ClientRect;
  Canvas.Brush.Color := Color;
  Canvas.Brush.Style := bsSolid;
  Canvas.FillRect(R);
  Canvas.Pen.Color := clGray;
  Canvas.Frame(R);

  p := GetPad;
  if (FBitmap.Width > 0) and (FBitmap.Height > 0) then
    Canvas.Draw((R.Width - FBitmap.Width) div 2, p, FBitmap);

  Canvas.Font.Assign(Screen.HintFont);
  Canvas.Font.Color := Screen.HintFont.Color;
  if Canvas.Font.Color = clDefault then Canvas.Font.Color := clInfoText;
  Canvas.Brush.Style := bsClear;
  th := Canvas.TextHeight('Aj');
  tw := Canvas.TextWidth(FText);
  Canvas.TextOut((R.Width - tw) div 2, R.Height - p - th, FText);
end;

// -----------------------------------------------------------------------------

procedure TShotChangePreviewWindow.ShowAt(const AScreenX, AScreenY, ABelowY: Integer; const AText: String);
var
  p, w, h, th: Integer;
  R, M: TRect;
begin
  FText := AText;
  FX := AScreenX;
  FY := AScreenY;
  FBelowY := ABelowY;

  p := GetPad;
  Canvas.Font.Assign(Screen.HintFont);
  th := Canvas.TextHeight('Aj');
  w  := Max(FBitmap.Width, Canvas.TextWidth(AText)) + (p * 2);
  h  := th + (p * 2);
  if FBitmap.Height > 0 then
    h := h + FBitmap.Height + p;

  R := Rect(AScreenX - (w div 2), AScreenY - h, AScreenX - (w div 2) + w, AScreenY);
  // inside the screen of the timeline
  M := Screen.MonitorFromPoint(Point(AScreenX, AScreenY)).WorkareaRect;
  if R.Top < M.Top then
    R.SetLocation(R.Left, ABelowY);
  if R.Right > M.Right then
    R.SetLocation(M.Right - w, R.Top);
  if R.Left < M.Left then
    R.SetLocation(M.Left, R.Top);

  ActivateWithBounds(R, AText);
  Invalidate;
end;

// -----------------------------------------------------------------------------

procedure TShotChangePreviewWindow.Refresh;
begin
  if Visible then
    ShowAt(FX, FY, FBelowY, FText);
end;

// -----------------------------------------------------------------------------

end.
