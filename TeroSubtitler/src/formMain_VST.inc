{*
 *  URUWorks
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
 *  Copyright (C) 2023-2027 URUWorks, uruworks@gmail.com.
 *}

// -----------------------------------------------------------------------------

{ PrepareVSTDraw }

// -----------------------------------------------------------------------------

{$IFNDEF WINDOWS}
// The mark of an entry with a note, a small red speech bubble. It was the
// character UC_BOOKMARK (U+1F5ED, outside the BMP), that the fonts of macOS
// don't have: a question mark was drawn instead (tester list of 24/12)
procedure DrawNoteMark(const ACanvas: TCanvas; const ARect: TRect; const ARight: Boolean);
var
  h, w, bh, x, y, r: Integer;
  OldBrush: TBrushStyle;
  OldColor, OldPen: TColor;
begin
  h  := ACanvas.TextHeight('W');
  w  := Max(Round(h * 0.8), 8);
  bh := Max(Round(h * 0.55), 5);
  r  := Max(bh div 3, 2);
  if ARight then
    x := ARect.Right - w - 1
  else
    x := ARect.Left + 2;
  y := ARect.Top + Max(Round(h * 0.12), 1);

  OldBrush := ACanvas.Brush.Style;
  OldColor := ACanvas.Brush.Color;
  OldPen   := ACanvas.Pen.Color;
  try
    ACanvas.Brush.Style := bsSolid;
    ACanvas.Brush.Color := clRed;
    ACanvas.Pen.Color   := clRed;
    ACanvas.RoundRect(x, y, x + w, y + bh, r, r);
    // the tail, down to the left
    ACanvas.Polygon([Point(x + (w div 4), y + bh - 1),
      Point(x + (w div 4), y + bh + Max(h div 4, 2)),
      Point(x + (w div 2), y + bh - 1)]);
  finally
    ACanvas.Brush.Style := OldBrush;
    ACanvas.Brush.Color := OldColor;
    ACanvas.Pen.Color   := OldPen;
  end;
end;

// -----------------------------------------------------------------------------
{$ENDIF}

procedure TfrmMain.VSTDrawInitialize(const ADrawMode: TVSTDrawMode);
var
  TextHeight: Integer;
begin
  VSTOptions.BackgroundBlock := NIL;
  VSTOptions.DrawMode := ADrawMode;

  VST.BeginUpdate;
  try
    VST.Header.Columns.Clear;
    VST.DefaultText := '';

    TextHeight := VST.Canvas.Font.GetTextHeight('W');
    if ADrawMode = dmList then
    begin
      VST.DefaultNodeHeight := (TextHeight*4);
      VST.Header.Height     := TextHeight+4;
      VST.Header.Options    := VST.Header.Options + [hoVisible];
      VST.TreeOptions.PaintOptions := VST.TreeOptions.PaintOptions + [toShowHorzGridLines];
      VST.OnGetText         := @VSTGetText;
      VST.OnBeforeCellPaint := @VSTBeforeCellPaint;
      VST.OnAfterItemPaint  := @VSTAfterItemPaint;
      VST.OnDrawText        := @VSTDrawText;

      VSTAddColumn(VST, lnghIndex, 80, taCenter, actShowColumnNumber.Checked);
      VSTAddColumn(VST, lnghTimes, 120, taCenter, actShowColumnTimes.Checked);
      VSTAddColumn(VST, lnghDuration, 90, taCenter, actShowColumnDuration.Checked);
      VSTAddColumn(VST, lnghStyleAndActor, 90, taCenter, actShowColumnStyleAndActor.Checked);
      VSTAddColumn(VST, lnghText, 200, taLeftJustify);
      VSTAddColumn(VST, lnghTranslation, 200, taLeftJustify, actTranslatorMode.Checked);
      VSTAddColumn(VST, lnghCPS, 50, taCenter, actShowColumnCPS.Checked);
      VSTAddColumn(VST, lnghWPM, 50, taCenter, actShowColumnWPM.Checked);
      VSTAddColumn(VST, lnghCPL, 50, taCenter, actShowColumnCPL.Checked);
    end
    else
    begin // dmBlock
      VST.DefaultNodeHeight := (TextHeight*6);
      VST.Header.Options    := VST.Header.Options - [hoVisible];
      VST.TreeOptions.PaintOptions := VST.TreeOptions.PaintOptions - [toShowHorzGridLines];
      VST.OnBeforeCellPaint := @VSTBeforeCellPaint_Block;
      VST.OnGetText         := NIL;
      VST.OnDrawText        := NIL;
    end;

    VSTSetNodeHeight(VST, VST.DefaultNodeHeight);
    {$IFDEF DARWIN}
    // #528: Cocoa keeps the space of the horizontal scroll bar at the bottom
    // of the list (even hidden) but doesn't subtract it from the client
    // height, so the last entry could not be scrolled fully into view
    TextHeight := GetSystemMetrics(SM_CYHSCROLL);
    if TextHeight < 16 then TextHeight := 16;
    VST.BottomSpace := TextHeight + 2;
    {$ENDIF}
    VST.UpdateRanges;
  finally
    VST.EndUpdate;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTDrawErrors(TargetCanvas: TCanvas; CellRect: TRect; AIndex: Integer; AX: Integer = 4; AW: Integer = 18; ALeftMargin: Integer = 4; ABottomMargin: Integer = 18);

  procedure DrawErrorIcon(const AImageList: TImageList; const AErrorType: TSubtitleErrorType);
  begin
    AImageList.Draw(TargetCanvas, CellRect.Left+AX, CellRect.Bottom-ABottomMargin, Integer(AErrorType))
  end;

var
  ET: TSubtitleErrorType;
begin
  if VSTOptions.DrawErrors then
  begin
    AX := ALeftMargin;
    for ET in Subtitles[AIndex].ErrorType do
    begin
      if ColorThemeInstance.GetRealColorMode = cmDark then
        DrawErrorIcon(ImageList_ET_Dark, ET)
      else
        DrawErrorIcon(ImageList_ET_Default, ET);

      Inc(AX, AW);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTDrawValidateIcon(TargetCanvas: TCanvas; CellRect: TRect; AX, AY, AIndex: Integer);
var
  idx: Integer;
begin
  if (Subtitles[AIndex].Data > 0) then
    idx := 72
  else
    idx := 73;

  if ColorThemeInstance.GetRealColorMode = cmDark then
    ImageList_Dark.Draw(TargetCanvas, AX, AY, idx)
  else
    ImageList_Default.Draw(TargetCanvas, AX, AY, idx);
end;

// -----------------------------------------------------------------------------

{ Classic Draw (with columns) }

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
begin
  // I take values directly in "DrawText" because from here clip the var string
  CellText := ' ';
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTBeforeCellPaint(Sender: TBaseVirtualTree;
  TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  CellPaintMode: TVTCellPaintMode; CellRect: TRect; var ContentRect: TRect);
begin
  // row background color
  if (Column = 5) or (Node^.Index mod 2 = 0) then
    VSTPaintCell(TargetCanvas, CellRect, ColorThemeInstance.Colors.Form);

  // selection color
  if vsSelected in Node^.States then
    VSTPaintCell(TargetCanvas, CellRect, ColorThemeInstance.Colors.Highlight);

  // marked
  if (Column = 0) and Subtitles[Node^.Index].Marked then
    VSTPaintCell(TargetCanvas, Rect(CellRect.Left, CellRect.Top, CellRect.Left+3, CellRect.Bottom), clBlue);

  // forced: the other side of the cell
  if (Column = 0) and Subtitles[Node^.Index].Forced then
    VSTPaintCell(TargetCanvas, Rect(CellRect.Right-3, CellRect.Top, CellRect.Right, CellRect.Bottom), ForcedEntryColor);

  // validate icon
  if (Column = 5) and Workspace.TranslatorMode and TMX.Ready then
    VSTDrawValidateIcon(TargetCanvas, CellRect, CellRect.Right-18, 2, Node^.Index);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTAfterItemPaint(Sender: TBaseVirtualTree;
  TargetCanvas: TCanvas; Node: PVirtualNode; const ItemRect: TRect);
begin
  // icon errors
  if VSTOptions.DrawErrors then
    VSTDrawErrors(TargetCanvas, ItemRect, Node^.Index);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTDrawText(Sender: TBaseVirtualTree; TargetCanvas: TCanvas;
  Node: PVirtualNode; Column: TColumnIndex; const CellText: String;
  const CellRect: TRect; var DefaultDraw: Boolean);

var
  TS : TTextStyle;
  R : TRect;
  c : TColor;
  TextHeight : Integer;
  oldColor : TColor;
  iArray : TIntegerDynArray;
  i : Integer;

  procedure DrawCPS(const Original: Boolean);
  var
    cps: Double;
  begin
    if Original then
      cps := Subtitles.TextCPS[Node^.Index, AppOptions.Conventions.CPSLineLenStrategy]
    else
      cps := Subtitles.TranslationCPS[Node^.Index, AppOptions.Conventions.CPSLineLenStrategy];

    c := TargetCanvas.Font.Color;
    if cps > AppOptions.Conventions.MaxCPS then
      TargetCanvas.Font.Color := clRed;

    TargetCanvas.TextRect(R, R.Left, R.Top, Format('%.2f', [cps], FormatSettings), TS);
    TargetCanvas.Font.Color := c;
  end;

  procedure DrawWPM(const Original: Boolean);
  var
    wpm: Double;
  begin
    if Original then
      wpm := Subtitles.TextWPM[Node^.Index]
    else
      wpm := Subtitles.TranslationWPM[Node^.Index];

    TargetCanvas.TextRect(R, R.Left, R.Top, Format('%.2f', [wpm], FormatSettings), TS);
  end;

begin
  DefaultDraw := False;
  TargetCanvas.Brush.Style := bsClear;

  if vsSelected in Node^.States then
    TargetCanvas.Font.Color := ColorThemeInstance.Colors.HighlightText
  else
    TargetCanvas.Font.Color := ColorThemeInstance.Colors.Text;

  FillByte(TS, SizeOf(TTextStyle), 0);
  TS.EndEllipsis := True;
  //TS.RightToLeft := Application.IsRightToLeft or Subtitles.IsRightToLeft; // is correct?
  R := CellRect;
  TextHeight := VST.Canvas.Font.GetTextHeight('W');

  case Column of
    0: begin
         TargetCanvas.Font.Style := TargetCanvas.Font.Style + [fsBold];
         TS.Layout := tlTop;
         // Note
         if not Subtitles[Node^.Index].Notes.IsEmpty then
         begin
           c := TargetCanvas.Font.Color;
           TargetCanvas.Font.Color := clRed;
           TS.Alignment := taLeftJustify;
           {$IFDEF WINDOWS}
           TargetCanvas.TextRect(R, R.Left, R.Top, UC_BOOKMARK, TS);
           {$ELSE}
           DrawNoteMark(TargetCanvas, R, False);
           {$ENDIF}
           TargetCanvas.Font.Color := c;
         end;
         // #
         TS.Alignment := taRightJustify;
         TargetCanvas.TextRect(R, R.Left, R.Top, '#' + (Node^.Index+1).ToString, TS);
         // Pause
         if Node^.Index < (VST.RootNodeCount-1) then
         begin
           R.Top := TextHeight;
           if (etPauseTooShort in Subtitles[Node^.Index].ErrorType) then TargetCanvas.Font.Color := clRed;
           TargetCanvas.Font.Style := TargetCanvas.Font.Style - [fsBold];
           TargetCanvas.TextRect(R, R.Left, R.Top, GetPauseTimeStr(Node^.Index, True), TS);
         end;
       end;
    1: begin
         // Times
         oldColor := TargetCanvas.Font.Color;
         TS.Alignment := taCenter;
         TS.Layout := tlTop;
         if (etBadValues in Subtitles[Node^.Index].ErrorType) then
           TargetCanvas.Font.Color := clRed;

         if (etOverlapping in Subtitles[Node^.Index].ErrorType) then
         begin
           if (etOverlappingWithPrev in Subtitles[Node^.Index].ErrorType) then
             TargetCanvas.Font.Color := clRed;
           TargetCanvas.TextRect(R, R.Left, R.Top, GetInitialTimeStr(Node^.Index), TS);
           TargetCanvas.Font.Color := oldColor;

           if (etOverlappingWithNext in Subtitles[Node^.Index].ErrorType) then
             TargetCanvas.Font.Color := clRed;
           R.Top := TextHeight;
           TargetCanvas.TextRect(R, R.Left, R.Top, GetFinalTimeStr(Node^.Index), TS);
           TargetCanvas.Font.Color := oldColor;
         end
         else
           TargetCanvas.TextRect(R, R.Left, R.Top, GetInitialTimeStr(Node^.Index) + sLineBreak + GetFinalTimeStr(Node^.Index), TS);
       end;
    2: begin
         // Duration
         TS.Alignment := taCenter;
         TS.Layout := tlTop;
         if (etTimeTooLong in Subtitles[Node^.Index].ErrorType) then TargetCanvas.Font.Color := clRed;
         TargetCanvas.TextRect(R, R.Left, R.Top, GetDurationTimeStr(Node^.Index, True), TS);
       end;
    3: begin
         // Style & Actor
         TS.Alignment := taCenter;
         TS.Layout := tlTop;
         TargetCanvas.TextRect(R, R.Left, R.Top, Subtitles[Node^.Index].Style, TS);
         R.Top := TextHeight;
         //TargetCanvas.Font.Style := TargetCanvas.Font.Style + [TFontStyle.fsBold];
         TargetCanvas.TextRect(R, R.Left, R.Top, Subtitles[Node^.Index].Actor, TS);
         //TargetCanvas.Font.Style := TargetCanvas.Font.Style - [TFontStyle.fsBold];
       end;
    4: begin
         // Text
         if VSTOptions.DrawTags then
           DrawASSText(TargetCanvas, R, Subtitles[Node^.Index].Text)
         else
         begin
           TS.Alignment := taLeftJustify;
           TS.Layout := tlTop;
           //TargetCanvas.Font.Style := TargetCanvas.Font.Style + [fsBold];
           TargetCanvas.TextRect(R, R.Left, R.Top, Subtitles[Node^.Index].Text, TS);
         end;
       end;
    5: begin
         // Translation
         R.Right := (R.Right - 16);
         if VSTOptions.DrawTags then
           DrawASSText(TargetCanvas, R, Subtitles[Node^.Index].Translation)
         else
         begin
           TS.Alignment := taLeftJustify;
           TS.Layout := tlTop;
           //TargetCanvas.Font.Style := TargetCanvas.Font.Style + [fsBold];
           TargetCanvas.TextRect(R, R.Left, R.Top, Subtitles[Node^.Index].Translation, TS);
         end;
       end;
    6: begin
         // CPS
         TS.Alignment := taCenter;
         TS.Layout := tlTop;
         DrawCPS(True);
         if WorkSpace.TranslatorMode then
         begin
           R.Top := TextHeight;
           DrawCPS(False);
         end;
       end;
    7: begin
         // WPM
         TS.Alignment := taCenter;
         TS.Layout := tlTop;
         DrawWPM(True);
         if WorkSpace.TranslatorMode then
         begin
           R.Top := TextHeight;
           DrawWPM(False);
         end;
       end;
    8: begin
         // CPL
         TS.Alignment := taRightJustify;
         TS.Layout := tlTop;
         if (etBreakLongLines in Subtitles[Node^.Index].ErrorType) then
         begin
           c := TargetCanvas.Font.Color;

           if WorkSpace.TranslatorMode then
           begin
             iArray := GetLengthForEachLineIntArray(Subtitles[Node^.Index].Translation, sLineBreak, '');
             for i := 0 to High(iArray) do
             begin
               if iArray[i] > GetCPL(AppOptions.Conventions, Subtitles[Node^.Index].Translation) then
                 TargetCanvas.Font.Color := clRed;

               TargetCanvas.TextRect(R, R.Left, R.Top, iArray[i].ToString, TS);
               R.Top += TextHeight;
               TargetCanvas.Font.Color := c;
             end;
             TS.Alignment := taLeftJustify;
             R := CellRect;
           end;

           iArray := GetLengthForEachLineIntArray(Subtitles[Node^.Index].Text, sLineBreak, '');
           for i := 0 to High(iArray) do
           begin
             if iArray[i] > GetCPL(AppOptions.Conventions, Subtitles[Node^.Index].Text) then
               TargetCanvas.Font.Color := clRed;

             TargetCanvas.TextRect(R, R.Left, R.Top, iArray[i].ToString, TS);
             R.Top += TextHeight;
             TargetCanvas.Font.Color := c;
           end;

           SetLength(iArray, 0);
         end
         else
         begin
           if WorkSpace.TranslatorMode then
           begin
             TargetCanvas.TextRect(R, R.Left, R.Top, GetLengthForEachLine(Subtitles[Node^.Index].Translation, sLineBreak, ''), TS);
             TS.Alignment := taLeftJustify;
           end;
           TargetCanvas.TextRect(R, R.Left, R.Top, GetLengthForEachLine(Subtitles[Node^.Index].Text, sLineBreak, ''), TS);
         end;
       end;
  end;
end;

// -----------------------------------------------------------------------------

{ Block Draw (without columns) }

// -----------------------------------------------------------------------------

procedure DrawBGRABlock(var ABMP: TBGRABitmap; const ACanvas: TCanvas);
const
  shadow = 2;
  dist   = 3;
  rxy    = 2;
begin
  if not Assigned(ABMP) then
    ABMP := TBGRABitmap.Create(ACanvas.Width, ACanvas.Height, ColorToBGRA(ColorThemeInstance.Colors.Window))
  else
  begin
    ABMP.SetSize(ACanvas.Width, ACanvas.Height);
    ABMP.Fill(cssWhite);
  end;

  ABMP.RoundRectAntialias(dist+shadow, dist+shadow,
    ABMP.Width-dist, ABMP.Height-dist, rxy, rxy,
    BGRA(60, 60, 60), 1, BGRA(60, 60, 60), [rrTopLeftSquare, rrTopRightSquare]);

  BGRAreplace(ABMP, ABMP.FilterBlurRadial(3, 3, rbFast));

  ABMP.RoundRectAntialias(dist, dist, ACanvas.Width-dist-shadow, ACanvas.Height-dist-shadow,
    rxy, rxy, ColorThemeInstance.Colors.ItemBackground, 2, ColorThemeInstance.Colors.ItemBackground, [rrTopLeftSquare, rrTopRightSquare]);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTBeforeCellPaint_Block(Sender: TBaseVirtualTree;
  TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  CellPaintMode: TVTCellPaintMode; CellRect: TRect; var ContentRect: TRect);

const
  margin =3;

var
  R, rr : TRect;
  cy    : Integer;
  tl    : TTextStyle;
  w, h  : Integer;

  procedure DrawCPS(const Original: Boolean);
  var
    cps: Double;
  begin
    if Original then
      cps := Subtitles.TextCPS[Node^.Index, AppOptions.Conventions.CPSLineLenStrategy]
    else
      cps := Subtitles.TranslationCPS[Node^.Index, AppOptions.Conventions.CPSLineLenStrategy];

    TargetCanvas.TextRect(rr, rr.Left, rr.Top, Format('%.2f', [cps], FormatSettings), TL);
  end;

  procedure DrawWPM(const Original: Boolean);
  var
    wpm: Double;
  begin
    if Original then
      wpm := Subtitles.TextWPM[Node^.Index]
    else
      wpm := Subtitles.TranslationWPM[Node^.Index];

    TargetCanvas.TextRect(rr, rr.Left, rr.Top, Format('%.2f', [wpm], FormatSettings), TL);
  end;

begin
  if not Assigned(VSTOptions.BackgroundBlock) or (VSTOptions.RepaintBckgBlock) then
  begin
    DrawBGRABlock(VSTOptions.BackgroundBlock, TargetCanvas);
    VSTOptions.RepaintBckgBlock := False;
  end;

  VSTOptions.BackgroundBlock.Draw(TargetCanvas, 0, 0);

  // header
  if vsSelected in Node^.States then
  begin
    TargetCanvas.Brush.Color := ColorThemeInstance.Colors.ItemSelHeader;
    TargetCanvas.Font.Color  := ColorThemeInstance.Colors.HighlightText;
  end
  else
  begin
    TargetCanvas.Brush.Color := ColorThemeInstance.Colors.ItemHeader;
    TargetCanvas.Font.Color  := ColorThemeInstance.Colors.Text;
  end;

  w := 0;
  h := 0;
  TargetCanvas.Font.GetTextSize('W', w, h);
  cy := h + (margin*3);
  R := ContentRect;
  R.Left := R.Left -1 ;
  R.Right := R.Right - margin - 2;
  R.Top := R.Top+margin;
  R.Bottom := cy;
  TargetCanvas.FillRect(R);

  TargetCanvas.Brush.Style := bsClear;
  TargetCanvas.Pen.Color   := ColorThemeInstance.Colors.Text;
  TargetCanvas.Font.Style  := [fsBold];
  R.Left := R.Left + 4 ;

  tl.Layout     := tlCenter;
  tl.Alignment  := taCenter;
  tl.SingleLine := True;

  // marked
  if Subtitles[Node^.Index].Marked then
    VSTPaintCell(TargetCanvas, Rect(CellRect.Left, CellRect.Top+3, CellRect.Left+3, CellRect.Bottom-3), clBlue);
  // forced
  if Subtitles[Node^.Index].Forced then
    VSTPaintCell(TargetCanvas, Rect(CellRect.Left+4, CellRect.Top+3, CellRect.Left+7, CellRect.Bottom-3), ForcedEntryColor);
  // #
  if actShowColumnNumber.Checked then
  begin
    rr := Rect(R.Left - Margin + 2, R.Top , R.Left + w * 2, R.Bottom);
    TargetCanvas.TextRect(rr, rr.Left, rr.Top, '#' + (Node^.Index+1).ToString, tl);
  end;
  // IT
  if actShowColumnTimes.Checked then
  begin
    rr.Left := rr.Right + 25;
    rr.Right := rr.Left + 80;
    TargetCanvas.TextRect(rr, rr.Left, rr.Top, GetInitialTimeStr(Node^.Index), tl);
  end;
  // D
  if actShowColumnDuration.Checked then
  begin
    rr.Left := rr.Right + 25;
    rr.Right := rr.Left + 50;
    TargetCanvas.TextRect(rr, rr.Left, rr.Top, GetDurationTimeStr(Node^.Index, True), tl);
  end;
  // FT
  if actShowColumnTimes.Checked then
  begin
    rr.Left := rr.Right + 25;
    rr.Right := rr.Left + 80;
    TargetCanvas.TextRect(rr, rr.Left, rr.Top, GetInitialTimeStr(Node^.Index), tl);
  end;
  // CPS
  if actShowColumnCPS.Checked then
  begin
    rr.Left := rr.Right + 25;
    rr.Right := rr.Left + 40;
    DrawCPS(True);
  end;
  // WPM
  if actShowColumnWPM.Checked then
  begin
    rr.Left := rr.Right + 25;
    rr.Right := rr.Left + 40;
    DrawWPM(True);
  end;
  // CPL
  if actShowColumnCPL.Checked then
  begin
    rr.Left := rr.Right + 25;
    rr.Right := rr.Left + 40;
    TargetCanvas.TextRect(rr, rr.Left, rr.Top, GetLengthForEachLine(Subtitles[Node^.Index].Text), tl);
  end;
  // Text
  TargetCanvas.Font.Color  := ColorThemeInstance.Colors.Text;
  tl.Layout     := tlTop;
  tl.Alignment  := taLeftJustify;
  tl.SingleLine := False;
  ContentRect.Left := ContentRect.Left + margin;
  ContentRect.Top  := cy;
  TargetCanvas.TextRect(ContentRect, ContentRect.Left, ContentRect.Top, Subtitles[Node^.Index].Text, tl);
  // Icon Errors
  if VSTOptions.DrawErrors then
    VSTDrawErrors(TargetCanvas, CellRect, Node^.Index, 4, 18, 6, 24);
  // Note
  TargetCanvas.Font.Style := TargetCanvas.Font.Style + [fsBold];
  if not Subtitles[Node^.Index].Notes.IsEmpty then
  begin
    rr := R;
    rr.Right -= 4;
    TargetCanvas.Font.Color := clRed;
    tl.Alignment := taRightJustify;
    {$IFDEF WINDOWS}
    TargetCanvas.TextRect(rr, r.Left, r.Top, UC_BOOKMARK, tl);
    {$ELSE}
    DrawNoteMark(TargetCanvas, rr, True);
    {$ENDIF}
  end;

end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTResize(Sender: TObject);
var
  i, NewWidth: Integer;
begin
  if VSTOptions.DrawMode = dmBlock then
    VSTOptions.RepaintBckgBlock := True
  else
  begin
    if VST.Header.Columns.Count = 0 then Exit;

    NewWidth := 0;
    for i := 0 to VST.Header.Columns.Count-1 do // All except "Text / Translation"
      if not (i in [4..5]) and (coVisible in VST.Header.Columns[i].Options) then
        NewWidth := NewWidth + VST.Header.Columns[i].Width;

    NewWidth := (VST.Width-NewWidth) - (GetSystemMetrics(SM_CXVSCROLL)+5);
    if actTranslatorMode.Checked then NewWidth := NewWidth div 2;

    for i := 4 to 5 do // Text & Translation
      VST.Header.Columns[i].Width := NewWidth;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTHeaderDrawQueryElements(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
begin
  if ColorThemeInstance.GetRealColorMode = cmDark then
    Elements := [hpeBackground];
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTAdvancedHeaderDraw(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
begin
  if (hpeBackground in Elements) then
  begin
    PaintInfo.TargetCanvas.Brush.Color := ColorThemeInstance.Colors.Window;

    if Assigned(PaintInfo.Column) then
      DrawFrameControl(PaintInfo.TargetCanvas.Handle, PaintInfo.PaintRectangle, DFC_BUTTON, DFCS_FLAT or DFCS_ADJUSTRECT);

    PaintInfo.TargetCanvas.FillRect(PaintInfo.PaintRectangle);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTFocusChanged(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex);
begin
  // VSTSelectNode calls it once when it finishes
  if VSTSelectingNode then Exit;

  if VST.Enabled then
  begin
    VSTBeginUpdate(VST);
    try
      if VST.SelectedCount > 1 then
      begin
        mmoText.Text        := '';
        mmoTranslation.Text := '';
      end;
      UpdateValues;
    finally
      VSTEndUpdate(VST);
    end;
    SelectFocusedEntryInWAVE;
  end;
end;

// -----------------------------------------------------------------------------

// one entry selected in the list: selected in the timeline too, which only a
// double click did (several are shown by UpdateWAVEMultiSelection). The
// timeline only scrolls to it if it's out of view, as with the keys (tester
// list of 26/12)
procedure TfrmMain.SelectFocusedEntryInWAVE;
var
  idx: Integer;
begin
  if (VST.SelectedCount <> 1) or not WAVE.IsTimeLineEnabled or WAVE.IsMouseDown then Exit;

  idx := VSTFocusedNode(VST);
  if not Subtitles.ValidIndex(idx) or (WAVE.SelectedItem = Subtitles.ItemPointer[idx]) then Exit;

  WAVE.SelectSubtitle(idx, True, not WAVE.IsTimeInView(Subtitles[idx].InitialTime));
end;

// -----------------------------------------------------------------------------

// a horizontal line as wide as the widest line of AText, in the font of the
// hints (the hint of the list is plain text: no bold, no drawn line)
function HintSeparator(const AText: String): String;
const
  LineChar = #$E2#$94#$80; // U+2500, box drawings light horizontal
var
  bmp: TBitmap;
  sl: TStringList;
  i, w, cw: Integer;
begin
  Result := '';
  w := 0;
  cw := 0;
  bmp := TBitmap.Create;
  sl := TStringList.Create;
  try
    sl.Text := AText;
    bmp.SetSize(1, 1);
    bmp.Canvas.Font := Screen.HintFont;
    for i := 0 to sl.Count-1 do
      w := Max(w, bmp.Canvas.TextWidth(sl[i]));
    cw := bmp.Canvas.TextWidth(LineChar);
  finally
    sl.Free;
    bmp.Free;
  end;

  if cw <= 0 then cw := 8;
  for i := 1 to EnsureRange(w div cw, 8, 200) do
    Result += LineChar;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTGetHint(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex; var LineBreakStyle: TVTTooltipLineBreakStyle;
  var HintText: String);

  procedure SetHintText(const S: String);
  begin
    if HintText = '' then
      HintText := S
    else
      HintText += sLineBreak + S;
  end;

begin
  LineBreakStyle := hlbForceSingleLine;
  HintText := '';
  with Subtitles[Node^.Index] do
  begin
    if Forced then SetHintText(lngForcedEntry);
    if ErrorType <> [] then
    begin
      if etBadValues           in ErrorType then SetHintText(lngasBadValues);
      if etTimeTooLong         in ErrorType then SetHintText(lngasTimeTooLong);
      if etTimeTooShort        in ErrorType then SetHintText(lngasTimeTooShort);
      if etPauseTooShort       in ErrorType then SetHintText(lngasGapTooShort);
      if etMaxCPS              in ErrorType then SetHintText(lngasMaxCPS);
      if etOverlappingWithPrev in ErrorType then SetHintText(lngasOverlappingWithPrev);
      if etOverlappingWithNext in ErrorType then SetHintText(lngasOverlappingWithNext);
      if etFixTags             in ErrorType then SetHintText(lngasFixTags);
      if etEmpty               in ErrorType then SetHintText(lngfsetEmpty);
      if etUnbreak             in ErrorType then SetHintText(Format(lngfsetUnbreak, [GetCPL(AppOptions.Conventions, '')]));
      if etUnnecessarySpaces   in ErrorType then SetHintText(lngasUnnecessarySpaces);
      if etUnnecessaryDots     in ErrorType then SetHintText(lngasUnnecessaryDots);
      if etRepeatedChars       in ErrorType then SetHintText(lngasRepeatedChars);
      if etProhibitedChars     in ErrorType then SetHintText(lngasProhibitedChars);
      if etHearingImpaired     in ErrorType then SetHintText(lngasHearingImpaired);
      if etBreakLongLines      in ErrorType then SetHintText(lngasBreakLongLines);
      if etRepeatedSubtitle    in ErrorType then SetHintText(lngasRepeatedEntry);
      if etEllipsesSingleSmartCharacter in ErrorType then SetHintText(lngasEllipsesSingleSmartCharacter);
      if etMaxLines            in ErrorType then SetHintText(lngasMaxLines);
      if etOCR                 in ErrorType then SetHintText(lngasOCR);
    end;

    // the note apart from the errors of the validation: under a line, with
    // its title (only an empty line separated them, tester list of 26/12)
    if not Notes.IsEmpty then
    begin
      if HintText <> '' then
        SetHintText(HintSeparator(HintText + sLineBreak + lngNotes + ':' +
          sLineBreak + Notes));
      SetHintText(lngNotes + ':' + sLineBreak + Notes);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTDblClick(Sender: TObject);
var
  idx, it: Integer;
begin
  // without entries (the last one was deleted) or without a focused one,
  // a double click in the empty area of the list does nothing (#506)
  idx := VSTFocusedNode(VST);
  if not Subtitles.ValidIndex(idx) then Exit;

  if WAVE.IsPeakDataLoaded then
    WAVE.SelectSubtitle(idx, True, True);

  it := Subtitles.ItemPointer[idx]^.InitialTime;
  MPV.Core.SetMediaPosInMs(EntryToVideoMS(it));

  FocusMemo;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.VSTContextPopup(Sender: TObject; MousePos: TPoint;
  var Handled: Boolean);
var
  Node: PVirtualNode;
begin
  Node := VST.GetNodeAt(MousePos);
  if Assigned(Node) then
  begin
    if not VST.Selected[Node] then
    begin
      VST.ClearSelection;
      VST.Selected[Node] := True;
    end;
  end
  else
    Handled := True;
end;

// -----------------------------------------------------------------------------

