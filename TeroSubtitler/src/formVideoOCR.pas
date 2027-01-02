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
 *  Copyright (C) 2023-2027 URUWorks, uruworks@gmail.com.
 *}

unit formVideoOCR;

// Media > Hardcoded subtitles (OCR): the subtitles burned into the video
// that is open are searched (procVideoOCR) and opened in the OCR window

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  ComCtrls, Spin, LCLTranslator, procLocalize, procVideoOCR, BGRABitmap;

type

  { TfrmVideoOCR }

  TfrmVideoOCR = class(TForm)
    btnClose: TButton;
    btnScan: TButton;
    cboArea: TComboBox;
    cboStep: TComboBox;
    imgPreview: TImage;
    lblArea: TLabel;
    lblCustomArea: TLabel;
    lblAreaTop: TLabel;
    lblAreaBottom: TLabel;
    lblAreaLeft: TLabel;
    lblAreaRight: TLabel;
    spnAreaTop: TSpinEdit;
    spnAreaBottom: TSpinEdit;
    spnAreaLeft: TSpinEdit;
    spnAreaRight: TSpinEdit;
    lblBrightness: TLabel;
    lblHint: TLabel;
    lblPosition: TLabel;
    lblStatus: TLabel;
    lblStep: TLabel;
    lblTime: TLabel;
    pnlPreview: TPanel;
    prbProgress: TProgressBar;
    spnBrightness: TSpinEdit;
    tmrPreview: TTimer;
    trbPosition: TTrackBar;
    procedure btnCloseClick(Sender: TObject);
    procedure btnScanClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure SettingsChange(Sender: TObject);
    procedure AreaChange(Sender: TObject);
    procedure CustomAreaChange(Sender: TObject);
    procedure tmrPreviewTimer(Sender: TObject);
    procedure trbPositionChange(Sender: TObject);
  private
    FFileName    : String;
    FVideoWidth,
    FVideoHeight : Integer;
    FFPS         : Double;
    FDuration    : Int64;
    FFrame       : TBytes;  // the area of the frame shown, in gray
    FFrameTime   : Int64;   // its time, -1 none
    FFrameArea   : TVideoOCRArea;
    FFrameRect   : TVideoOCRRect; // its custom area
    FSettingArea : Boolean;       // the edits of the area are being filled
    FScanning    : Boolean;
    FCancel      : Boolean;
    FPreview     : TBGRABitmap; // shown, imgPreview uses its memory on Windows
    procedure ShowAreaRect;
    function GetCustomRect: TVideoOCRRect;
    function GetSettings: TVideoOCRSettings;
    procedure UpdatePreview(const AGrab: Boolean);
    procedure DoProgress(const APosition, AMax: Integer; var ACancel: Boolean);
    procedure SetScanning(const AValue: Boolean);
  public

  end;

var
  frmVideoOCR: TfrmVideoOCR;
  // what was found, opened in the OCR window once this one is closed (see
  // ShowVideoOCR)
  VideoOCRFound: TVideoOCRItems = NIL;
  VideoOCRFoundGeometry: TVideoOCRGeometry;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procDialogs, procSubtitle, formMain, Math,
  BGRABitmapTypes;

{$R *.lfm}

var
  // the last settings, while Tero is open
  LastArea       : TVideoOCRArea = voaBottomThird;
  LastCustom     : TVideoOCRRect = (Left: 0; Top: 67; Right: 100; Bottom: 100);
  LastBrightness : Integer = 190;
  LastStep       : Integer = 0; // index of cboStep

const
  Steps: array[0..2] of Integer = (1, 2, 4);

// -----------------------------------------------------------------------------

{ TfrmVideoOCR }

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.FormCreate(Sender: TObject);
begin
  VideoOCRFound := NIL;

  cboArea.Items.BeginUpdate;
  cboArea.Items.Add(lngVideoOCRBottomQuarter);
  cboArea.Items.Add(lngVideoOCRBottomThird);
  cboArea.Items.Add(lngVideoOCRBottomHalf);
  cboArea.Items.Add(lngVideoOCRTopThird);
  cboArea.Items.Add(lngVideoOCRWholeFrame);
  cboArea.Items.Add(lngVideoOCRCustomArea);
  cboArea.Items.EndUpdate;
  cboArea.ItemIndex := Ord(LastArea);
  // the area of the list in the edits (the custom one, the last used)
  FSettingArea := False;
  ShowAreaRect;

  cboStep.Items.BeginUpdate;
  cboStep.Items.Add(lngVideoOCREveryFrame);
  cboStep.Items.Add(lngVideoOCREvery2Frames);
  cboStep.Items.Add(lngVideoOCREvery4Frames);
  cboStep.Items.EndUpdate;
  cboStep.ItemIndex := LastStep;

  spnBrightness.Value := LastBrightness;

  FFrame := NIL;
  FFrameTime := -1;
  FScanning := False;
  FCancel := False;
  FPreview := NIL;
  lblStatus.Caption := '';

  with frmMain.MPV.Core do
  begin
    FFileName    := FileName;
    FVideoWidth  := GetVideoWidth;
    FVideoHeight := GetVideoHeight;
    FFPS         := GetVideoFPS;
    FDuration    := GetMediaLenInMs;
    trbPosition.Max := Max(1, FDuration div 100);
    trbPosition.Position := GetMediaPosInMs div 100;
  end;
  if FFPS <= 0 then FFPS := GetFPS;
  lblTime.Caption := GetTimeStr(trbPosition.Position * 100);
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
  // the frame of the player, with the subtitle that may be on it
  tmrPreview.Enabled := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // the scan first ends (the button cancels it)
  CanClose := not FScanning;
  if FScanning then FCancel := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  LastArea       := TVideoOCRArea(Max(0, cboArea.ItemIndex));
  if LastArea = voaCustom then LastCustom := GetCustomRect;
  LastBrightness := spnBrightness.Value;
  LastStep       := Max(0, cboStep.ItemIndex);
  tmrPreview.Enabled := False;
  imgPreview.Picture.Clear;
  if Assigned(FPreview) then FreeAndNil(FPreview);
  CloseAction := caFree;
  frmVideoOCR := NIL;
end;

// -----------------------------------------------------------------------------

function TfrmVideoOCR.GetSettings: TVideoOCRSettings;
begin
  Result.Area       := TVideoOCRArea(EnsureRange(cboArea.ItemIndex, 0, Ord(High(TVideoOCRArea))));
  Result.Custom     := GetCustomRect;
  Result.Brightness := spnBrightness.Value;
  Result.Step       := Steps[EnsureRange(cboStep.ItemIndex, 0, High(Steps))];
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.trbPositionChange(Sender: TObject);
begin
  lblTime.Caption := GetTimeStr(trbPosition.Position * 100);
  // the frame is read when the slider stops
  tmrPreview.Enabled := False;
  tmrPreview.Enabled := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.SettingsChange(Sender: TObject);
begin
  tmrPreview.Enabled := False;
  tmrPreview.Enabled := True;
end;

// -----------------------------------------------------------------------------

// More customisable area (tester list of 31/12): the edges of the area, in %
// of the frame. Choosing an area of the list shows its edges; changing an
// edge makes it a custom area (Custom), remembered while Tero is open

function TfrmVideoOCR.GetCustomRect: TVideoOCRRect;
begin
  Result.Top    := spnAreaTop.Value;
  Result.Bottom := spnAreaBottom.Value;
  Result.Left   := spnAreaLeft.Value;
  Result.Right  := spnAreaRight.Value;
  Result := VideoOCRValidRect(Result);
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.ShowAreaRect;
var
  r: TVideoOCRRect;
begin
  r.Left := 0;
  r.Right := 100;
  r.Top := 0;
  r.Bottom := 100;
  case TVideoOCRArea(EnsureRange(cboArea.ItemIndex, 0, Ord(High(TVideoOCRArea)))) of
    voaBottomQuarter : r.Top := 75;
    voaBottomThird   : r.Top := 67;
    voaBottomHalf    : r.Top := 50;
    voaTopThird      : r.Bottom := 33;
    voaCustom        : r := LastCustom;
  end;
  FSettingArea := True;
  try
    spnAreaTop.Value    := r.Top;
    spnAreaBottom.Value := r.Bottom;
    spnAreaLeft.Value   := r.Left;
    spnAreaRight.Value  := r.Right;
  finally
    FSettingArea := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.AreaChange(Sender: TObject);
begin
  ShowAreaRect;
  SettingsChange(Sender);
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.CustomAreaChange(Sender: TObject);
begin
  if FSettingArea then Exit;
  if cboArea.ItemIndex <> Ord(voaCustom) then
    cboArea.ItemIndex := Ord(voaCustom);
  LastCustom := GetCustomRect;
  SettingsChange(Sender);
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.tmrPreviewTimer(Sender: TObject);
begin
  tmrPreview.Enabled := False;
  if FScanning then Exit;
  // the frame is read again only when the time or the area changed
  UpdatePreview((FFrameTime <> trbPosition.Position * 100) or (FFrameArea <> GetSettings.Area) or
    ((FFrameArea = voaCustom) and not SameVideoOCRRect(FFrameRect, GetSettings.Custom)));
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.UpdatePreview(const AGrab: Boolean);
var
  s: TVideoOCRSettings;
  geo: TVideoOCRGeometry;
  mask: TBytes;
  bmp: TBGRABitmap;
  p: PBGRAPixel;
  x, y, i, n: Integer;
  g: Byte;
begin
  s := GetSettings;
  geo := VideoOCRGeometry(FVideoWidth, FVideoHeight, s.Area, s.Custom);

  if AGrab then
  begin
    FFrame := NIL;
    FFrameTime := trbPosition.Position * 100;
    FFrameArea := s.Area;
    FFrameRect := s.Custom;
    Screen.BeginWaitCursor;
    try
      if not VideoOCRGrabFrame(Tools.FFmpeg, FFileName, geo, s.Area, FFrameTime, FFrame) then
        FFrame := NIL;
    finally
      Screen.EndWaitCursor;
    end;
  end;

  if Length(FFrame) <> geo.Width * geo.Height then
  begin
    imgPreview.Picture.Clear;
    if Assigned(FPreview) then FreeAndNil(FPreview);
    lblStatus.Caption := '';
    Exit;
  end;

  mask := VideoOCRPreviewMask(FFrame, geo, s.Brightness);
  n := 0;
  bmp := TBGRABitmap.Create(geo.Width, geo.Height);
    for y := 0 to geo.Height-1 do
    begin
      p := bmp.ScanLine[y];
      for x := 0 to geo.Width-1 do
      begin
        i := y * geo.Width + x;
        if mask[i] = 1 then
        begin
          p^ := BGRA(0, 230, 60);
          Inc(n);
        end
        else
        begin
          // the frame darker, so the text found stands out
          g := FFrame[i] div 2;
          p^ := BGRA(g, g, g);
        end;
        Inc(p);
      end;
    end;
  bmp.InvalidateBitmap;
  imgPreview.Picture.Assign(bmp.Bitmap);
  if Assigned(FPreview) then FPreview.Free;
  FPreview := bmp;

  if n > 0 then
    lblStatus.Caption := lngVideoOCRTextFound
  else
    lblStatus.Caption := lngVideoOCRNoTextFound;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.DoProgress(const APosition, AMax: Integer; var ACancel: Boolean);
begin
  prbProgress.Max := Max(1, AMax);
  prbProgress.Position := Min(APosition, prbProgress.Max);
  Application.ProcessMessages;
  ACancel := FCancel;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.SetScanning(const AValue: Boolean);
begin
  FScanning := AValue;
  SetMainMenuBusy(AValue); // see procWorkspace
  btnScan.Enabled       := not AValue;
  cboArea.Enabled       := not AValue;
  spnAreaTop.Enabled    := not AValue;
  spnAreaBottom.Enabled := not AValue;
  spnAreaLeft.Enabled   := not AValue;
  spnAreaRight.Enabled  := not AValue;
  cboStep.Enabled       := not AValue;
  spnBrightness.Enabled := not AValue;
  trbPosition.Enabled   := not AValue;
  prbProgress.Position  := 0;
  prbProgress.Visible   := AValue;
  if AValue then
  begin
    btnClose.Caption := lngbtnCancel;
    btnClose.Tag := 1;
  end
  else
  begin
    btnClose.Caption := lngbtnClose;
    btnClose.Tag := 0;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.btnCloseClick(Sender: TObject);
begin
  if btnClose.Tag = 0 then
    Close
  else
    FCancel := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmVideoOCR.btnScanClick(Sender: TObject);
var
  s: TVideoOCRSettings;
  items: TVideoOCRItems;
  err: String;
  ok: Boolean;
begin
  if not FileExists(Tools.FFmpeg) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  s := GetSettings;
  FCancel := False;
  SetScanning(True);
  try
    ok := ScanVideoForSubtitles(Tools.FFmpeg, FFileName, FVideoWidth, FVideoHeight,
      FFPS, FDuration, s, @DoProgress, items, err);
  finally
    SetScanning(False);
  end;

  if not ok then
  begin
    if err <> '' then
      ShowErrorMessageDialog(Format(lngVideoOCRReadError, [err]));
    Exit;
  end;

  if Length(items) = 0 then
  begin
    ShowMessageDialog(lngVideoOCRNothingFound);
    Exit;
  end;

  // opened in the OCR window after this one (ShowVideoOCR)
  VideoOCRFound := items;
  VideoOCRFoundGeometry := VideoOCRGeometry(FVideoWidth, FVideoHeight, s.Area, s.Custom);
  Close;
end;

// -----------------------------------------------------------------------------

end.
