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

unit formExportSUP;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Spin, Menus,
  UWTextBox, UWSubtitleAPI, LCLTranslator, procLocalize;

type

  { TfrmExportSUP }

  TfrmExportSUP = class(TForm)
    btnRes: TButton;
    btnSave: TButton;
    btnClose: TButton;
    cboFont: TComboBox;
    lblStatus: TLabel;
    lblFont: TLabel;
    lblSafeArea: TLabel;
    lblFontSize: TLabel;
    lblX: TLabel;
    lblVideoRes: TLabel;
    popRes: TPopupMenu;
    spnFontSize: TSpinEdit;
    spnTop: TSpinEdit;
    spnBottom: TSpinEdit;
    spnWidth: TSpinEdit;
    spnHeight: TSpinEdit;
    spnLeft: TSpinEdit;
    spnRight: TSpinEdit;
    ttbPreview: TUWTextBox;
    procedure btnCloseClick(Sender: TObject);
    procedure btnResClick(Sender: TObject);
    procedure btnSaveClick(Sender: TObject);
    procedure cboFontSelect(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    StatusString: String;
    SaveFolder: String;
    procedure ResItemClick(Sender: TObject);
    procedure SetControlsEnabled(const AValue: Boolean);
    procedure WriteSUPFile(const AFileName: String);
    procedure WriteImageFiles(const AFileName: String; const AVobSub: Boolean);
    procedure OpenFolderClick(Sender: TObject);
  public

  end;

var
  frmExportSUP: TfrmExportSUP;

// -----------------------------------------------------------------------------

implementation

uses
  procWorkspace, procTypes, UWSystem.Encoding, procCustomFormat, procDialogs,
  BlurayPGSParser, BlurayPGSParser.Types, BGRABitmapTypes, LCLIntf, procFiles,
  procImageSubtitles, UWSubtitleAPI.Utils, BGRABitmap;

const
  // the save dialog: Blu-ray SUP, BDN XML (and PNG) or VobSub (.idx and .sub)
  TBDNExt    = '.xml';
  TVobSubExt = '.idx';

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmExportSUP }

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.FormCreate(Sender: TObject);
var
  i: Integer;
  m: TMenuItem;
begin
  cboFont.Items.Assign(Screen.Fonts);
  i := cboFont.Items.IndexOf('Verdana');
  if i >= 0 then
    cboFont.ItemIndex := i
  else
    cboFont.ItemIndex := 0;

  popRes.Items.Clear;
  for i := 0 to High(TResolutionList) do
  begin
    m := TMenuItem.Create(popRes);
    m.Caption := TResolutionList[i].Name;
    m.Tag := i;
    m.OnClick := @ResItemClick;
    popRes.Items.Add(m);
  end;

  StatusString := lngWriteStatus;
  SaveFolder := '';

  lblStatus.Hide;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  frmExportSUP := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
  ttbPreview.BackColor := Color;
  cboFontSelect(NIL);
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.btnResClick(Sender: TObject);
begin
  popRes.PopUp;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.btnSaveClick(Sender: TObject);
var
  SD : TSaveDialog;
  Ext : String;
begin
  SD := TSaveDialog.Create(NIL);
  try
    SD.Title  := lngSaveFile;
    SD.Filter := Format('%s (*%s)|*%s|%s (*%s)|*%s|%s (*%s)|*%s', [
      'Blu-ray SUP', TBluRayExt, TBluRayExt,
      'BDN XML + PNG', TBDNExt, TBDNExt,
      'VobSub (idx/sub)', TVobSubExt, TVobSubExt]);
    SD.FilterIndex := 1;
    SD.FileName := SaveDialogFileName(ChangeFileExt(ExtractFileName(SubtitleInfo.Text.FileName), TBluRayExt), TBluRayExt);
    SD.Options := [ofOverwritePrompt, ofEnableSizing];
    if SD.Execute then
    begin
      case SD.FilterIndex of
        2 : Ext := TBDNExt;
        3 : Ext := TVobSubExt;
      else
        Ext := TBluRayExt;
      end;
      // the extension of the chosen type (the name proposed is .sup); also
      // macOS: the dialog doesn't always add the extension (#3)
      if (SD.FilterIndex in [2, 3]) and SameText(ExtractFileExt(SD.FileName), TBluRayExt) then
        SD.FileName := ChangeFileExt(SD.FileName, Ext);
      SD.FileName := EnsureSaveFileExt(SD.FileName, Ext);
      if SD.FileName.IsEmpty then Exit;
      SetControlsEnabled(False);
      SaveFolder := ExtractFileDir(SD.FileName);
      lblStatus.Show;
      ttbPreview.Hide;

      case SD.FilterIndex of
        2 : WriteImageFiles(SD.FileName, False);
        3 : WriteImageFiles(SD.FileName, True);
      else
        WriteSUPFile(SD.FileName);
      end;

      SetControlsEnabled(True);
      ShowMessageDialog(lngFileSavedSuccessfully, '', lngOpenContainingFolder, @OpenFolderClick);
      Close;
    end;
  finally
    SD.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.cboFontSelect(Sender: TObject);
begin
  ttbPreview.Font.Name := cboFont.Text;
  ttbPreview.Font.Size := spnFontSize.Value;
  ttbPreview.ReDraw;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.ResItemClick(Sender: TObject);
begin
  with TResolutionList[TMenuItem(Sender).Tag] do
  begin
    spnWidth.Value  := Width;
    spnHeight.Value := Height;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.SetControlsEnabled(const AValue: Boolean);
begin
  spnWidth.Enabled := AValue;
  spnHeight.Enabled := AValue;
  btnRes.Enabled := AValue;
  spnLeft.Enabled := AValue;
  spnTop.Enabled := AValue;
  spnRight.Enabled := AValue;
  spnBottom.Enabled := AValue;
  cboFont.Enabled := AValue;
  spnFontSize.Enabled := AValue;
  btnSave.Enabled := AValue;
  btnClose.Enabled := AValue;

  if not AValue then
    Cursor := crHourGlass
  else
    Cursor := crDefault;

  lblStatus.Cursor := Cursor;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.WriteSUPFile(const AFileName: String);
var
  fs : TFileStream;
  i, n : Integer;
  buf : TUWBGRAText;
begin
  fs := TFileStream.Create(AFileName, fmCreate or fmOpenReadWrite);
  try
    buf := TUWBGRAText.Create('', 0, 0, ttbPreview.Font, True);
    try
      n := 0;
      for i := 0 to Subtitles.Count-1 do
      begin
        buf.DrawBuffer(Subtitles[i].Text);
        WriteSUPDisplaySet(fs, n,
          Subtitles[i].InitialTime, Subtitles[i].FinalTime,
          buf.Bitmap, spnWidth.Value, spnHeight.Value,
          Rect(spnLeft.Value, spnTop.Value, spnRight.Value, spnBottom.Value),
          HAlignToAlignment(Subtitles[i].Align),
          VAlignToAlignment(Subtitles[i].VAlign),
          frf23976, 256, daFloydSteinberg,
          Subtitles[i].Forced); // shown also with the subtitles off
        Inc(n, 2);

        lblStatus.Caption := Format(StatusString, [i, Subtitles.Count]);
        Application.ProcessMessages;
      end;
    finally
      buf.Free;
    end;
  finally
    fs.Free;
  end;
end;

// -----------------------------------------------------------------------------

// BDN XML (the XML and one PNG for each entry) or VobSub (.idx and .sub), with
// the same image, margins and alignment as the SUP
procedure TfrmExportSUP.WriteImageFiles(const AFileName: String; const AVobSub: Boolean);
var
  i, X, Y : Integer;
  buf : TUWBGRAText;
  Margins : TRect;
  BDN : TBDNWriter;
  Vob : TVobSubWriter;
begin
  BDN := NIL;
  Vob := NIL;
  if AVobSub then
    Vob := TVobSubWriter.Create(AFileName, spnWidth.Value, spnHeight.Value, TimedTextLanguage(Subtitles))
  else
    BDN := TBDNWriter.Create(AFileName, spnWidth.Value, spnHeight.Value, Workspace.FPS.OutputFPS.FPS, TimedTextLanguage(Subtitles));
  try
    Margins := Rect(spnLeft.Value, spnTop.Value, spnRight.Value, spnBottom.Value);
    buf := TUWBGRAText.Create('', 0, 0, ttbPreview.Font, True);
    try
      for i := 0 to Subtitles.Count-1 do
      begin
        if Trim(Subtitles[i].Text) <> '' then
        begin
          buf.DrawBuffer(Subtitles[i].Text);
          ImagePosition(buf.Bitmap.Width, buf.Bitmap.Height, spnWidth.Value, spnHeight.Value,
            Margins, HAlignToAlignment(Subtitles[i].Align), VAlignToAlignment(Subtitles[i].VAlign), X, Y);
          if AVobSub then
            Vob.Add(buf.Bitmap, X, Y, Subtitles[i].InitialTime, Subtitles[i].FinalTime)
          else
            BDN.Add(buf.Bitmap, X, Y, Subtitles[i].InitialTime, Subtitles[i].FinalTime);
        end;

        lblStatus.Caption := Format(StatusString, [i, Subtitles.Count]);
        Application.ProcessMessages;
      end;
    finally
      buf.Free;
    end;
    if AVobSub then Vob.Finish else BDN.Finish;
  finally
    Vob.Free;
    BDN.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmExportSUP.OpenFolderClick(Sender: TObject);
begin
  OpenDocument(SaveFolder);
end;

// -----------------------------------------------------------------------------

end.

