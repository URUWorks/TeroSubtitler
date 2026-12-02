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

unit formCustomFileDlg;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls,
  UWSubtitleAPI.Formats, procLocalize;

type

  { TfrmCustomFileDlg }

  TfrmCustomFileDlgMode = (dmOpen, dmSave);

  TfrmCustomFileDlg = class(TForm)
    btnApply: TButton;
    btnCancel: TButton;
    btnOpenFile: TButton;
    cboFormat: TComboBox;
    cboEncoding: TComboBox;
    cboFPS: TComboBox;
    edtFileName: TEdit;
    lblEncoding: TLabel;
    lblFormat: TLabel;
    lblFileName: TLabel;
    lblFPS: TLabel;
    procedure btnOpenFileClick(Sender: TObject);
    procedure cboFormatSelect(Sender: TObject);
    procedure edtFileNameChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FDlgMode : TfrmCustomFileDlgMode;
  public
    FileName : String;
    Format   : TUWSubtitleFormats;
    Encoding : TEncoding;
    FPS      : Single;
    function Execute(const ADlgMode: TfrmCustomFileDlgMode = dmOpen): Boolean; // our showmodal function
  end;

var
  frmCustomFileDlg: TfrmCustomFileDlg;

// -----------------------------------------------------------------------------

implementation

uses
  procWorkspace, procTypes, UWSystem.Encoding, LCLTranslator, procFiles;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmCustomFileDlg }

// -----------------------------------------------------------------------------

procedure TfrmCustomFileDlg.FormCreate(Sender: TObject);
begin
  FileName := '';
  Format   := sfInvalid;
  Encoding := NIL;
  FPS      := -1;

  FillComboWithFPS(cboFPS, Workspace.FPS.InputFPS);
  FillComboWithEncodings(cboEncoding);
  FillComboWithFormats(cboFormat);
end;

// -----------------------------------------------------------------------------

procedure TfrmCustomFileDlg.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

function TfrmCustomFileDlg.Execute(const ADlgMode: TfrmCustomFileDlgMode = dmOpen): Boolean;
begin
  FDlgMode := ADlgMode;
  edtFileName.Text := FileName;

  if (ADlgMode = dmOpen) then
  begin
    Caption := lngOpenFile;
    btnApply.Caption := lngbtnLoad;
    cboEncoding.Items.Insert(0, lngDetect);
    cboFormat.Items.Insert(0, cboEncoding.Items[0]);
    cboEncoding.ItemIndex := 0;
    cboFormat.ItemIndex   := 0;
  end
  else
  begin
    Caption := lngSaveFile;
    btnApply.Caption := lngbtnSave;
    cboFormat.ItemIndex   := Integer(Workspace.DefFormat)-1; //frmMain.cboFormat.ItemIndex;
    cboEncoding.ItemIndex := Workspace.DefEncoding; //frmMain.cboEncoding.ItemIndex;
  end;

  if (ShowModal = mrOK) and (edtFileName.Text <> '') then
  begin
    FileName := edtFileName.Text;

    if (ADlgMode = dmOpen) then
    begin
      Format := TUWSubtitleFormats(cboFormat.ItemIndex);

      if cboEncoding.ItemIndex = 0 then
        Encoding := NIL
      else
        Encoding := GetCachedEncoding(Encodings[cboEncoding.ItemIndex-1].CPID);
    end
    else
    begin
      Format   := TUWSubtitleFormats(cboFormat.ItemIndex+1);
      Encoding := GetCachedEncoding(Encodings[cboEncoding.ItemIndex].CPID);
    end;

    if (cboFPS.ItemIndex >= 0) and (cboFPS.ItemIndex < Length(DefFPSList)) then
      FPS := DefFPSList[cboFPS.ItemIndex].FPS // it was the index, not the fps
    else
      FPS := -1;
    Result := True;
  end
  else
    Result := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmCustomFileDlg.btnOpenFileClick(Sender: TObject);
var
  OD : TOpenDialog;
  SD : TSaveDialog;
begin
  if (FDlgMode = dmOpen) then
  begin
    OD := TOpenDialog.Create(Self);
    try
      OD.Title  := lngOpenFile;
      OD.Filter := Subtitles.FillDialogFilter(lngAllSupportedFiles);
      OD.FilterIndex := cboFormat.ItemIndex+1;
      OD.FileName := ExtractFileName(edtFileName.Text);
      if OD.Execute then
        edtFileName.Text := OD.FileName;
    finally
      OD.Free;
    end;
  end
  else
  begin
    SD := TSaveDialog.Create(Self);
    try
      SD.Title  := lngSaveFile;
      SD.Filter := Subtitles.FillDialogFilter('');
      SD.FilterIndex := cboFormat.ItemIndex+1;
      SD.FileName := SaveDialogFileName(ExtractFileName(edtFileName.Text),
        GetSubtitleFormatExt(TUWSubtitleFormats(cboFormat.ItemIndex+1)));
      SD.Options := [ofOverwritePrompt, ofEnableSizing];
      if SD.Execute then
        edtFileName.Text := SD.FileName;
    finally
      SD.Free;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmCustomFileDlg.cboFormatSelect(Sender: TObject);
begin
  if (FDlgMode = dmSave) and (edtFileName.Text <> '') then
    edtFileName.Text := Subtitles.FixFileNameExtension(edtFileName.Text, TUWSubtitleFormats(cboFormat.ItemIndex+1));
end;

// -----------------------------------------------------------------------------

procedure TfrmCustomFileDlg.edtFileNameChange(Sender: TObject);
begin
  btnApply.Enabled := edtFileName.Text <> '';
end;

// -----------------------------------------------------------------------------

end.

