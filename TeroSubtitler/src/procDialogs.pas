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
 *  Copyright (C) 2023-2026 URUWorks, uruworks@gmail.com.
 *}

unit procDialogs;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, procTypes, UWSubtitleAPI, formCustomQuestionDlg,
  formCustomMessageDlg, procLocalize;

{ Custom inputbox dialog }

function InputDialog(const ACaption, APrompt, ADefault: String; const AHelp: String = ''; const AURL: String = ''; const AHeight: Integer = 93; const AOnlyNumbers: Boolean = False): String;
// the notes of an entry: edited, or deleted with "Delete note" (or leaving the
// text empty). False if cancelled, ANotes is the new text otherwise
function NotesDialog(const ACaption: String; var ANotes: String): Boolean;

{ Custom message dialogs }

procedure ShowErrorMessageDialog(const AMessage: String; const ACaption: String = ''; const ABold: Boolean = True; const ACenter: Boolean = True; const ACustomAction: String = ''; const ACustomActionClick: TNotifyEvent = NIL);
procedure ShowMessageDialog(const AMessage: String; const ACaption: String = ''; const ACustomAction: String = ''; const ACustomActionClick: TNotifyEvent = NIL);

{ Custom question dialogs }

function CustomQuestionDialog(Title, Caption: String; const AButtons: TCustomDlgButtons = []): Integer;
function MsgSaveSubtitle(FileName: String; const ASubtitleMode: TSubtitleMode = smText): Integer;
function MsgSaveProject(const FileName: String): Integer;
function MsgSaveWithErrors: Integer;
function MsgDeleteFiles: Integer;
function MsgFolderNotEmpty: Integer;
function MsgExportTextOnlyFormat: Integer;
function MsgExitTranscriptionMode: Integer;

{ Open dialog helper }

function GetFileFromOpenDialog(const ADefault: String = ''): String;

// -----------------------------------------------------------------------------

implementation

uses
  Dialogs, Controls, StdCtrls, Math, formCustomInputDlg;

// -----------------------------------------------------------------------------

{ Custom inputbox dialog }

// -----------------------------------------------------------------------------

function InputDialog(const ACaption, APrompt, ADefault: String; const AHelp: String = ''; const AURL: String = ''; const AHeight: Integer = 93; const AOnlyNumbers: Boolean = False): String;
begin
  with TfrmCustomInputDlg.Create(NIL) do
  try
    FURL := AURL;
    lblHelp.Caption := AHelp;
    Result := Execute(ACaption, APrompt, ADefault, AHeight, AOnlyNumbers);
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

function NotesDialog(const ACaption: String; var ANotes: String): Boolean;
var
  Dlg: TfrmCustomInputDlg;
  btnDelete: TButton;
  s: String;
begin
  Result := False;
  Dlg := TfrmCustomInputDlg.Create(NIL);
  try
    // left, on the row of OK and Cancel; only when there is a note to delete
    btnDelete := TButton.Create(Dlg);
    btnDelete.Parent      := Dlg;
    btnDelete.Caption     := lngDeleteNote;
    btnDelete.ModalResult := mrAbort;
    // the same height and row as OK, also after Execute resizes the dialog
    btnDelete.AutoSize    := False;
    btnDelete.Width       := Max(Dlg.btnOk.Width, Dlg.Canvas.TextWidth(lngDeleteNote) + Dlg.Scale96ToForm(24));
    btnDelete.AnchorSideLeft.Control   := Dlg.mmoInput;
    btnDelete.AnchorSideLeft.Side      := asrLeft;
    btnDelete.AnchorSideTop.Control    := Dlg.btnOk;
    btnDelete.AnchorSideTop.Side       := asrTop;
    btnDelete.AnchorSideBottom.Control := Dlg.btnOk;
    btnDelete.AnchorSideBottom.Side    := asrBottom;
    btnDelete.Anchors     := [akLeft, akTop, akBottom];
    btnDelete.TabOrder    := Dlg.btnCancel.TabOrder + 1;
    btnDelete.Visible     := not ANotes.IsEmpty;
    Dlg.lblHelp.Visible   := False;

    s := Dlg.Execute(ACaption, '', ANotes, 135);
    case Dlg.ModalResult of
      mrOK    : begin
                  ANotes := s;
                  Result := True;
                end;
      mrAbort : begin
                  ANotes := '';
                  Result := True;
                end;
    end;
  finally
    Dlg.Free;
  end;
end;

// -----------------------------------------------------------------------------

{ Custom Message dialog }

// -----------------------------------------------------------------------------

procedure ShowErrorMessageDialog(const AMessage: String; const ACaption: String = ''; const ABold: Boolean = True; const ACenter: Boolean = True; const ACustomAction: String = ''; const ACustomActionClick: TNotifyEvent = NIL);
begin
  with TfrmCustomMessageDlg.Create(NIL) do
  try
    Execute(AMessage, ACaption, imQuestion, ABold, ACenter, ACustomAction, ACustomActionClick);
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure ShowMessageDialog(const AMessage: String; const ACaption: String = ''; const ACustomAction: String = ''; const ACustomActionClick: TNotifyEvent = NIL);
begin
  with TfrmCustomMessageDlg.Create(NIL) do
  try
    Execute(AMessage, ACaption, imInformation, True, True, ACustomAction, ACustomActionClick);
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

{ Custom question dialogs }

// -----------------------------------------------------------------------------

function CustomQuestionDialog(Title, Caption: String; const AButtons: TCustomDlgButtons = []): Integer;
begin
    Result := formCustomQuestionDlg.ShowQuestionDialog(Title, Caption, ProgramName, AButtons);
end;

// -----------------------------------------------------------------------------

function MsgSaveSubtitle(FileName: String; const ASubtitleMode: TSubtitleMode = smText): Integer;
var
  sm : String;
begin
  Result := 0;
  try
    if ASubtitleMode = smText then
      sm := lngFileChanged
    else
      sm := lngTranslationFileChanged;

    if FileName.IsEmpty then FileName := lngNoName;
    Result := formCustomQuestionDlg.ShowQuestionDialog(sm, Format(lngAskToSave, [FileName]), ProgramName);
  finally
  end;
end;

// -----------------------------------------------------------------------------

// a project open with its subtitle changed: the question names the project
// (saving it saves the subtitle and the project)
function MsgSaveProject(const FileName: String): Integer;
begin
  Result := formCustomQuestionDlg.ShowQuestionDialog(lngProjectChanged, Format(lngAskToSave, [FileName]), ProgramName);
end;

// -----------------------------------------------------------------------------

function MsgSaveWithErrors: Integer;
begin
  Result := CustomQuestionDialog(lngSubtitleHasErrorsToFix, lngContinueAnyway, [dbYes, dbNo]);
end;

// -----------------------------------------------------------------------------

function MsgDeleteFiles: Integer;
begin
  Result := CustomQuestionDialog(lngPromptForDeleteLines, lngContinueAnyway, [dbYes, dbNo]);
end;

// -----------------------------------------------------------------------------

function MsgFolderNotEmpty: Integer;
begin
  Result := CustomQuestionDialog(lngFolderNotEmpty, lngContinueAnyway, [dbYes, dbNo]);
end;

// -----------------------------------------------------------------------------

function MsgExportTextOnlyFormat: Integer;
begin
  Result := CustomQuestionDialog(lngTextFormatted, '', [dbYes, dbNo, dbCancel]);
end;

// -----------------------------------------------------------------------------

function MsgExitTranscriptionMode: Integer;
begin
  Result := CustomQuestionDialog(lngTranscriptionModeExit, lngContinueAnyway, [dbYes, dbNo])
end;

// -----------------------------------------------------------------------------

{ Open dialog helper }

// -----------------------------------------------------------------------------

function GetFileFromOpenDialog(const ADefault: String = ''): String;
begin
  Result := ADefault;

  with TOpenDialog.Create(NIL) do
  try
    Title   := lngOpenFile;
    Filter  := lngAllSupportedFiles + ' (*.*)|*.*';
    Options := Options + [ofPathMustExist, ofFileMustExist];

    if Execute then
      Result := FileName;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

end.

