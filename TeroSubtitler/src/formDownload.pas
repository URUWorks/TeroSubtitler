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

unit formDownload;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  UWSystem.InetUtils, LCLTranslator, procLocalize;

type

  { TfrmDownload }

  TDownloadResult = (dfCompleted, dfCanceled, dfError);

  TfrmDownload = class(TForm)
    btnCancel: TButton;
    lblFile: TLabel;
    lblFileData: TLabel;
    lblReceived: TLabel;
    lblReceivedData: TLabel;
    lblSpeedData: TLabel;
    lblElapsedData: TLabel;
    lblRemainingData: TLabel;
    lblSpeed: TLabel;
    lblElapsed: TLabel;
    lblRemaining: TLabel;
    procedure btnCancelClick(Sender: TObject);
    procedure FormActivate(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FDownloader: TDownload;
    FURL, FLocalFile: String;
    FDownloaded: TDownloadResult;
    FErrMsg: String;
    FStarted: Boolean; // FormActivate already started the download
    procedure DoOnDownloadProgress(Sender: TObject; const AFrom, ATo: String; const APos, ASize: Int64; const AElapsed, ARemaining, ASpeed: LongInt);
    procedure DoOnDownloadCompleted(Sender: TObject);
    procedure DoOnDownloadError(Sender: TObject; const AErrMsg: String = '');
    procedure DoOnDownloaderTerminate(Sender: TObject);
  public
    function Execute(const AURL, ALocalFile: String): TDownloadResult;
  end;

  function ShowDownloadDialog(const AURL, ALocalFile: String; const ADeleteFileOnCancel: Boolean = True): TDownloadResult;

var
  frmDownload: TfrmDownload;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procDialogs, procColorTheme, UWSystem.TimeUtils,
  Zipper, Clipbrd;

type

  // "Copy the link" of the error message: the link of the file that failed
  TDownloadErrorLink = class
    URL: String;
    procedure Click(Sender: TObject);
  end;

procedure TDownloadErrorLink.Click(Sender: TObject);
begin
  Clipboard.AsText := URL;
end;

// -----------------------------------------------------------------------------

// The reason of a failed download, for the user. Before, the message was
// "No content downloaded, missing file or no Internet connection." followed by
// the raw error (an exception, "HTTP 404" or only "404") and the whole link,
// that didn't wrap, in bold and centered (tester list of 24/12)
function DownloadErrorText(const AErrMsg, AURL, ALocalFile: String): String;
var
  s, FileName: String;
  Code, i: Integer;
begin
  // the name of the file, without the parameters of the link
  FileName := AURL;
  i := Pos('?', FileName);
  if i > 0 then FileName := Copy(FileName, 1, i-1);
  FileName := Copy(FileName, LastDelimiter('/', FileName) + 1, MaxInt);
  if FileName.IsEmpty then FileName := ExtractFileName(ALocalFile);

  // the HTTP status: "HTTP 404", "404" or the exception of fphttpclient
  // ("Unexpected response status code: 404")
  s := Trim(AErrMsg);
  if s.StartsWith('HTTP ') then
    s := Copy(s, 6, MaxInt)
  else if Pos('status code:', LowerCase(s)) > 0 then
    s := Trim(Copy(s, Pos('status code:', LowerCase(s)) + 12, MaxInt));
  Code := StrToIntDef(s, 0);

  Result := Format(lngDownloadFailedFile, [FileName]) + LineEnding + LineEnding;
  if (Code = 404) or (Code = 410) then
    Result := Result + lngDownloadNotOnServer
  else if Code >= 400 then
    Result := Result + Format(lngDownloadServerError, [IntToStr(Code)])
  else if (AErrMsg <> '') and (AErrMsg = ExtractFileDir(ALocalFile)) then
    Result := Result + Format(lngDownloadFolderError, [AErrMsg])
  else
  begin
    Result := Result + lngDownloadNoConnection;
    // what the connection said (a proxy, a certificate...), it helps to know why
    if AErrMsg <> '' then
      Result := Result + LineEnding + LineEnding + Format(lngDownloadDetails, [AErrMsg]);
  end;
end;

{$R *.lfm}

// -----------------------------------------------------------------------------

procedure UnZipFile(const AFileName, AFolder: String);
var
  UnZipper: TUnZipper;
begin
  if not FileExists(AFileName) then Exit;

  UnZipper := TUnZipper.Create;
  try
    UnZipper.FileName := AFileName;
    UnZipper.OutputPath := AFolder;
    try
      UnZipper.Examine;
      UnZipper.UnZipAllFiles;
    except
    end;
  finally
    UnZipper.Free;
  end;
end;

// -----------------------------------------------------------------------------

{ TfrmDownload }

// -----------------------------------------------------------------------------

procedure TfrmDownload.FormCreate(Sender: TObject);
begin
  FDownloader := TDownload.Create;
  FDownloader.OnDownloadProgress := @DoOnDownloadProgress;
  FDownloader.OnDownloadCompleted := @DoOnDownloadCompleted;
  FDownloader.OnDownloadError := @DoOnDownloadError;
  // it frees itself when it ends (FreeOnTerminate): forget it then, Close
  // (FormClose) runs after the completed/error events returned and the thread
  // could be already freed
  FDownloader.OnTerminate := @DoOnDownloaderTerminate;
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.DoOnDownloaderTerminate(Sender: TObject);
begin
  if Sender = FDownloader then
    FDownloader := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  // a thread still running calls nothing of this form anymore (#548)
  if Assigned(FDownloader) then
  begin
    if FDownloader.Suspended then
      FDownloader.Free // never started: it would never end (nor free itself)
    else
      FDownloader.CancelDownload;
    FDownloader := NIL;
  end;

  CloseAction := caFree;
  frmDownload := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.FormActivate(Sender: TObject);
begin
  // once: the dialog is activated again when it gets the focus back
  if FStarted or not Assigned(FDownloader) then Exit;
  FStarted := True;
  Application.ProcessMessages;
  if Assigned(FDownloader) then // not closed meanwhile
    FDownloader.DownloadToFile(FURL, FLocalFile);
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.btnCancelClick(Sender: TObject);
begin
  FDownloaded := dfCanceled;
  Close;
end;

// -----------------------------------------------------------------------------

function TfrmDownload.Execute(const AURL, ALocalFile: String): TDownloadResult;
begin
  FURL        := AURL;
  FLocalFile  := ALocalFile;
  FDownloaded := dfError;
  ShowModal;
  Result := FDownloaded;
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.DoOnDownloadProgress(Sender: TObject; const AFrom, ATo: String; const APos, ASize: Int64; const AElapsed, ARemaining, ASpeed: LongInt);
begin
  lblFileData.Caption := ExtractFileName(ATo);

  lblSpeedData.Caption := FormatSpeed(ASpeed);
  lblSpeedData.Update;

  lblElapsedData.Caption := TimeToString(AElapsed * 1000);
  lblElapsedData.Update;

  lblRemainingData.Caption := TimeToString(ARemaining * 1000);
  lblRemainingData.Update;

  if ASize > 0 then
    lblReceivedData.Caption := FormatSize(APos) + ' / ' + FormatSize(ASize)
  else
    lblReceivedData.Caption := FormatSize(APos);

  lblReceived.Update;

  Application.ProcessMessages;
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.DoOnDownloadCompleted(Sender: TObject);
begin
  FDownloaded := dfCompleted;
  btnCancel.Enabled := False;

  if FLocalFile.EndsWith('.zip') then
  begin
    UnZipFile(FLocalFile, ExtractFileDir(FLocalFile));
    DeleteFile(FLocalFile);
  end;

  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmDownload.DoOnDownloadError(Sender: TObject; const AErrMsg: String = '');
begin
  // without it the dialog stayed open doing nothing when the file wasn't on
  // the server (404) or the connection failed, the download "never started"
  FDownloaded := dfError;
  FErrMsg := AErrMsg;
  btnCancel.Enabled := False;
  Close;
end;

// -----------------------------------------------------------------------------

function ShowDownloadDialog(const AURL, ALocalFile: String; const ADeleteFileOnCancel: Boolean = True): TDownloadResult;
var
  Link: TDownloadErrorLink;
begin
  with TfrmDownload.Create(NIL) do
  try
    Result := Execute(AURL, ALocalFile);
    if Result = dfError then
    begin
      // the file is created before the download starts, an empty or partial one
      // looked like a valid download (e.g. a Tesseract language in the list)
      if ADeleteFileOnCancel and FileExists(ALocalFile) then
        DeleteFile(ALocalFile);

      // the reason helps to know what failed (HTTP status, folder,
      // connection), and the link can be copied (to download it by hand or
      // to report it)
      Link := TDownloadErrorLink.Create;
      try
        Link.URL := AURL;
        ShowErrorMessageDialog(DownloadErrorText(FErrMsg, AURL, ALocalFile), '',
          False, False, lngCopyLink, @Link.Click);
      finally
        Link.Free;
      end;
    end
    else if Result = dfCanceled then
    begin
      if ADeleteFileOnCancel and FileExists(ALocalFile) then
        DeleteFile(ALocalFile);

      ShowErrorMessageDialog(lngDownloadCanceled);
    end;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

end.

