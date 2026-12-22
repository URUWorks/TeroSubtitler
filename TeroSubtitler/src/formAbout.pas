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

unit formAbout;

{$mode ObjFPC}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  LCLIntf, fileinfo,
  winpeimagereader, {need this for reading exe info}
  elfreader, {needed for reading ELF executables}
  machoreader {needed for reading MACH-O executables},
  LCLTranslator, procLocalize;

type

  { TfrmAbout }

  TfrmAbout = class(TForm)
    btnClose: TButton;
    btnCopy: TButton;
    imgLogo: TImage;
    lblCommit: TLabel;
    lblDonate: TLabel;
    lblInfo: TLabel;
    lblUW: TLabel;
    procedure btnCloseClick(Sender: TObject);
    procedure btnCopyClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure lblCommitClick(Sender: TObject);
    procedure lblDonateClick(Sender: TObject);
    procedure lblUWClick(Sender: TObject);
  private
    FCopyCaption: String;
    FCopyTimer: TTimer;
    procedure CopyTimerTimer(Sender: TObject);
  public

  end;

var
  frmAbout: TfrmAbout;

// -----------------------------------------------------------------------------

implementation

uses
  Clipbrd, procTypes, procWorkspace, procColorTheme, procCrashLog
  {$IFDEF DARWIN}, CocoaAll, CocoaUtils{$ENDIF};

{$R *.lfm}

// -----------------------------------------------------------------------------

// the date of the build ({$I %DATE%} is "2026/12/17") as the dates of the
// system: 17/12/2026 in the UK, 12/17/2026 in the US... (tester list of
// 21/12). In macOS with its own formatter: without a locale unit the RTL
// doesn't know the settings of the system
function BuildDateStr: String;
var
  y, m, d: Word;
  dt: TDateTime;
  a: TStringArray;
  {$IFDEF DARWIN}
  f: NSDateFormatter;
  {$ENDIF}
begin
  Result := {$I %DATE%};
  a := Result.Split(['/']);
  if Length(a) <> 3 then Exit;
  y := StrToIntDef(a[0], 0);
  m := StrToIntDef(a[1], 0);
  d := StrToIntDef(a[2], 0);
  if not TryEncodeDate(y, m, d, dt) then Exit;
  {$IFDEF DARWIN}
  f := NSDateFormatter.alloc.init;
  try
    f.setDateStyle(NSDateFormatterShortStyle);
    f.setTimeStyle(NSDateFormatterNoStyle);
    // noon, so the time zone doesn't move it to another day
    Result := NSStringToString(f.stringFromDate(NSDate.dateWithTimeIntervalSince1970((dt + 0.5 - UnixDateDelta) * 86400)));
  finally
    f.release;
  end;
  {$ELSE}
  Result := DateToStr(dt);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

{ TfrmAbout }

// -----------------------------------------------------------------------------

procedure TfrmAbout.FormCreate(Sender: TObject);
var
  FileVerInfo: TFileVersionInfo;
  dy: Integer;
begin
  FileVerInfo := TFileVersionInfo.Create(NIL);
  try
    FileVerInfo.ReadFileInfo;
   { lblInfo.Caption := Format(ReplaceEnters(lblInfo.Caption, '|', sLineBreak),
      [FileVerInfo.VersionStrings.Values['FileVersion'], {$I %TIME%}, {$I %DATE%}, {$I %FPCVERSION%}, {$I %FPCTARGET%}]);}
    lblInfo.Caption := Format(lngabVersion, [FileVerInfo.VersionStrings.Values['FileVersion'], {$I %TIME%}, BuildDateStr, {$I %FPCVERSION%}, {$I %FPCTARGET%}]);
    // with the copyright symbol (tester list of 16/12): not in the version
    // info of the .lpi, where it could be mangled in the Windows resource
    lblUW.Caption := 'uruworks.net' + sLineBreak + '© ' + FileVerInfo.VersionStrings.Values['LegalCopyright'];
  finally
    FileVerInfo.Free;
  end;

  // the commit of the build (nightly and release builds, see BuildCommit):
  // click to open it on GitHub, "Copy info" to paste it in a bug report
  lblCommit.Visible := BuildCommit <> '';
  if lblCommit.Visible then
    lblCommit.Caption := Format(lngabCommit, [Copy(BuildCommit, 1, 7)])
  else
  begin
    // local build: without the commit line, as before
    // the line at 96 DPI, scaled as the rest of the window
    dy := Scale96ToForm(20);
    lblDonate.Top   := lblDonate.Top - dy;
    lblUW.Top       := lblUW.Top - dy;
    btnCopy.Top     := btnCopy.Top - dy;
    btnClose.Top    := btnClose.Top - dy;
    ClientHeight    := ClientHeight - dy;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  CloseAction := caFree;
  frmAbout := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.FormShow(Sender: TObject);
var
  png: TPortableNetworkGraphic;
begin
  CheckColorTheme(Self);
  png := TPortableNetworkGraphic.Create;
  try
    if ColorThemeInstance.GetRealColorMode = cmDark then
      png.LoadFromLazarusResource('terosubtitler_dark')
    else
      png.LoadFromLazarusResource('terosubtitler');

    imgLogo.Picture.Graphic := png;
  finally
    png.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.btnCloseClick(Sender: TObject);
begin
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.btnCopyClick(Sender: TObject);
begin
  Clipboard.AsText := VersionInfo;
  // "Copied!" for a moment, as the copy buttons of GitHub or Discord
  if FCopyTimer = NIL then
  begin
    FCopyCaption := btnCopy.Caption;
    FCopyTimer := TTimer.Create(Self);
    FCopyTimer.Interval := 1500;
    FCopyTimer.OnTimer := @CopyTimerTimer;
  end;
  btnCopy.Caption := lngabCopied;
  FCopyTimer.Enabled := False;
  FCopyTimer.Enabled := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.CopyTimerTimer(Sender: TObject);
begin
  FCopyTimer.Enabled := False;
  btnCopy.Caption := FCopyCaption;
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.lblCommitClick(Sender: TObject);
begin
  OpenURL(ProgramCommitURL + BuildCommit);
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.lblUWClick(Sender: TObject);
begin
  OpenURL(ProgramWebsite);
end;

// -----------------------------------------------------------------------------

procedure TfrmAbout.lblDonateClick(Sender: TObject);
begin
  OpenURL(UWDonateURL);
end;

// -----------------------------------------------------------------------------

end.

