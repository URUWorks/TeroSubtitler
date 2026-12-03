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

unit procSystemBrowser;

// -----------------------------------------------------------------------------
// The default web browser of the system, for the "System default browser"
// option of the yt-dlp cookies (--cookies-from-browser). yt-dlp has no
// "default" value, we find the browser and give its name:
//   Windows : the ProgId of the https/http UserChoice (registry)
//   macOS   : the bundle id of the http handler (LaunchServices)
//   Linux   : xdg-settings (or xdg-mime) default web browser (.desktop name)
// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

// the raw id of the default browser (ProgId, bundle id or .desktop name),
// '' if it can't be found. Asked once, kept until ResetSystemBrowser
function SystemBrowserId: String;
// the name yt-dlp knows (one of YTDLP_COOKIE_BROWSERS) for the default
// browser, '' if it can't be found or yt-dlp can't take its cookies
function SystemBrowserYTDLPName: String;
// a readable name of the default browser to show (the yt-dlp name capitalized,
// or the raw id if it's not supported), '' if it can't be found
function SystemBrowserDisplayName: String;
// forget the browser found, it's asked again the next time (Settings saved)
procedure ResetSystemBrowser;

implementation

uses
  procTypes
  {$IFDEF WINDOWS}, Windows, Registry{$ENDIF}
  {$IFDEF DARWIN}, MacOSAll, CocoaUtils{$ENDIF}
  {$IFDEF LINUX}, Process{$ENDIF};

var
  FBrowserId: String = '';
  FBrowserAsked: Boolean = False;

// -----------------------------------------------------------------------------

{$IFDEF WINDOWS}
function GetSystemBrowserId: String;
const
  // UserChoiceLatest (newer Windows 11) first, then UserChoice; https first
  // (what is opened today), then http
  KEYPATHS: array[0..3] of String = (
    '\Software\Microsoft\Windows\Shell\Associations\UrlAssociations\https\UserChoiceLatest',
    '\Software\Microsoft\Windows\Shell\Associations\UrlAssociations\https\UserChoice',
    '\Software\Microsoft\Windows\Shell\Associations\UrlAssociations\http\UserChoiceLatest',
    '\Software\Microsoft\Windows\Shell\Associations\UrlAssociations\http\UserChoice');
var
  i: Integer;
begin
  Result := '';
  with TRegistry.Create(KEY_READ) do
  try
    RootKey := HKEY_CURRENT_USER;
    for i := 0 to High(KEYPATHS) do
    begin
      if OpenKeyReadOnly(KEYPATHS[i]) then
      try
        if ValueExists('ProgId') then
          Result := ReadString('ProgId');
      finally
        CloseKey;
      end;
      if Result <> '' then Break;
    end;
  finally
    Free;
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF DARWIN}
function GetSystemBrowserId: String;
var
  scheme, handler: CFStringRef;
begin
  Result := '';
  scheme := CFStringCreateWithCString(NIL, 'http', kCFStringEncodingUTF8);
  if scheme = NIL then Exit;
  try
    // the bundle id of the app that opens http, e.g. com.apple.Safari
    handler := LSCopyDefaultHandlerForURLScheme(scheme);
    if handler <> NIL then
    try
      Result := CFStringToStr(handler);
    finally
      CFRelease(handler);
    end;
  finally
    CFRelease(scheme);
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF LINUX}
function GetSystemBrowserId: String;
var
  s: String;
begin
  Result := '';
  s := '';
  // e.g. firefox.desktop, google-chrome.desktop
  if RunCommand('xdg-settings', ['get', 'default-web-browser'], s, [poNoConsole]) then
    Result := Trim(s);
  if Result = '' then
  begin
    s := '';
    if RunCommand('xdg-mime', ['query', 'default', 'x-scheme-handler/https'], s, [poNoConsole]) then
      Result := Trim(s);
  end;
  // only the first line, without the extension
  if Pos(#10, Result) > 0 then
    Result := Trim(Copy(Result, 1, Pos(#10, Result)-1));
  if Result.EndsWith('.desktop', True) then
    Result := Copy(Result, 1, Length(Result) - Length('.desktop'));
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IF not defined(WINDOWS) and not defined(DARWIN) and not defined(LINUX)}
function GetSystemBrowserId: String;
begin
  Result := '';
end;
{$ENDIF}

// -----------------------------------------------------------------------------

function SystemBrowserId: String;
begin
  if not FBrowserAsked then
  begin
    FBrowserAsked := True;
    try
      FBrowserId := GetSystemBrowserId;
    except
      FBrowserId := '';
    end;
  end;
  Result := FBrowserId;
end;

// -----------------------------------------------------------------------------

// only if yt-dlp can take it on this system (Safari only on macOS)
function Supported(const AName: String): String;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(YTDLP_COOKIE_BROWSERS) do
    if YTDLP_COOKIE_BROWSERS[i] = AName then
      Exit(AName);
end;

// -----------------------------------------------------------------------------

// the yt-dlp name from the id, by the words in it. The order matters: the
// Chromium based ones before "chrome", Opera GX apart from Opera (its own
// profile folder, yt-dlp only knows Opera)
function BrowserIdToYTDLPName(const AId: String): String;
var
  id: String;
begin
  Result := '';
  id := LowerCase(AId);
  if id = '' then Exit;

  if Pos('firefox', id) > 0 then                          // FirefoxURL-..., org.mozilla.firefox, firefox(-esr)
    Result := Supported('firefox')
  else if (Pos('msedge', id) > 0) or (Pos('microsoft-edge', id) > 0) or
    (Pos('com.microsoft.edge', id) > 0) then              // MSEdgeHTM, microsoft-edge, com.microsoft.edgemac
    Result := Supported('edge')
  else if Pos('brave', id) > 0 then                       // BraveHTML, brave-browser, com.brave.Browser
    Result := Supported('brave')
  else if Pos('vivaldi', id) > 0 then                     // VivaldiHTM.xxx, vivaldi-stable, com.vivaldi.Vivaldi
    Result := Supported('vivaldi')
  else if Pos('opera', id) > 0 then                       // OperaStable, opera, com.operasoftware.Opera
  begin
    if Pos('gx', id) = 0 then Result := Supported('opera');
  end
  else if Pos('chromium', id) > 0 then                    // ChromiumHTM.xxx, chromium(-browser), org.chromium.Chromium
    Result := Supported('chromium')
  else if Pos('chrome', id) > 0 then                      // ChromeHTML, google-chrome, com.google.Chrome
    Result := Supported('chrome')
  else if Pos('safari', id) > 0 then                      // com.apple.Safari
    Result := Supported('safari');
end;

// -----------------------------------------------------------------------------

function SystemBrowserYTDLPName: String;
begin
  Result := BrowserIdToYTDLPName(SystemBrowserId);
end;

// -----------------------------------------------------------------------------

function SystemBrowserDisplayName: String;
begin
  Result := SystemBrowserYTDLPName;
  if Result <> '' then
    Result := UpperCase(Result[1]) + Copy(Result, 2, MaxInt)
  else
    Result := SystemBrowserId;
end;

// -----------------------------------------------------------------------------

procedure ResetSystemBrowser;
begin
  FBrowserAsked := False;
  FBrowserId := '';
end;

// -----------------------------------------------------------------------------

end.
