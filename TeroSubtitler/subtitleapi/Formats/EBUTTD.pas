{*
 *  URUWorks Subtitle API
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
 *  Copyright (C) 2001-2026 URUWorks, uruworks@gmail.com.
 *}

unit EBUTTD;

// EBU-TT-D (EBU Tech 3380), the TTML profile of EBU for distribution (HbbTV, DVB-DASH).
// Reading and writing are in TTMLProfiles, shared with the other profile.

// -----------------------------------------------------------------------------

interface

uses
  Classes, SysUtils, UWSubtitleAPI, UWSubtitleAPI.Formats;

type

  { TUWEBUTTD }

  TUWEBUTTD = class(TUWSubtitleCustomFormat)
  public
    function Name: String; override;
    function Format: TUWSubtitleFormats; override;
    function Extension: String; override;
    function IsTimeBased: Boolean; override;
    function HasStyleSupport: Boolean; override;
    function IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean; override;
    function LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean; override;
    function SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean; override;
  end;

// -----------------------------------------------------------------------------

implementation

uses TTMLProfiles;

// -----------------------------------------------------------------------------

function TUWEBUTTD.Name: String;
begin
  Result := IndexToName(Integer(Format));
end;

// -----------------------------------------------------------------------------

function TUWEBUTTD.Format: TUWSubtitleFormats;
begin
  Result := TUWSubtitleFormats.sfEBUTTD;
end;

// -----------------------------------------------------------------------------

function TUWEBUTTD.Extension: String;
begin
  Result := '*.ttml';
end;

// -----------------------------------------------------------------------------

function TUWEBUTTD.IsTimeBased: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWEBUTTD.HasStyleSupport: Boolean;
begin
  Result := True;
end;

// -----------------------------------------------------------------------------

function TUWEBUTTD.IsMine(const SubtitleFile: TUWStringList; const Row: Integer): Boolean;
begin
  Result := TTMLProfileIsMine(SubtitleFile, Row, tpEBUTTD);
end;

// -----------------------------------------------------------------------------

function TUWEBUTTD.LoadSubtitle(const SubtitleFile: TUWStringList; const FPS: Double; var Subtitles: TUWSubtitles): Boolean;
begin
  Result := TTMLProfileLoad(SubtitleFile, FPS, Subtitles);
end;

// -----------------------------------------------------------------------------

function TUWEBUTTD.SaveSubtitle(const FileName: String; const FPS: Double; const Encoding: TEncoding; const Subtitles: TUWSubtitles; const SubtitleMode: TSubtitleMode; const FromItem: Integer = -1; const ToItem: Integer = -1): Boolean;
begin
  Result := False;
  try
    TTMLProfileSave(StringList, FPS, Subtitles, SubtitleMode, FromItem, ToItem, tpEBUTTD);
    if not FileName.IsEmpty then
      StringList.SaveToFile(FileName, TEncoding.UTF8); // UTF-8, without BOM
    Result := True;
  except
  end;
end;

// -----------------------------------------------------------------------------

end.
