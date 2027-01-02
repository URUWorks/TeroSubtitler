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
 *  Copyright (C) 2001-2027 URUWorks, uruworks@gmail.com.
 *}

unit UWSubtitleAPI.Formats;

// -----------------------------------------------------------------------------

interface

uses SysUtils, Classes;

const

  { TUWSubtitleFormatsName }

  TUWSubtitleFormatsName : array[1..52] of String =
  (
    'ABC iView',
    'Adobe Encore DVD',
    'Advanced SubStation Alpha',
    'Advanced Subtitles',
    'AQTitle',
    'Avid DS Caption',
    'Captions 32',
    'Captions Inc.',
    'Cavena 890',
    'Cheetah',
    'Cheetah Caption',
    'CPC-600',
    'CSV',
    'D-Cinema Interop',
    'D-Cinema SMPTE',
    'DKS Subtitle Format',
    'Dolby Vision XML',
    'DRTIC',
    'DVD Junior',
    'DVD Subtitle System',
    'DVDSubtitle',
    'EBU Subtitling Format',
    'EBU-TT-D',
    'FAB Subtitler',
    'GPAC TTXT',
    'I-Author Script',
    'IMSC 1.1 Text',
    'Inscriber CG',
    'iTunes Timed Text',
    'JACOSub 2.7+',
    'Karaoke Lyrics LRC',
    'Karaoke Lyrics VKT',
    'MAC DVD Studio Pro',
    'MacCaption MCC',
    'MacSUB',
    'MicroDVD',
    'MPlayer',
    'MPlayer2',
    'Netflix Timed Text',
    'PAC (Screen Electronics)',
    'SAMI',
    'Scenarist Closed Caption',
    'SoftNI',
    'Spreadsheet',
    'Spruce Subtitle File',
    'Spruce Subtitle Script',
    'SubRip',
    'SubViewer',
    'Tero Subtitler',
    'Timed Text',
    'TSV',
    'WebVTT'
  );

type

  { TUWSubtitleFormats }

  TUWSubtitleFormats =
  (
    sfInvalid,
    sfABCiView,
    sfAdobeEncoreDVD,
    sfAdvancedSubStationAlpha,
    sfAdvancedSubtitles,
    sfAQTitle,
    sfAvidCaption,
    sfCaptions32,
    sfCaptionsInc,
    sfCavena890,
    sfCheetah,
    sfCheetahCaption,
    sfCPC600,
    sfCSV,
    sfDCinemaInterop,
    sfDCinemaSMPTE,
    sfDKS,
    sfDolbyVision,
    sfDRTIC,
    sfDVDJunior,
    sfDVDSubtitleSystem,
    sfDVDSubtitle,
    sfEBU,
    sfEBUTTD,
    sfFABSubtitler,
    sfGPAC,
    sfIAuthorScript,
    sfIMSC11,
    sfInscriberCG,
    sfITunesTimedText,
    sfJACOSub,
    sfKaraokeLyricsLRC,
    sfKaraokeLyricsVKT,
    sfMACDVDStudioPro,
    sfMacCaptionMCC,
    sfMacSUB,
    sfMicroDVD,
    sfMPlayer,
    sfMPlayer2,
    sfNetflixTimedText,
    sfPAC,
    sfSAMI,
    sfScenaristSCC,
    sfSoftNI,
    sfSpreadsheet,
    sfSpruceSubtitleFile,
    sfSpruceSubtitleScript,
    sfSubRip,
    sfSubViewer,
    sfTeroSubtitler,
    sfTimedText,
    sfTSV,
    sfWebVTT
  );

{ Helpers }

function FormatToName(const AFormat: TUWSubtitleFormats; const ARemoveSpaces: Boolean = False): String;
function NameToFormat(const FormatName: String; const ARemoveSpaces: Boolean = False): TUWSubtitleFormats;
function IndexToName(const FormatIndex: ShortInt): String;
function NameToIndex(const FormatName: String; const ARemoveSpaces: Boolean = False): ShortInt;
function SubtitleEncoding(const Encoding: Integer): TEncoding;
procedure AddFormatsToStrings(var AStrings: TStrings);

// -----------------------------------------------------------------------------

implementation

uses UWSystem.Encoding;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

function FormatToName(const AFormat: TUWSubtitleFormats; const ARemoveSpaces: Boolean = False): String;
begin
  Result := IndexToName(Integer(AFormat));
  if ARemoveSpaces then Result := Result.Replace(' ', '');
end;

//------------------------------------------------------------------------------

function NameToFormat(const FormatName: String; const ARemoveSpaces: Boolean = False): TUWSubtitleFormats;
begin
  Result := TUWSubtitleFormats(NameToIndex(FormatName, ARemoveSpaces));
end;

//------------------------------------------------------------------------------

function IndexToName(const FormatIndex: ShortInt): String;
begin
  Result := '';
  if (FormatIndex >= Low(TUWSubtitleFormatsName)) and (FormatIndex <= High(TUWSubtitleFormatsName)) then
    Result := TUWSubtitleFormatsName[FormatIndex];
end;

//------------------------------------------------------------------------------

function NameToIndex(const FormatName: String; const ARemoveSpaces: Boolean = False): ShortInt;
var
  i: ShortInt;
  s: String;
begin
  Result := 0;
  s := FormatName.ToLower;
  if ARemoveSpaces then
    s := s.Replace(' ', '');

  for i := Low(TUWSubtitleFormatsName) to High(TUWSubtitleFormatsName) do
  begin
    // without spaces on both sides: FormatToName(.., True) removes them from
    // the name, "iTunes Timed Text" is saved as "iTunesTimedText"
    if ARemoveSpaces then
    begin
      if s = AnsiLowerCase(TUWSubtitleFormatsName[i]).Replace(' ', '') then
        Exit(i);
    end
    else if s = AnsiLowerCase(TUWSubtitleFormatsName[i]) then
      Exit(i);
  end;
end;

//------------------------------------------------------------------------------

function SubtitleEncoding(const Encoding: Integer): TEncoding;
begin
  case Encoding of
    -1    : Result := NIL;
    950   : Result := TEncoding.BigEndianUnicode;
    1201  : Result := TEncoding.Unicode;
    1252  : Result := TEncoding.ANSI;
    20127 : Result := TEncoding.ASCII;
    65000 : Result := TEncoding.UTF7;
    65001 : Result := TEncoding.UTF8;
    else
      Result := GetCachedEncoding(Encoding);
  end;
end;

//------------------------------------------------------------------------------

procedure AddFormatsToStrings(var AStrings: TStrings);
var
  i: ShortInt;
begin
  if not Assigned(AStrings) then AStrings := TStringList.Create;

  AStrings.Clear;
  for i := Low(TUWSubtitleFormatsName) to High(TUWSubtitleFormatsName) do
    AStrings.Add(TUWSubtitleFormatsName[i]);
end;

//------------------------------------------------------------------------------

end.
