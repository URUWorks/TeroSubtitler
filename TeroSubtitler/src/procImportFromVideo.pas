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

unit procImportFromVideo;

// A subtitle track of a video opened in Tero (Stream extractor > Open in
// Tero): FFmpeg extracts it to the temp folder, text tracks (SRT, ASS,
// mov_text, WebVTT...) are opened in the list and the image ones in the OCR
// window (Import SUP): Blu-ray (PGS) as .sup, DVD (VobSub) as .sub + .idx and
// DVB converted to DVD by FFmpeg

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

type

  TVideoSubtitleKind = (vskText, vskASS, vskPGS, vskVobSub, vskDVB, vskUnsupported);

const
  // extracted as .sub + .idx (see PrepareVobSubIdx)
  VideoSubtitleVobSubKinds = [vskVobSub, vskDVB];

// the kind of a subtitle track from its ffmpeg codec name
function VideoSubtitleKind(const ACodec: String): TVideoSubtitleKind;
// "spa" -> "spa" (the Tesseract name), "fre" -> "fra"... '' if there is none
function VideoLanguageToTesseract(const ALang: String): String;
// the file in the temp folder where the track is extracted
function VideoSubtitleTempFile(const AVideoFile: String; const AKind: TVideoSubtitleKind): String;
// the ffmpeg parameters to extract the track (ASS and PGS as they are, the
// other text tracks converted to SRT). AProgressId: a video or audio stream
// copied to nowhere, only for the progress (-1 for none)
function VideoSubtitleExtractParams(const AVideoFile: String; const AId: Integer; const AKind: TVideoSubtitleKind; const AOutput: String; const AProgressId: Integer = -1): TStringArray;
// VobSub: the .idx (size and palette) from the CodecPrivate of the .mks that
// ffmpeg writes next to the .sub, the .mks is deleted. False if there's no .sub
function PrepareVobSubIdx(const ASubFile: String): Boolean;
// the extracted file and the ones that go with it (.idx, .mks)
procedure DeleteVideoSubtitleTempFiles(const AFileName: String);
// a video opened with no subtitle: if it has subtitle tracks, it's asked to
// open one (Stream extractor), once per video
procedure OfferVideoSubtitles;
// the extracted track is opened once the (modal) Stream extractor is closed:
// SetPendingVideoSubtitle before closing it, OpenPendingVideoSubtitle after
procedure SetPendingVideoSubtitle(const AVideoFile, AFileName: String; const AKind: TVideoSubtitleKind; const ALanguage: String; const AFPS: Double);
procedure OpenPendingVideoSubtitle;

// -----------------------------------------------------------------------------

implementation

uses
  FileUtil, Forms, Controls, procTypes, procWorkspace, procFiles, procSubtitle,
  procForms, procTesseract, procLocalize, formCustomQuestionDlg,
  UWSubtitleAPI.Formats, MPVPlayer.Core, formMain;

var
  PendingVideo    : String = '';
  PendingFile     : String = '';
  PendingKind     : TVideoSubtitleKind = vskText;
  PendingLanguage : String = '';
  PendingFPS      : Double = 0;
  OfferedVideo    : String = ''; // OfferVideoSubtitles

// -----------------------------------------------------------------------------

function VideoSubtitleKind(const ACodec: String): TVideoSubtitleKind;
begin
  case LowerCase(ACodec) of
    'hdmv_pgs_subtitle'      : Result := vskPGS;
    'dvd_subtitle'           : Result := vskVobSub;
    'dvb_subtitle'           : Result := vskDVB;
    'ass', 'ssa'             : Result := vskASS;
    // DivX (FFmpeg gets its timings wrong), teletext (needs libzvbi) and the
    // others that FFmpeg can't convert to text
    'dvb_teletext', 'xsub', 'arib_caption',
    'hdmv_text_subtitle', 'none', '' : Result := vskUnsupported;
  else
    Result := vskText; // subrip, mov_text, webvtt, text, eia_608, ttml...
  end;
end;

// -----------------------------------------------------------------------------

function VideoLanguageToTesseract(const ALang: String): String;
const
  // ISO 639-2/B (used by Matroska) to the 639-2/T of Tesseract, and the
  // two letter codes of some files
  Aliases: array[0..53] of array[0..1] of String = (
    ('fre', 'fra'), ('ger', 'deu'), ('dut', 'nld'), ('cze', 'ces'),
    ('gre', 'ell'), ('chi', 'chi_sim'), ('zho', 'chi_sim'), ('rum', 'ron'),
    ('slo', 'slk'), ('ice', 'isl'), ('per', 'fas'), ('alb', 'sqi'),
    ('arm', 'hye'), ('baq', 'eus'), ('bur', 'mya'), ('geo', 'kat'),
    ('mac', 'mkd'), ('may', 'msa'), ('wel', 'cym'), ('tib', 'bod'),
    ('scc', 'srp'), ('scr', 'hrv'),
    ('en', 'eng'), ('es', 'spa'), ('fr', 'fra'), ('de', 'deu'), ('it', 'ita'),
    ('pt', 'por'), ('nl', 'nld'), ('ja', 'jpn'), ('zh', 'chi_sim'), ('ko', 'kor'),
    ('ru', 'rus'), ('pl', 'pol'), ('sv', 'swe'), ('da', 'dan'), ('fi', 'fin'),
    ('no', 'nor'), ('cs', 'ces'), ('hu', 'hun'), ('el', 'ell'), ('tr', 'tur'),
    ('he', 'heb'), ('ar', 'ara'), ('ro', 'ron'), ('bg', 'bul'), ('hr', 'hrv'),
    ('sk', 'slk'), ('sl', 'slv'), ('sr', 'srp'), ('uk', 'ukr'), ('ca', 'cat'),
    ('th', 'tha'), ('hi', 'hin'));
var
  i: Integer;
begin
  Result := LowerCase(ALang);
  for i := 0 to High(Aliases) do
    if Result = Aliases[i][0] then
      Exit(Aliases[i][1]);

  if CultureNameToDisplayName(Result) = '' then
    Result := '';
end;

// -----------------------------------------------------------------------------

function VideoSubtitleTempFile(const AVideoFile: String; const AKind: TVideoSubtitleKind): String;
var
  ext: String;
begin
  case AKind of
    vskPGS    : ext := TBluRayExt;
    vskASS    : ext := '.ass';
    vskVobSub,
    vskDVB    : ext := '.sub';
  else
    ext := '.srt';
  end;

  Result := ConcatPaths([GetTempDir, ChangeFileExt(ExtractFileName(AVideoFile), '') + '_' +
    FormatDateTime('hhnnsszzz', Now) + ext]);
end;

// -----------------------------------------------------------------------------

function VideoSubtitleExtractParams(const AVideoFile: String; const AId: Integer; const AKind: TVideoSubtitleKind; const AOutput: String; const AProgressId: Integer = -1): TStringArray;
var
  c: String;
begin
  // FFmpeg reads the whole file (the packets of a track are spread all over
  // it), -stats gives the "time=" of the progress
  if AKind = vskText then
    Result := ['-nostdin', '-hide_banner', '-loglevel', 'error', '-stats', '-i', AVideoFile,
      '-map', '0:' + IntToStr(AId), '-c:s', 'srt', '-y', AOutput]
  else if AKind in VideoSubtitleVobSubKinds then
  begin
    // the .sub (MPEG-PS, -preload 0: with the 0.5 s of the muxer the times
    // would be late) and a .mks only for its CodecPrivate, the .idx header
    // (ffmpeg doesn't write .idx files). The VOB muxer warns about buffer
    // underflows with preload 0, they are only warnings. DVB is converted
    // to DVD (both are bitmaps, the empty DVB pages that clear the screen
    // are dropped), the DVD track is copied
    if AKind = vskDVB then
      c := 'dvdsub'
    else
      c := 'copy';
    Result := ['-nostdin', '-hide_banner', '-loglevel', 'fatal', '-stats', '-i', AVideoFile,
      '-map', '0:' + IntToStr(AId), '-c:s', c, '-f', 'vob', '-preload', '0', '-y', AOutput,
      '-map', '0:' + IntToStr(AId), '-c:s', c, '-f', 'matroska', '-y', ChangeFileExt(AOutput, '.mks')];
  end
  else
    Result := ['-nostdin', '-hide_banner', '-loglevel', 'error', '-stats', '-i', AVideoFile,
      '-map', '0:' + IntToStr(AId), '-c', 'copy', '-y', AOutput];

  // the "time=" of -stats is the one of the packets written: a text track has
  // few and it would stay at the start while the whole file is read
  if AProgressId >= 0 then
    Result := Concat(Result, ['-map', '0:' + IntToStr(AProgressId), '-c', 'copy', '-f', 'null', '-']);
end;

// -----------------------------------------------------------------------------

function PrepareVobSubIdx(const ASubFile: String): Boolean;
var
  mks: String;
  fs: TFileStream;
  buf: TBytes;
  i, n, len, j: Integer;
  size: Int64;
  txt: String;
  sl: TStringList;
begin
  Result := FileExists(ASubFile) and (FileSize(ASubFile) > 0);
  mks := ChangeFileExt(ASubFile, '.mks');
  if not Result or not FileExists(mks) then
  begin
    DeleteFile(mks);
    Exit;
  end;

  txt := '';
  buf := NIL;
  try
    // the Tracks element is at the start, before the clusters
    fs := TFileStream.Create(mks, fmOpenRead or fmShareDenyWrite);
    try
      n := fs.Size;
      if n > 256*1024 then n := 256*1024;
      SetLength(buf, n);
      if n > 0 then fs.ReadBuffer(buf[0], n);
    finally
      fs.Free;
    end;

    // CodecPrivate: ID 63 A2, the size (EBML variable length) and the text
    for i := 0 to n-3 do
      if (buf[i] = $63) and (buf[i+1] = $A2) and (buf[i+2] <> 0) then
      begin
        len := 1;
        while (len <= 8) and ((buf[i+2] and ($80 shr (len-1))) = 0) do Inc(len);
        if (len > 8) or (i+2+len > n) then Continue;
        size := buf[i+2] and ($FF shr len);
        for j := 1 to len-1 do
          size := (size shl 8) or buf[i+2+j];
        if (size <= 0) or (i+2+len+size > n) then Continue;
        SetString(txt, PChar(@buf[i+2+len]), size);
        if (Pos('size:', txt) > 0) or (Pos('palette:', txt) > 0) then
          Break
        else
          txt := '';
      end;
  except
    txt := '';
  end;
  DeleteFile(mks);

  // without it the subtitles are read anyway, in grayscale
  if txt <> '' then
  begin
    sl := TStringList.Create;
    try
      sl.Text := '# VobSub index file, v7' + LineEnding + txt;
      try
        sl.SaveToFile(ChangeFileExt(ASubFile, '.idx'));
      except
      end;
    finally
      sl.Free;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure DeleteVideoSubtitleTempFiles(const AFileName: String);
begin
  DeleteFile(AFileName);
  if LowerCase(ExtractFileExt(AFileName)) = '.sub' then
  begin
    DeleteFile(ChangeFileExt(AFileName, '.idx'));
    DeleteFile(ChangeFileExt(AFileName, '.mks'));
  end;
end;

// -----------------------------------------------------------------------------

procedure OfferVideoSubtitles;
var
  i, n: Integer;
  DontShow: Boolean;
  VideoFile: String;
begin
  if not AppOptions.OfferVideoSubtitles then Exit;

  with frmMain do
  begin
    if not MPV.Core.IsMediaLoaded then Exit;
    VideoFile := MPV.Core.FileName;
    // only a local video, opened without a subtitle, once
    if (VideoFile = '') or not FileExists(VideoFile) or SameText(VideoFile, OfferedVideo) or
      (Subtitles.Count > 0) or not Visible or (Screen.ActiveForm <> frmMain) then Exit;

    n := 0;
    for i := 0 to High(MPV.Core.TrackList) do
      if (MPV.Core.TrackList[i].Kind = ttSubtitle) and
        (VideoSubtitleKind(MPV.Core.TrackList[i].Codec) <> vskUnsupported) then
        Inc(n);
  end;
  if n = 0 then Exit;

  OfferedVideo := VideoFile;
  DontShow := False;
  if ShowQuestionDialogWithCheck(lngVideoSubtitlesTitle, Format(lngVideoSubtitlesFound, [n]),
    ProgramName, lngVideoSubtitlesOpen, lngVideoSubtitlesIgnore, lngDontShowAgain, DontShow) = mrYes then
    ShowStreamExtractor(VideoFile);

  if DontShow then
    AppOptions.OfferVideoSubtitles := False;
end;

// -----------------------------------------------------------------------------

procedure SetPendingVideoSubtitle(const AVideoFile, AFileName: String; const AKind: TVideoSubtitleKind; const ALanguage: String; const AFPS: Double);
begin
  PendingVideo    := AVideoFile;
  PendingFile     := AFileName;
  PendingKind     := AKind;
  PendingLanguage := ALanguage;
  PendingFPS      := AFPS;
end;

// -----------------------------------------------------------------------------

procedure OpenPendingVideoSubtitle;
var
  VideoFile, OutFile : String;
  FPS      : Double;
  i, FPSIndex : Integer;
  IsLoaded : Boolean;
begin
  if PendingFile = '' then Exit;
  VideoFile := PendingVideo;
  OutFile   := PendingFile;
  PendingFile := '';

  if not FileExists(OutFile) then Exit;

  if PendingKind in [vskPGS] + VideoSubtitleVobSubKinds then
  begin
    // the OCR window, it deletes the files when it's closed
    ShowImportSUP(OutFile, VideoLanguageToTesseract(PendingLanguage), True);
    Exit;
  end;

  try
    // the fps of the video (23.98 -> 23.976), so it isn't asked
    FPSIndex := -1;
    if PendingFPS > 0 then
      for i := 0 to High(DefFPSList) do
        if Abs(DefFPSList[i].FPS - PendingFPS) < 0.01 then
        begin
          FPSIndex := i;
          Break;
        end;

    if FPSIndex >= 0 then
      FPS := DefFPSList[FPSIndex].FPS
    else
      FPS := -1;

    // the video too, if it isn't the one already open
    IsLoaded := SameText(frmMain.MPV.Core.FileName, VideoFile);
    if IsLoaded then
      LoadSubtitle(OutFile, sfInvalid, TEncoding.UTF8, FPS, True, '', False)
    else
      LoadSubtitle(OutFile, sfInvalid, TEncoding.UTF8, FPS, False, VideoFile, False);

    if SubtitleInfo.Text.FileName = OutFile then
    begin
      if (FPSIndex >= 0) and (frmMain.cboInputFPS.ItemIndex <> FPSIndex) then
      begin
        frmMain.cboInputFPS.ItemIndex := FPSIndex;
        frmMain.cboInputFPSSelect(NIL);
      end;

      // not saved in the temp folder: File > Save asks for the name (the
      // one of the video is suggested)
      SubtitleInfo.Text.FileName := '';
      SubtitleChanged(True, False);
      RefreshAppTitle;
    end;
  finally
    DeleteFile(OutFile);
  end;
end;

// -----------------------------------------------------------------------------

end.
