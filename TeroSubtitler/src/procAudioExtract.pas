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

unit procAudioExtract;

// The audio given to ffmpeg for the waveform and for Audio to text: which
// channel of the track (#408, e.g. the center one of a 5.1, where the
// dialogue is) and the optional voice filter of the waveform

// -----------------------------------------------------------------------------

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, StdCtrls;

type
  TAudioChannel = (acMix, acLeft, acRight, acCenter);

// the channels of the combo: all mixed, left, right, center
procedure FillComboWithChannelChoices(const ACombo: TComboBox; const AChannel: Integer);

// the channel layout of the audio track AIndex (0 based, of the audio tracks
// only, as in FillComboWithAudioStreams), e.g. "5.1(side)", "stereo"; '' if
// not known
function AudioTrackLayout(const AIndex: Integer): String;

// the ffmpeg filter (-af) for the channel and the voice filter, '' for none.
// A channel the track doesn't have (Center of a stereo track...) is the mix,
// so ffmpeg never fails for it
function AudioExtractFilter(const AChannel: TAudioChannel; const ALayout: String; const AVoiceFilter: Boolean): String;

// the parameters of ffmpeg (APrams split on spaces, as before) with
// %input/%output/%trackid replaced and the filter added before -y. The filter
// goes as one parameter, so its spaces don't split it in macOS and Linux
// (that's why the voice filter only worked in Windows)
function AudioExtractParams(const AParams, AInput, AOutput: String; const ATrack: Integer; const AFilter: String): TStringArray;

// Demucs (github.com/adefossez/demucs, "pip install demucs"): separates the
// voice from the music and effects before Audio to text. Not shipped with
// Tero (it needs Python and PyTorch, some GB): the one in Tools.Demucs (the
// settings file), our user folder, the PATH or ~/.local/bin (pip/pipx)
function FindDemucs: String;
// the parameters of demucs for AInput, the voice goes to
// AOutDir/htdemucs/vocals.wav (DemucsVocalsFile)
function DemucsParams(const AInput, AOutDir: String): TStringArray;
function DemucsVocalsFile(const AOutDir: String): String;

const
  // the audio given to demucs: as it was trained, 44.1 kHz stereo (or the
  // channel chosen, mono)
  DEMUCS_ffParams = '-i %input -vn -ar 44100 -map 0:a:%trackid -c:a pcm_s16le -y %output';
  // and its voice, to the 16 kHz mono of whisper
  DEMUCS_VoiceToWhisper = '-i %input -ar 16000 -ac 1 -c:a pcm_s16le -y %output';

  // denoise and keep the band of the voice, for a waveform where the
  // dialogue stands out from the music. Some 6 times slower to extract
  VoiceFilterParams = 'highpass=f=300,asendcmd=0.0 afftdn sn start,asendcmd=1.5 afftdn sn stop,afftdn=nf=-20,dialoguenhance,lowpass=f=3000';

// -----------------------------------------------------------------------------

implementation

uses
  StrUtils, FileUtil, LazFileUtils, procLocalize, procTypes, procConfig,
  formMain, MPVPlayer, MPVPlayer.Core;

const
  {$IFDEF WINDOWS}
  DEMUCS_EXE = 'demucs.exe';
  {$ELSE}
  DEMUCS_EXE = 'demucs';
  {$ENDIF}

// -----------------------------------------------------------------------------

function FindDemucs: String;
begin
  Result := Tools.Demucs;
  if (Result <> '') and FileExists(Result) then Exit;

  Result := ConcatPaths([GetCustomUserPath('demucs'), DEMUCS_EXE]);
  if FileExists(Result) then Exit;

  Result := FindDefaultExecutablePath(DEMUCS_EXE);
  if (Result <> '') and FileExists(Result) then Exit;

  {$IFDEF UNIX}
  Result := ConcatPaths([GetUserDir, '.local', 'bin', DEMUCS_EXE]);
  if FileExists(Result) then Exit;
  {$IFDEF DARWIN}
  Result := '/opt/homebrew/bin/' + DEMUCS_EXE;
  if FileExists(Result) then Exit;
  Result := '/usr/local/bin/' + DEMUCS_EXE;
  if FileExists(Result) then Exit;
  {$ENDIF}
  {$ENDIF}
  Result := '';
end;

// -----------------------------------------------------------------------------

function DemucsParams(const AInput, AOutDir: String): TStringArray;
begin
  // only two stems (voice and the rest), the default model, the files named
  // by stem in AOutDir/htdemucs. The device (cuda, mps, cpu) is chosen by demucs
  Result := ['--two-stems', 'vocals', '-n', 'htdemucs', '-o', AOutDir,
    '--filename', '{stem}.{ext}', AInput];
end;

// -----------------------------------------------------------------------------

function DemucsVocalsFile(const AOutDir: String): String;
begin
  Result := ConcatPaths([AOutDir, 'htdemucs', 'vocals.wav']);
end;

// -----------------------------------------------------------------------------

procedure FillComboWithChannelChoices(const ACombo: TComboBox; const AChannel: Integer);
begin
  with ACombo do
  begin
    Items.BeginUpdate;
    try
      Clear;
      Items.Add(lngChannelMix);
      Items.Add(lngChannelLeft);
      Items.Add(lngChannelRight);
      Items.Add(lngChannelCenter);
    finally
      Items.EndUpdate;
    end;
    if (AChannel >= 0) and (AChannel < Items.Count) then
      ItemIndex := AChannel
    else
      ItemIndex := 0;
  end;
end;

// -----------------------------------------------------------------------------

function AudioTrackLayout(const AIndex: Integer): String;
var
  i, n: Integer;
begin
  Result := '';
  n := -1;
  for i := 0 to High(frmMain.MPV.Core.TrackList) do
    if frmMain.MPV.Core.TrackList[i].Kind = ttAudio then
    begin
      Inc(n);
      if n = AIndex then
        Exit(LowerCase(frmMain.MPV.Core.TrackList[i].Channels));
    end;
end;

// -----------------------------------------------------------------------------

function LayoutHasCenter(const ALayout: String): Boolean;
begin
  // the layouts of ffmpeg with a front center channel. One unknown (empty,
  // "unknown6"...) is taken as without it: the mix is always safe
  Result := AnsiMatchText(ALayout, ['3.0', '3.0(back)', '3.1', '4.0', '4.1',
    '5.0', '5.0(side)', '5.1', '5.1(side)', '6.0', '6.0(front)', '6.1',
    '6.1(back)', '6.1(front)', '7.0', '7.0(front)', '7.1', '7.1(wide)',
    '7.1(wide-side)', '7.1(top)', '5.1.2', '5.1.4', '7.1.2', '7.1.4',
    '7.2.3', '9.1.4', '9.1.6', 'hexagonal', 'octagonal', 'hexadecagonal',
    'downmix', '22.2']);
end;

// -----------------------------------------------------------------------------

function LayoutIsMono(const ALayout: String): Boolean;
begin
  Result := (ALayout = 'mono') or (ALayout = '1') or (ALayout = '1ch');
end;

// -----------------------------------------------------------------------------

function AudioExtractFilter(const AChannel: TAudioChannel; const ALayout: String; const AVoiceFilter: Boolean): String;
var
  APan: String;
begin
  APan := '';
  if not LayoutIsMono(ALayout) then
    case AChannel of
      acLeft   : APan := 'pan=mono|c0=FL';
      acRight  : APan := 'pan=mono|c0=FR';
      acCenter : if LayoutHasCenter(ALayout) then APan := 'pan=mono|c0=FC';
    end;

  if not AVoiceFilter then
    Result := APan
  else if APan.IsEmpty then
    Result := VoiceFilterParams
  else
    // dialoguenhance needs a stereo input: after one channel, without it
    Result := APan + ',' + StringReplace(VoiceFilterParams, ',dialoguenhance', '', []);
end;

// -----------------------------------------------------------------------------

function AudioExtractParams(const AParams, AInput, AOutput: String; const ATrack: Integer; const AFilter: String): TStringArray;
var
  AParamArray: TStringArray;
  i, n: Integer;
  Added: Boolean;
begin
  AParamArray := AParams.Split(' ');
  SetLength(Result, Length(AParamArray) + 2);
  n := 0;
  Added := AFilter.IsEmpty;
  for i := 0 to High(AParamArray) do
  begin
    if not Added and (AParamArray[i] = '-y') then
    begin
      Result[n] := '-af';
      Result[n+1] := AFilter;
      Inc(n, 2);
      Added := True;
    end;
    Result[n] := StringsReplace(AParamArray[i], ['%input', '%output', '%trackid'],
      [AInput, AOutput, ATrack.ToString], []);
    Inc(n);
  end;
  if not Added then
  begin
    // no -y in custom parameters: the filter before the output (the last one)
    if n > 0 then
    begin
      Result[n+1] := Result[n-1];
      Result[n-1] := '-af';
      Result[n]   := AFilter;
      Inc(n, 2);
    end;
  end;
  SetLength(Result, n);
end;

// -----------------------------------------------------------------------------

end.
