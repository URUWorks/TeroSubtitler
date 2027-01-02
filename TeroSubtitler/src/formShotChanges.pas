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
 *  Copyright (C) 2023-2027 URUWorks, uruworks@gmail.com.
 *}

unit formShotChanges;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  Spin, UWTimeEdit, Types, process, StrUtils, LCLTranslator,procLocalize,
  MPVPlayer.SceneDetect;

type

  { TfrmShotChanges }

  TfrmShotChanges = class(TForm)
    btnApply: TButton;
    btnClose: TButton;
    btnImport: TButton;
    btnDetect: TButton;
    btnExport: TButton;
    btnRemove: TButton;
    chkCrossfades: TCheckBox;
    cboOffset: TComboBox;
    cboTimeCodeImport: TComboBox;
    cboTimeCodeExport: TComboBox;
    cboDetectApp: TComboBox;
    lblOffset: TLabel;
    lblDetectApp: TLabel;
    prbExtracting: TProgressBar;
    spnSensitivity: TFloatSpinEdit;
    lblSensitivity: TLabel;
    lblIdle: TLabel;
    lblTimeCodeIn: TLabel;
    lblTimeCodeOut: TLabel;
    mmoTimes: TMemo;
    tedOffset: TUWTimeEdit;
    procedure btnApplyClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure btnExportClick(Sender: TObject);
    procedure btnDetectClick(Sender: TObject);
    procedure btnImportClick(Sender: TObject);
    procedure btnRemoveClick(Sender: TObject);
    procedure chkCrossfadesChange(Sender: TObject);
    procedure cboDetectAppSelect(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure mmoTimesChange(Sender: TObject);
    procedure spnSensitivityChange(Sender: TObject);
  private
    FTimeElapsed: Double;
    FCancel: Boolean;
    FSMPTE: Boolean;
    FFromWave: Boolean; // the times in the memo are the ones of the timeline (ms)
    FDetector: TMPVSceneDetector; // the last native detection: its scores, to change the sensitivity at once
    FFillingMemo: Boolean;
    procedure FillNativeCuts;
    procedure SetControlsEnabled(const AValue: Boolean);
    procedure RunApp_CB(Sender, Context: TObject; Status: TRunCommandEventCode; const Message: String);
    function IsTimeCode(const ACode: Integer): Boolean;
    function IsTimeCodeOut(const ACode: Integer): Boolean;
    function LineToMs(const ALine: String; out AMs: Integer): Boolean;
    function DetectTimeCode(const ALine: String): Integer;
    function FillDialogFilter(const AAllSupportedFiles: Boolean): String;
    procedure SaveShotChangesCSV(const AFileName: String);
    function GetDetectApp: Integer;
    procedure SetDetectApp(const AApp: Integer);
    function AppUsesSensitivity: Boolean;
    procedure DetectNative;
  public

  end;

var
  frmShotChanges: TfrmShotChanges;

implementation

uses
  procTypes, procWorkspace, procConfig, procDialogs, UWSystem.TimeUtils,
  UWSystem.SysUtils, UWSystem.Process, formMain, UWSubtitleAPI.EDL,
  formCustomSelectDlg, procMPV, procFiles, procUndo, Math, formCustomQuestionDlg;

const
  tcFrames       = 0;
  tcSeconds      = 1;
  tcMilliseconds = 2;
  tcHHMMSSZZZ    = 3;
  tcHHMMSSFF     = 4;

  // cboDetectApp: the app of each item is in Objects (the saved setting is
  // the app, not the item index: PySceneDetect is only listed if installed)
  daFFmpeg       = 0;
  daSceneDetect  = 1;
  daNative       = 2; // UW_MPVPlayer's TMPVSceneDetector (libmpv)
  daGetSceneDetect = 3; // PySceneDetect isn't installed: install it

  // the order of the types in the dialogs (indexes of TShotChangeExts):
  // .shotchanges first, it's Tero's own format and the default to export
  ShotChangeFilterOrder : array[0..2] of Integer = (1, 0, 2);

{$R *.lfm}

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

// seconds with or without decimals, always with '.', whatever the system decimal separator
function SecondsToMs(const AText: String; out AMs: Integer): Boolean;
var
  fs: TFormatSettings;
  d: Double;
begin
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  fs.ThousandSeparator := #0;
  Result := TryStrToFloat(Trim(AText), d, fs) and (d >= 0) and (d < MaxInt / 1000);
  if Result then
    AMs := Round(d * 1000)
  else
    AMs := 0;
end;

// -----------------------------------------------------------------------------

function MsToSeconds(const AMs: Integer): String;
var
  fs: TFormatSettings;
begin
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  Result := FormatFloat('0.000', AMs / 1000, fs);
end;

// -----------------------------------------------------------------------------

// the frames of the shot changes are the ones of the video, not of the
// subtitle: the frames and SMPTE times of the list, of the files imported and
// exported (.shotchanges, csv, edl, xml) and of the offset use the frame rate
// of the video (a 23.976 video in a 25 fps project gave frame 50 for 48 and
// later more and more), the one of the project without media
function ShotFPS: Double;
begin
  if Assigned(frmMain.MPV) and Assigned(frmMain.MPV.Core) and frmMain.MPV.Core.IsMediaLoaded then
    Result := frmMain.MPV.Core.GetVideoFPS
  else
    Result := GetFPS;
end;

// the list shows the times as SMPTE in frame mode, as ms otherwise (the
// format of each line is detected by its shape, so both are read back)
function ListTimeCode: Integer;
begin
  if Workspace.WorkMode = wmFrames then
    Result := tcHHMMSSFF
  else
    Result := tcMilliseconds;
end;

function MsToListTime(const AMs: Integer): String;
begin
  if Workspace.WorkMode = wmFrames then
    Result := MSToHHMMSSFFTime(AMs, ShotFPS)
  else
    Result := IntToStr(AMs);
end;

// imported times: as SMPTE if the file had them (edl, a csv with timecodes),
// as the list shows them otherwise. LineToMs reads both back
function ImportedTimeCode(const ASMPTE: Boolean): Integer;
begin
  if ASMPTE then
    Result := tcHHMMSSFF
  else
    Result := ListTimeCode;
end;

function ImportedTimeToStr(const AMs: Integer; const ASMPTE: Boolean): String;
begin
  if ASMPTE then
    Result := MSToHHMMSSFFTime(AMs, ShotFPS)
  else
    Result := MsToListTime(AMs);
end;

// -----------------------------------------------------------------------------

// slugs, stills, black, etc.: events without a real clip timecode.
// "CLIP HAD NO TIMECODE TRACK" is not one of them: the clip times are still
// valid, counted from 00:00:00:00
function IsEDLEventWithoutTimecode(const AItem: PItem): Boolean;
begin
  Result := (AItem^.ReelName.ToUpper = 'BL') or (AItem^.ReelName.ToUpper = 'BLACK') or
    (AItem^.ClipName.ToUpper = 'SLUG') or AItem^.Comment.ToUpper.Contains('IS A STILL');
end;

// -----------------------------------------------------------------------------

// the sensitivity is FFmpeg's scene score (0.1..0.9, 0.4 by default), that is
// about the average pixel difference / 100. detect-content uses the average
// HSV difference (0..255, 27 by default): 0.4 gives its default, 0.1 = 7 and
// 0.9 = 61, higher is less sensitive in both
function SceneDetectThreshold(const ASensitivity: Double): String;
var
  fs: TFormatSettings;
  t: Double;
begin
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  t := ASensitivity * 67.5;
  if t < 1 then
    t := 1
  else if t > 255 then
    t := 255;
  Result := FloatToStrF(t, ffFixed, 15, 1, fs);
end;

// -----------------------------------------------------------------------------

// the cuts (ms) of a "scenedetect list-scenes" CSV: an optional "Timecode
// List:" line (not with --skip-cuts), the header and a line per scene. The
// columns are found by the header; the start of the first scene (0) isn't a cut
procedure ParseSceneDetectCSV(const ACSV, ATimes: TStrings);
var
  i, j, h, colSecs, colTC, ms: Integer;
  cols: TStringArray;
  fs: TFormatSettings;
  v: Double;
begin
  fs := DefaultFormatSettings;
  fs.DecimalSeparator := '.';
  colSecs := -1;
  colTC   := 2;
  h := -1;
  for i := 0 to ACSV.Count-1 do
    if ACSV[i].StartsWith('Scene Number') then
    begin
      h := i;
      cols := ACSV[i].Split(',');
      for j := 0 to High(cols) do
        if Trim(cols[j]) = 'Start Time (seconds)' then
          colSecs := j
        else if Trim(cols[j]) = 'Start Timecode' then
          colTC := j;
      Break;
    end;

  if h < 0 then Exit;

  for i := h+1 to ACSV.Count-1 do
  begin
    cols := ACSV[i].Split(',');
    ms := 0;
    if (colSecs >= 0) and (colSecs <= High(cols)) and TryStrToFloat(Trim(cols[colSecs]), v, fs) then
      ms := Round(v * 1000)
    else if colTC <= High(cols) then
      ms := StringToTime(Trim(cols[colTC]));

    if ms > 0 then
      ATimes.Add(ms.ToString);
  end;
end;

// -----------------------------------------------------------------------------

{ CSV }

// the fields of a CSV line, with quoted fields ("a, b", "" is a quote)
function SplitCSVLine(const ALine: String; const ADelim: Char): TStringArray;
var
  i: Integer;
  InQ: Boolean;
  f: String;

  procedure AddField;
  begin
    SetLength(Result, Length(Result)+1);
    Result[High(Result)] := Trim(f);
    f := '';
  end;

begin
  Result := NIL;
  f := '';
  InQ := False;
  i := 1;
  while i <= Length(ALine) do
  begin
    if InQ then
    begin
      if ALine[i] = '"' then
      begin
        if (i < Length(ALine)) and (ALine[i+1] = '"') then
        begin
          f := f + '"';
          Inc(i);
        end
        else
          InQ := False;
      end
      else
        f := f + ALine[i];
    end
    else if ALine[i] = '"' then
      InQ := True
    else if ALine[i] = ADelim then
      AddField
    else
      f := f + ALine[i];
    Inc(i);
  end;
  AddField;
end;

// the first column of AHeader (lowercase) that is one of ANames, in the order
// of ANames (the first name is the preferred one). -1 if none
function FindCSVColumn(const AHeader: TStringArray; const ANames: array of String): Integer;
var
  i, j: Integer;
begin
  Result := -1;
  for j := 0 to High(ANames) do
    for i := 0 to High(AHeader) do
      if AHeader[i] = ANames[j] then
        Exit(i);
end;

// a time of a CSV cell: SMPTE (hh:mm:ss:ff or ;ff), hh:mm:ss.zzz, seconds or
// frames/ms. The header says what an integer or a decimal number is; without
// it an integer is frames (editing apps) and a decimal number seconds
function CSVValueToMs(const AValue, AHeader: String; out AMs: Integer; out ASMPTE: Boolean): Boolean;
var
  s: String;
  n: Integer;
begin
  AMs := 0;
  ASMPTE := False;
  Result := False;
  s := Trim(AValue);
  if s = '' then Exit;

  n := Length(s.Split([':', ';']));
  if n = 4 then
  begin
    AMs := SMPTEStringToMS(s, ShotFPS);
    ASMPTE := True;
    Result := True;
  end
  else if (n = 3) or (n = 2) then
  begin
    AMs := StringToTime(StringReplace(s, ',', '.', []));
    Result := True;
  end
  else if IsInteger(s) then
  begin
    if (Pos('(ms)', AHeader) > 0) or (Pos('millisec', AHeader) > 0) then
      AMs := StrToIntDef(s, 0)
    else if (Pos('sec', AHeader) > 0) or (AHeader.EndsWith('(s)')) then
      Result := SecondsToMs(s, AMs)
    else
      AMs := FramesToTime(StrToIntDef(s, 0), ShotFPS);
    Result := True;
  end
  else
    Result := SecondsToMs(StringReplace(s, ',', '.', []), AMs);

  Result := Result and (AMs >= 0);
end;

// the cuts (ms) of a CSV with a row per shot/clip/event: the one of
// PySceneDetect, an edit index (DaVinci Resolve), a list of markers... The
// columns are found by the header: the start of each shot (record/timeline
// times first, then the source ones), or its end, or its duration (the cuts
// are the sum). Without a known header, the first column. Timecodes that
// start at 01:00:00:00 (or another hour) are counted from that hour. With a
// track column, only the video tracks
function ParseShotChangesCSV(const ALines: TStrings; const ATimes: TStrings; out ASMPTE: Boolean): Boolean;
const
  StartNames: array[0..14] of String = ('record in', 'rec in', 'timeline in',
    'start timecode', 'start time', 'start tc', 'timecode in', 'tc in', 'in',
    'start', 'timecode', 'source in', 'src in', 'start time (seconds)', 'start frame');
  EndNames: array[0..12] of String = ('record out', 'rec out', 'timeline out',
    'end timecode', 'end time', 'end tc', 'timecode out', 'tc out', 'out',
    'end', 'source out', 'src out', 'end time (seconds)');
  DurNames: array[0..9] of String = ('duration', 'dur', 'duration (timecode)',
    'length (timecode)', 'length', 'duration (seconds)', 'length (seconds)',
    'duration (frames)', 'length (frames)', 'frames');
  TrackNames: array[0..2] of String = ('v', 'track', 'track type');
var
  i, j, h, c, x, colStart, colEnd, colDur, colTrack, Base, Sum: Integer;
  Delim: Char;
  Cols, Head: TStringArray;
  First: String;
  Times: TIntegerDynArray;
  AnySMPTE, IsSMPTE, OnlyVideo: Boolean;

  procedure AddTime(const AValue: Integer);
  begin
    SetLength(Times, Length(Times)+1);
    Times[High(Times)] := AValue;
  end;

  function Cell(const AIndex: Integer): String;
  begin
    if (AIndex >= 0) and (AIndex <= High(Cols)) then
      Result := Cols[AIndex]
    else
      Result := '';
  end;

begin
  Result := False;
  ASMPTE := False;
  Times := NIL;
  Head := NIL;
  if ALines.Count = 0 then Exit;

  // the delimiter: the one the first lines use most
  First := '';
  for i := 0 to Min(ALines.Count-1, 5) do
    First := First + ALines[i];
  Delim := ',';
  if (First.CountChar(';') > First.CountChar(Delim)) then Delim := ';';
  if (First.CountChar(#9) > First.CountChar(Delim)) then Delim := #9;

  // the header: the first line with a known column (PySceneDetect writes a
  // "Timecode List:" line before it)
  h := -1;
  colStart := -1;
  colEnd   := -1;
  colDur   := -1;
  colTrack := -1;
  for i := 0 to Min(ALines.Count-1, 10) do
  begin
    Head := SplitCSVLine(LowerCase(StringReplace(ALines[i], #$EF#$BB#$BF, '', [])), Delim);
    colStart := FindCSVColumn(Head, StartNames);
    colEnd   := FindCSVColumn(Head, EndNames);
    colDur   := FindCSVColumn(Head, DurNames);
    if (colStart >= 0) or (colEnd >= 0) or (colDur >= 0) then
    begin
      h := i;
      colTrack := FindCSVColumn(Head, TrackNames);
      Break;
    end;
  end;

  // without a header: the first column of every line
  if h < 0 then
  begin
    Head := NIL;
    colStart := 0;
  end;

  // only the video tracks, if the track column has any
  OnlyVideo := False;
  if colTrack >= 0 then
    for i := h+1 to ALines.Count-1 do
    begin
      Cols := SplitCSVLine(ALines[i], Delim);
      if Cell(colTrack).ToUpper.StartsWith('V') then
      begin
        OnlyVideo := True;
        Break;
      end;
    end;

  AnySMPTE := False;
  Sum := 0;
  for i := h+1 to ALines.Count-1 do
  begin
    if Trim(ALines[i]) = '' then Continue;
    Cols := SplitCSVLine(ALines[i], Delim);
    if OnlyVideo and not Cell(colTrack).ToUpper.StartsWith('V') then Continue;

    if colStart >= 0 then
    begin
      if Head <> NIL then First := Head[colStart] else First := '';
      if CSVValueToMs(Cell(colStart), First, x, IsSMPTE) then
      begin
        AddTime(x);
        AnySMPTE := AnySMPTE or IsSMPTE;
      end;
    end
    else if colEnd >= 0 then
    begin
      if CSVValueToMs(Cell(colEnd), Head[colEnd], x, IsSMPTE) then
      begin
        AddTime(x);
        AnySMPTE := AnySMPTE or IsSMPTE;
      end;
    end
    else if CSVValueToMs(Cell(colDur), Head[colDur], x, IsSMPTE) and (x > 0) then
    begin
      Sum := Sum + x;
      AddTime(Sum);
    end;
  end;

  if Length(Times) = 0 then Exit;

  // sort (insertion, the list is almost sorted)
  for i := 1 to High(Times) do
  begin
    x := Times[i];
    c := i - 1;
    while (c >= 0) and (Times[c] > x) do
    begin
      Times[c+1] := Times[c];
      Dec(c);
    end;
    Times[c+1] := x;
  end;

  // with the ends (or the durations) the last one is the end of the video,
  // not a cut
  if colStart < 0 then
  begin
    SetLength(Times, Length(Times)-1);
    if Length(Times) = 0 then Exit;
  end;

  // SMPTE timecodes usually start at 01:00:00:00: subtract the hour of the
  // first one
  Base := 0;
  if AnySMPTE then
    for j := 23 downto 1 do
      if SMPTEStringToMS(Format('%.2d:00:00:00', [j]), ShotFPS) <= Times[0] then
      begin
        Base := SMPTEStringToMS(Format('%.2d:00:00:00', [j]), ShotFPS);
        Break;
      end;

  // the start of the video and repeated cuts aren't cuts
  for i := 0 to High(Times) do
  begin
    x := Times[i] - Base;
    if (x > 0) and ((i = 0) or (Times[i] <> Times[i-1])) then
      ATimes.Add(x.ToString);
  end;
  ASMPTE := AnySMPTE;
  Result := ATimes.Count > 0;
end;

// -----------------------------------------------------------------------------

{ TfrmShotChanges }

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.FormCreate(Sender: TObject);
var
  i: Integer;
begin
  try
    with cboDetectApp.Items do
    begin
      BeginUpdate;
      Clear;
      AddObject(lngscBuiltin, TObject(PtrInt(daNative)));
      AddObject('FFmpeg', TObject(PtrInt(daFFmpeg)));
      if FileExists(SceneDetectFileName) then
        AddObject('PySceneDetect', TObject(PtrInt(daSceneDetect)))
      else
        AddObject(lngscGetSceneDetect, TObject(PtrInt(daGetSceneDetect)));
      EndUpdate;
    end;
    with cboTimeCodeImport.Items do
    begin
      BeginUpdate;
      Clear;
      Add(lngscFrames);
      Add(lngscSeconds);
      Add(lngscMilliseconds);
      Add(lngscHHMMSSZZZ);
      Add(lngscHHMMSSFF);
      EndUpdate;
    end;
    cboTimeCodeExport.Items.Assign(cboTimeCodeImport.Items);
    cboTimeCodeImport.ItemIndex := 2;
    cboTimeCodeExport.ItemIndex := 4;
    SetDetectApp(daNative);
    tedOffset.FPS      := ShotFPS;
    tedOffset.TimeMode := GetTimeEditMode;
  finally
  end;

  FCancel   := False;
  FSMPTE    := False;
  FFromWave := False;
  FDetector := NIL;
  FFillingMemo := False;

  // an audio file can have a list (imported, edited), but nothing to detect
  btnDetect.Enabled := frmMain.MPV.Core.IsMediaLoaded and MPVHasPicture;

  with frmMain.WAVE do
    if Length(GetSceneChangeList) > 0 then
    begin
      mmoTimes.Lines.BeginUpdate;
      try
        // the timeline has them in entry time (with the video offset), the
        // memo and the cache in video time
        for i := 0 to High(GetSceneChangeList) do
          mmoTimes.Lines.Add(MsToListTime(EntryToVideoMS(GetSceneChangeList[i])));
      finally
        mmoTimes.Lines.EndUpdate;
        mmoTimesChange(NIL);
      end;
      FFromWave := True;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  SaveFormSettings(Self, Format('%d,%d,%d,%d', [GetDetectApp, cboTimeCodeImport.ItemIndex, cboTimeCodeExport.ItemIndex, Ord(chkCrossfades.Checked)]));
  FreeAndNil(FDetector);
  CloseAction := caFree;
  frmShotChanges := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // detecting: cancel it first (the detection loop is running in this form)
  CanClose := btnClose.Tag = 0;
  if not CanClose then
    FCancel := True;
end;

// -----------------------------------------------------------------------------

function TfrmShotChanges.GetDetectApp: Integer;
begin
  if cboDetectApp.ItemIndex >= 0 then
    Result := PtrInt(cboDetectApp.Items.Objects[cboDetectApp.ItemIndex])
  else
    Result := daNative;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.SetDetectApp(const AApp: Integer);
var
  i: Integer;
begin
  for i := 0 to cboDetectApp.Items.Count-1 do
    if PtrInt(cboDetectApp.Items.Objects[i]) = AApp then
    begin
      cboDetectApp.ItemIndex := i;
      Exit;
    end;
  // not available (PySceneDetect no longer installed)
  cboDetectApp.ItemIndex := 0;
end;

// -----------------------------------------------------------------------------

// the sensitivity is used by the built-in detection, and by FFmpeg and
// PySceneDetect only if their parameters have %value (custom parameters, or
// the ones of the old PySceneDetect versions, may not have it)

function TfrmShotChanges.AppUsesSensitivity: Boolean;
begin
  case GetDetectApp of
    daFFmpeg      : if Tools.FFmpeg_ParamsForShotChanges <> '' then
                      Result := Pos('%value', Tools.FFmpeg_ParamsForShotChanges) > 0
                    else
                      Result := Pos('%value', FFMPEG_SCParams) > 0;
    daSceneDetect : if Tools.PySceneDetect_Params <> '' then
                      Result := Pos('%value', Tools.PySceneDetect_Params) > 0
                    else
                      Result := Pos('%value', SCENEDETECT_SCParams) > 0;
  else
    Result := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.cboDetectAppSelect(Sender: TObject);
var
  i: Integer;
begin
  // "PySceneDetect (install)...": installed, it's listed as the others
  if (Sender <> NIL) and (GetDetectApp = daGetSceneDetect) then
  begin
    if InstallSceneDetect then
    begin
      i := cboDetectApp.ItemIndex;
      cboDetectApp.Items[i] := 'PySceneDetect';
      cboDetectApp.Items.Objects[i] := TObject(PtrInt(daSceneDetect));
      cboDetectApp.ItemIndex := i;
    end
    else
      SetDetectApp(daNative);
  end;
  // grey, if the selected app doesn't use it
  spnSensitivity.Enabled := cboDetectApp.Enabled and AppUsesSensitivity;
  lblSensitivity.Enabled := spnSensitivity.Enabled;
  // only the built-in detection tells dissolves and fades from cuts
  chkCrossfades.Enabled := cboDetectApp.Enabled and (GetDetectApp = daNative);
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.FormShow(Sender: TObject);
var
  s: String;
  AParamArray: TStringArray;
begin
  CheckColorTheme(Self);
  s := LoadFormSettings(Self);
  if not s.IsEmpty then
  begin
    AParamArray := s.Split(',');
    if Length(AParamArray) >= 3 then
    begin
      SetDetectApp(StrToIntDef(AParamArray[0], daNative));
      cboTimeCodeImport.ItemIndex := AParamArray[1].ToInteger;
      cboTimeCodeExport.ItemIndex := AParamArray[2].ToInteger;
      if Length(AParamArray) >= 4 then
      begin
        // not chkCrossfadesChange: there is no detection yet
        chkCrossfades.OnChange := NIL;
        chkCrossfades.Checked  := AParamArray[3] <> '0';
        chkCrossfades.OnChange := @chkCrossfadesChange;
      end;
    end;
  end;
  // the times of the timeline are in ms, whatever was used the last time
  if FFromWave then
    cboTimeCodeImport.ItemIndex := ListTimeCode;
  cboDetectAppSelect(NIL);
  mmoTimesChange(NIL);
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.mmoTimesChange(Sender: TObject);
begin
  // edited, imported or detected with another app: the scores of the last
  // native detection are not the list anymore
  // (Sender = NIL: only refreshing the buttons)
  if (Sender <> NIL) and not FFillingMemo and Assigned(FDetector) and not FDetector.IsRunning then
    FreeAndNil(FDetector);
  // not while detecting (see SetControlsEnabled)
  if btnClose.Tag <> 0 then Exit;
  btnExport.Enabled := (mmoTimes.Lines.Count > 0);
  // nothing to apply with an empty list (Remove takes them off the timeline)
  btnApply.Enabled  := btnExport.Enabled;
  btnRemove.Enabled := btnExport.Enabled or (frmMain.WAVE.GetSceneChangeCount > 0);
end;

// -----------------------------------------------------------------------------

// the list and the shot changes of the timeline (and their cache, so they
// aren't loaded again with the video)
procedure TfrmShotChanges.btnRemoveClick(Sender: TObject);
var
  OldList: TIntegerDynArray;
begin
  if (frmMain.WAVE.GetSceneChangeCount > 0) and
    (CustomQuestionDialog(lngscRemoveAll, lngscRemoveAllInfo, [dbYes, dbNo]) <> mrYes) then Exit;

  FFillingMemo := True;
  try
    mmoTimes.Clear;
  finally
    FFillingMemo := False;
  end;
  FreeAndNil(FDetector);
  FFromWave := False;

  if frmMain.WAVE.GetSceneChangeCount > 0 then
  begin
    OldList := Copy(frmMain.WAVE.GetSceneChangeList);
    frmMain.WAVE.ClearSceneChange;
    SaveShotChangesCache;
    UndoInstance.AddUndoShotChanges(OldList);
  end;
  mmoTimesChange(NIL);
end;

// -----------------------------------------------------------------------------

// the dissolves and fades of the built-in detection: after a detection they
// are added or taken out at once, from its scores (as the sensitivity)
procedure TfrmShotChanges.chkCrossfadesChange(Sender: TObject);
begin
  spnSensitivityChange(NIL);
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.btnCloseClick(Sender: TObject);
begin
  if btnClose.Tag = 0 then
    Close
  else
    FCancel := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.btnApplyClick(Sender: TObject);
var
  i, v : Integer;
  s : String;
  SC, OldList : TIntegerDynArray;
  Cache : TStringList;
begin
  if mmoTimes.Lines.Count > 0 then
  begin
    for i := mmoTimes.Lines.Count-1 downto 0 do
      if not LineToMs(mmoTimes.Lines[i], v) then
        mmoTimes.Lines.Delete(i);

    SC := NIL;
    SetLength(SC, mmoTimes.Lines.Count);
    // the cache is always in ms (it is loaded with WAVE.LoadSceneChangeFile),
    // whatever the format of the times in the memo, with the offset applied.
    // In video time, as they are in the timeline: without "-1" (a cache
    // file of older versions, with the SMPTE mode, is converted here once)
    Cache := TStringList.Create;
    try
      for i := 0 to mmoTimes.Lines.Count-1 do
      begin
        LineToMs(mmoTimes.Lines[i], v);

        if tedOffset.Value > 0 then
          v := v + iff(cboOffset.ItemIndex = 0, tedOffset.Value, -tedOffset.Value);

        if FSMPTE and (Workspace.WorkMode = wmTime) then
          v := Round(v * 1.001);

        Cache.Add(v.ToString);
        SC[i] := VideoToEntryMS(v);
      end;

      // saved to load them again with the video (only a cache: an error here
      // must not stop applying them)
      if frmMain.MPV.Core.FileName <> '' then
      try
        s := ShotChangesFileName(frmMain.MPV.Core.FileName, '.shotchanges');
        ForceDirectories(ExtractFileDir(s));
        Cache.SaveToFile(s);
      except
      end;

      with frmMain.WAVE do
      begin
        OldList := Copy(GetSceneChangeList);
        SetSceneChangeList(SC);
        UndoInstance.AddUndoShotChanges(OldList);
        //SaveSceneChangeFile(s);
      end;
    finally
      SetLength(SC, 0);
      Cache.Free;
    end;

    Close;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.btnImportClick(Sender: TObject);
var
  i   : Integer;
  edl : TEDL;
  ATracks: TStrings = NIL;
  Tracks, TrackNames: TStringList;
  Selected, s: String;
  c, x, h, Base: Integer;
  UseSource, IsSMPTE: Boolean;
  Times: TIntegerDynArray;

  procedure AddTime(const AValue: Integer);
  begin
    SetLength(Times, Length(Times)+1);
    Times[High(Times)] := AValue;
  end;

begin
  with TOpenDialog.Create(Self) do
  try
    Title   := lngOpenFile;
    Filter  := FillDialogFilter(True);
    Options := Options + [ofFileMustExist];

    if Execute then
    begin
      if FileName.ToLower.EndsWith('.edl') or FileName.ToLower.EndsWith('.xml') then
      begin
        edl := TEDL.Create('', '', ShotFPS, FormatSettings, TFCM(Integer(Workspace.FPS.InputFPS.Mode)));
        try
          if edl.GetXMLTrackList(FileName, ATracks) and (ATracks.Count > 1) then
            edl.ID := formCustomSelectDlg.ExecuteDialog(lngMultipleTracksDetected, lngSelectTrackToUse, ATracks);

          edl.LoadFromFile(FileName);
          mmoTimes.Lines.BeginUpdate;
          try
            mmoTimes.Clear;
            // edl tracks (V, A, A2, AA, AA/V, B...), video ones first. With
            // more than one, ask which to use (e.g. Final Cut Pro 7 can export
            // all the cuts in the audio track)
            Selected := '';
            TrackNames := TStringList.Create;
            Tracks := TStringList.Create;
            try
              for x := 0 to 1 do
                for i := 0 to edl.Items.Count-1 do
                  with edl.Items[i]^ do
                    if not IsEDLEventWithoutTimecode(edl.Items[i]) and
                      (TrackName <> '') and (TrackNames.IndexOf(TrackName) < 0) and
                      ((x = 0) = ((Pos('V', TrackName) > 0) or (TrackName = 'B'))) then
                      TrackNames.Add(TrackName);

              if TrackNames.Count = 1 then
                Selected := TrackNames[0]
              else if TrackNames.Count > 1 then
              begin
                for x := 0 to TrackNames.Count-1 do
                begin
                  c := 0;
                  for i := 0 to edl.Items.Count-1 do
                    if (edl.Items[i]^.TrackName = TrackNames[x]) and
                      not IsEDLEventWithoutTimecode(edl.Items[i]) then Inc(c);
                  Tracks.Add(Format('%s (%d)', [TrackNames[x], c]));
                end;
                x := formCustomSelectDlg.ExecuteDialog(lngMultipleTracksDetected, lngSelectTrackToUse, Tracks);
                if (x < 0) or (x >= TrackNames.Count) then x := 0;
                Selected := TrackNames[x];
              end;
            finally
              Tracks.Free;
              TrackNames.Free;
            end;

            // the video is the edited program: use the sequence (record)
            // times. Some exporters write broken record times (e.g. Shutter
            // Encoder drops the minutes: 00:00:57:23 -> 00:00:00:01), if they
            // go backwards use the clip (source) times
            UseSource := False;
            c := -1;
            for i := 0 to edl.Items.Count-1 do
              with edl.Items[i]^ do
                if ((Selected = '') or (TrackName = Selected)) and not IsEDLEventWithoutTimecode(edl.Items[i]) then
                begin
                  if (TapeOut < TapeIn) or (Integer(TapeIn) < c) then
                  begin
                    UseSource := True;
                    Break;
                  end;
                  c := TapeIn;
                end;

            // xml: only the clip times
            if FileName.ToLower.EndsWith('.xml') then
              UseSource := True;

            // every edit point (in and out)
            Times := NIL;
            for i := 0 to edl.Items.Count-1 do
              with edl.Items[i]^ do
                if ((Selected = '') or (TrackName = Selected)) and not IsEDLEventWithoutTimecode(edl.Items[i]) then
                begin
                  if UseSource then
                  begin
                    AddTime(ClipIn);
                    AddTime(ClipOut);
                  end
                  else
                  begin
                    AddTime(TapeIn);
                    AddTime(TapeOut);
                  end;
                end;

            if Length(Times) > 0 then
            begin
              // the timecodes usually start at 01:00:00:00: subtract the
              // hour of the first one
              c := MaxInt;
              for i := 0 to High(Times) do
                if Times[i] < c then c := Times[i];

              Base := 0;
              for h := 23 downto 1 do
                if SMPTEStringToMS(Format('%.2d:00:00:00', [h]), ShotFPS, edl.Header.FCM = fcmDROPFRAME) <= c then
                begin
                  Base := SMPTEStringToMS(Format('%.2d:00:00:00', [h]), ShotFPS, edl.Header.FCM = fcmDROPFRAME);
                  Break;
                end;

              // subtract and sort (insertion, the edl is almost sorted)
              for i := 0 to High(Times) do
              begin
                x := Times[i] - Base;
                c := i - 1;
                while (c >= 0) and (Times[c] > x) do
                begin
                  Times[c+1] := Times[c];
                  Dec(c);
                end;
                Times[c+1] := x;
              end;

              for i := 0 to High(Times) do
                // skip the start of the video and repeated cuts (same cut in
                // several events/tracks)
                if (Times[i] > 0) and ((i = 0) or (Times[i] <> Times[i-1])) then
                  mmoTimes.Lines.Add(ImportedTimeToStr(Times[i], True));
            end;
          finally
            mmoTimes.Lines.EndUpdate;
          end;
          // the edl times are SMPTE: shown as they are in the file
          cboTimeCodeImport.ItemIndex := ImportedTimeCode(True);
          FFromWave := False;
        finally
          // the edl times are already real times (SMPTEStringToMS uses the
          // real fps), they don't need the 1.001 correction when applying
          FSMPTE := False;
          edl.Free;
          if Assigned(ATracks) then ATracks.Free;
        end;
      end
      else if FileName.ToLower.EndsWith('.csv') then
      begin
        // a row per shot: PySceneDetect, an edit index, markers...
        Tracks := TStringList.Create;
        TrackNames := TStringList.Create;
        try
          Tracks.LoadFromFile(FileName);
          if ParseShotChangesCSV(Tracks, TrackNames, IsSMPTE) then
          begin
            // in ms: shown as SMPTE if the csv had timecodes (or in frame
            // mode), as ms otherwise
            for i := 0 to TrackNames.Count-1 do
              TrackNames[i] := ImportedTimeToStr(StrToIntDef(TrackNames[i], 0), IsSMPTE);
            mmoTimes.Lines.Assign(TrackNames);
            cboTimeCodeImport.ItemIndex := ImportedTimeCode(IsSMPTE);
            FFromWave := False;
            // already real times, as the edl ones
            FSMPTE := False;
          end
          else
            ShowErrorMessageDialog(lngFailed);
        finally
          TrackNames.Free;
          Tracks.Free;
        end;
      end
      else
      begin
        mmoTimes.Lines.LoadFromFile(FileName);
        FFromWave := False;
        FSMPTE := False;
        // "-1": saved by Apply with SMPTE times (see btnApplyClick)
        if (mmoTimes.Lines.Count > 0) and (Trim(mmoTimes.Lines[0]) = '-1') then
        begin
          FSMPTE := True;
          mmoTimes.Lines.Delete(0);
        end;

        // the format of the times (ms, seconds, hh:mm:ss.zzz, hh:mm:ss:ff)
        for i := 0 to mmoTimes.Lines.Count-1 do
          if Trim(mmoTimes.Lines[i]) <> '' then
          begin
            c := DetectTimeCode(mmoTimes.Lines[i]);
            if c >= 0 then
              cboTimeCodeImport.ItemIndex := c;
            Break;
          end;

        // only integers: frames or milliseconds? With the media loaded, the
        // last cut read as frames must be inside the video, if not they are
        // milliseconds (a list of cuts read as ms when they are frames ends
        // at 1/24 of the video). Without media, the selected one.
        if (IsTimeCode(tcFrames) or IsTimeCode(tcMilliseconds)) and frmMain.MPV.Core.IsMediaLoaded and
          (frmMain.MPV.Core.GetMediaLenInMs > 0) then
        begin
          x := 0;
          c := 0;
          for i := 0 to mmoTimes.Lines.Count-1 do
            if Trim(mmoTimes.Lines[i]) <> '' then
            begin
              if not IsInteger(Trim(mmoTimes.Lines[i])) then
              begin
                c := -1;
                Break;
              end;
              if StrToIntDef(Trim(mmoTimes.Lines[i]), 0) > x then x := StrToIntDef(Trim(mmoTimes.Lines[i]), 0);
            end;

          if (c = 0) and (x > 0) then
          begin
            if FramesToTime(x, ShotFPS) <= frmMain.MPV.Core.GetMediaLenInMs + 2000 then
              cboTimeCodeImport.ItemIndex := tcFrames
            else
              cboTimeCodeImport.ItemIndex := tcMilliseconds;
          end;
        end;
      end;
    end;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.btnExportClick(Sender: TObject);
var
  i, x, v, c : Integer;
  s    : String;
  edl  : TEDL;
  sl   : TStringList;
begin
  if mmoTimes.Lines.Count > 0 then
    with TSaveDialog.Create(frmMain) do
    try
      Title    := lngSaveFile;
      Filter   := FillDialogFilter(False);
      FilterIndex := 1; // .shotchanges
      FileName := '';
      Options  := [ofOverwritePrompt, ofEnableSizing];
      if Execute then
      begin
        // macOS: the dialog doesn't always add the extension of the selected
        // type (#3); without it the times were saved as a plain list
        if (FilterIndex >= 1) and (FilterIndex <= Length(TShotChangeExts)) then
          FileName := EnsureSaveFileExt(FileName, TShotChangeExts[ShotChangeFilterOrder[FilterIndex-1]], Filter)
        else if FilterIndex = Length(TShotChangeExts)+1 then
          FileName := EnsureSaveFileExt(FileName, '.csv', Filter);
        if FileName.IsEmpty then Exit;

        if FileName.ToLower.EndsWith('.edl') or FileName.ToLower.EndsWith('.xml') then
        begin
          edl := TEDL.Create('', frmMain.MPV.Core.FileName, ShotFPS, FormatSettings);
          try
            // the XML of Final Cut Pro needs the duration of the video
            if frmMain.MPV.Core.IsMediaLoaded then
            begin
              edl.MediaDuration := Max(0, frmMain.MPV.Core.GetMediaLenInMs);
              edl.VideoWidth    := frmMain.MPV.Core.GetVideoWidth;
              edl.VideoHeight   := frmMain.MPV.Core.GetVideoHeight;
            end;
            x := 0;
            c := 0;
            for i := 0 to mmoTimes.Lines.Count-1 do
              if LineToMs(mmoTimes.Lines[i], v) and (v > x) then
              begin
                Inc(c);
                edl.AddItem(c, '',  totV, tocC, x, v, 0, 0, '', '');
                x := v;
              end;
            edl.SaveToFile(FileName);
          finally
            edl.Free;
          end;
        end
        else if FileName.ToLower.EndsWith('.csv') then
          SaveShotChangesCSV(FileName)
        else
        begin
          //mmoTimes.Lines.SaveToFile(FileName);
          sl := TStringList.Create;
          try
            for i := 0 to mmoTimes.Lines.Count-1 do
            begin
              if not LineToMs(mmoTimes.Lines[i], x) then Continue;

              if IsTimeCodeOut(tcFrames) then
                s := TimeToFrames(x, ShotFPS).ToString
              else if IsTimeCodeOut(tcSeconds) then
                s := MsToSeconds(x)
              else if IsTimeCodeOut(tcMilliseconds) then
                s := x.ToString
              else if IsTimeCodeOut(tcHHMMSSFF) then
                s := MSToHHMMSSFFTime(x, ShotFPS) // SMPTE (counting frames)
              else
                s := TimeToString(x, 'hh:mm:ss.zzz');

              sl.Add(s);
            end;
            sl.SaveToFile(FileName);
          finally
            sl.Free;
          end;
        end;
      end;
    finally
      Free;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.SetControlsEnabled(const AValue: Boolean);
begin
  lblIdle.Caption := '';
  prbExtracting.Visible := not AValue;
  lblIdle.Visible := not AValue;
  mmoTimes.Enabled := AValue;
  btnImport.Enabled := AValue;
  btnDetect.Enabled := AValue and frmMain.MPV.Core.IsMediaLoaded and MPVHasPicture;
  cboDetectApp.Enabled := AValue;
  cboTimeCodeImport.Enabled := AValue;
  cboTimeCodeExport.Enabled := AValue;
  btnApply.Enabled := AValue;
  spnSensitivity.Enabled := AValue and AppUsesSensitivity;
  lblSensitivity.Enabled := spnSensitivity.Enabled;
  cboOffset.Enabled := AValue;
  tedOffset.Enabled := AValue;
  chkCrossfades.Enabled := AValue and (GetDetectApp = daNative);
  btnRemove.Enabled := False; // mmoTimesChange, when enabled

  if AValue then
  begin
    btnClose.Caption := lngbtnClose;
    btnClose.Tag := 0;
    mmoTimesChange(NIL);
  end
  else
  begin
    btnClose.Caption := lngbtnCancel;
    btnClose.Tag := 1;
    btnExport.Enabled := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure RunAppTime_CB(const TimeElapsed: Double; var Cancel: Boolean);
begin
  frmShotChanges.lblIdle.Caption := Format(lngElapsedTime, [TimeToString(Trunc(TimeElapsed)*1000, 'mm:ss')]);
  Cancel := frmShotChanges.FCancel;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.btnDetectClick(Sender: TObject);
const
  sc_timeid = 'pts_time:';

var
  AParamArray: TStringArray;
  i, x, sc: Integer;
  sl: TStringList = NIL;
  outfile: String;
begin
  if frmMain.MPV.Core.FileName.StartsWith('http') then
  begin
    ShowErrorMessageDialog(lngFeatureNotAvailableFromURL);
    Exit;
  end;

  FCancel := False;
  SetControlsEnabled(False);
  SetMainMenuBusy(True); // see procWorkspace
  // the detected times are ms: with "Frames" left selected from a previous
  // import they were read as frames (exported 2.669 s as 00:01:51:05)
  cboTimeCodeImport.ItemIndex := ListTimeCode;
  FSMPTE := False;
  FFromWave := False;
  try
    if GetDetectApp = daNative then
      DetectNative
    else if GetDetectApp = daFFmpeg then
    begin
      if Tools.FFmpeg_ParamsForShotChanges <> '' then
        AParamArray := Tools.FFmpeg_ParamsForShotChanges.Split(' ')
      else
        AParamArray := FFMPEG_SCParams.Split(' ');
      for i := 0 to High(AParamArray) do
        AParamArray[i] := StringsReplace(AParamArray[i], ['%input', '%value'], [frmMain.MPV.Core.FileName, StringReplace(FloatToStr(spnSensitivity.Value, FormatSettings), FormatSettings.DecimalSeparator, '.', [])], []);

      if not FileExists(GetExtractAppFile) then
      begin
        ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]))
      end
      else
      begin
        FTimeElapsed := 0;

        if ExecuteAppLoop(GetExtractAppFile, AParamArray, sl, @RunApp_CB) and (sl.Count > 0) then
        try
          //writeln(sl.Text);
          mmoTimes.Lines.BeginUpdate;
          mmoTimes.Clear;
          for i := 0 to sl.Count-1 do
          begin
            x := Pos(sc_timeid, sl[i]);
            if x > 0 then
            begin
              sc := Round(StrToSingle(Copy(sl[i], x+sc_timeid.Length, Pos(' ', sl[i], x+1)-x-sc_timeid.Length).Replace('.', FormatSettings.DecimalSeparator), 0, FormatSettings)*1000);
              if sc > 0 then
                mmoTimes.Lines.Add(MsToListTime(sc));
            end;
          end;
        finally
          mmoTimes.Lines.EndUpdate;
          if Assigned(sl) then sl.Free;
        end;
      end;
    end
    else // PySceneDetect
    begin
      outfile := ChangeFileExt(GetTempFileName, '.csv');
      if Tools.PySceneDetect_Params <> '' then
        AParamArray := Tools.PySceneDetect_Params.Split(' ')
      else
        AParamArray := SCENEDETECT_SCParams.Split(' ');
      for i := 0 to High(AParamArray) do
        AParamArray[i] := StringsReplace(AParamArray[i], ['%input', '%output', '%value'], [frmMain.MPV.Core.FileName, outfile, SceneDetectThreshold(spnSensitivity.Value)], []);

      if not FileExists(GetExtractAppFile(False)) then
      begin
        ShowErrorMessageDialog(Format(lngExtractAppError, [SCENEDETECT_EXE]))
      end
      else
      begin
        FTimeElapsed := 0;

        if not ExecuteApp(GetExtractAppFile(False), AParamArray, True, True, @RunAppTime_CB) then
          ShowErrorMessageDialog(Format(lngErrorExecuting, [GetExtractAppFile(False)]))
        else if FileExists(outfile) then
        begin
          sl := TStringList.Create;
          try
            sl.LoadFromFile(outfile);
            mmoTimes.Lines.BeginUpdate;
            mmoTimes.Clear;
            ParseSceneDetectCSV(sl, mmoTimes.Lines);
          finally
            mmoTimes.Lines.EndUpdate;
            sl.Free;
            sl := NIL;
            DeleteFile(outfile);
          end;
        end
        else if not FCancel then
          // it ran but wrote nothing: usually no video backend (pip install
          // scenedetect without opencv-python) or a video it can't open
          ShowErrorMessageDialog(Format(lngSceneDetectNoResults, [SCENEDETECT_EXE]));
      end;
    end;
  finally
    SetMainMenuBusy(False);
    SetControlsEnabled(True);
  end;
end;

// -----------------------------------------------------------------------------

// the sensitivity is FFmpeg's scene score (0.1..0.9, 0.4 by default, higher
// is less sensitive). Here: the minimum difference of a cut, how many times it
// must be over the frames around it, and the minimum difference of a dissolve.
// 0.4 = 6, 2 and 25, the defaults (the best F1 in the UW_MPVPlayer
// benchmark), 0.1 = 1.5, 1.25 and 6.25, 0.9 = 13.5, 3.25 and 56.25

procedure SensitivityToParams(const AValue: Double; out AMinScore, ARatio, AGradualMin: Double);
begin
  AMinScore   := AValue * 15;
  ARatio      := 1 + AValue * 2.5;
  AGradualMin := AMinScore * 25 / 6;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.FillNativeCuts;
var
  cuts: TIntegerDynArray;
  i: Integer;
begin
  cuts := FDetector.GetCutsMs;
  FFillingMemo := True;
  mmoTimes.Lines.BeginUpdate;
  try
    mmoTimes.Clear;
    for i := 0 to High(cuts) do
      if cuts[i] > 0 then
        mmoTimes.Lines.Add(MsToListTime(cuts[i]));
  finally
    mmoTimes.Lines.EndUpdate;
    FFillingMemo := False;
  end;
  mmoTimesChange(NIL);
end;

// -----------------------------------------------------------------------------

// after a native detection the cuts are decided again from its scores, at
// once, without reading the video again

procedure TfrmShotChanges.spnSensitivityChange(Sender: TObject);
var
  ms, r, g: Double;
begin
  if not Assigned(FDetector) or FDetector.IsRunning or not FDetector.HasScores then Exit;
  SensitivityToParams(spnSensitivity.Value, ms, r, g);
  FDetector.Gradual         := chkCrossfades.Checked;
  FDetector.GradualMinScore := g;
  if FDetector.Recalculate(ms, r) then
    FillNativeCuts;
end;

// -----------------------------------------------------------------------------

// cuts, dissolves and fades with a second libmpv in its own thread
// (UW_MPVPlayer), frame exact and without external apps. With the video
// cropped (auto-crop), only the cropped part is analysed: subtitles burnt
// into the black bars aren't changes

procedure TfrmShotChanges.DetectNative;
var
  t0: QWord;
  ms, r, g: Double;
begin
  FreeAndNil(FDetector);
  FDetector := TMPVSceneDetector.Create(frmMain.MPV.Core.MPVFileName);
  SensitivityToParams(spnSensitivity.Value, ms, r, g);
  FDetector.MinScore        := ms;
  FDetector.Ratio           := r;
  FDetector.Gradual         := chkCrossfades.Checked;
  FDetector.GradualMinScore := g;
  if not frmMain.MPV.Core.VideoCrop.IsEmpty then
    FDetector.Crop := frmMain.MPV.Core.VideoCrop;

  if not FDetector.Start(frmMain.MPV.Core.FileName) then
  begin
    FreeAndNil(FDetector);
    ShowErrorMessageDialog(Format(lngErrorExecuting, ['libmpv']));
    Exit;
  end;

  prbExtracting.Style    := pbstNormal;
  prbExtracting.Max      := 1000;
  prbExtracting.Position := 0;
  t0 := GetTickCount64;
  try
    while FDetector.IsRunning do
    begin
      prbExtracting.Position := Round(FDetector.GetProgress * 1000);
      // the time it has been detecting, not the position in the video
      lblIdle.Caption := Format(lngElapsedTime, [TimeToString(((GetTickCount64 - t0) div 1000) * 1000, 'mm:ss')]) +
        Format(' (%d%%)', [Round(FDetector.GetProgress * 100)]);
      Application.ProcessMessages;
      if FCancel then
        FDetector.Cancel;
      Sleep(30);
    end;
    // not FDetector.WaitFor: its results are already set (under its lock)
    // when it stops running, and the thread is waited for when the detector
    // is freed (closing the window, Remove all) or started again. Waiting
    // here too joined the thread twice and, in macOS, the second join could
    // wait for the thumbnail thread started by Apply (its thread id reused),
    // which was waiting for the main thread in Synchronize: a hang applying
    // the detected shot changes with the thumbnails shown (tester lists of
    // 18/12 and 26/12, UW_MPVPlayer has the same fix in TMPVSceneDetector)
  finally
    prbExtracting.Style := pbstMarquee;
  end;

  case FDetector.Status of
    sdsDone:
      FillNativeCuts; // keeps the detector: its scores for the sensitivity
    sdsError:
      begin
        ShowErrorMessageDialog(Format(lngErrorExecuting, ['libmpv']) + sLineBreak + FDetector.ErrorText);
        FreeAndNil(FDetector);
      end;
  else
    FreeAndNil(FDetector);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmShotChanges.RunApp_CB(Sender, Context: TObject; Status: TRunCommandEventCode; const Message: String);
begin
  lblIdle.Caption := Format(lngElapsedTime, [TimeToString(Trunc(FTimeElapsed)*1000, 'mm:ss')]);
  Sleep(100);
  FTimeElapsed += 0.1;

  if FCancel then
    TProcess(Sender).Terminate(-1);

  Application.ProcessMessages;
end;

// -----------------------------------------------------------------------------

function TfrmShotChanges.IsTimeCode(const ACode: Integer): Boolean;
begin
  Result := cboTimeCodeImport.ItemIndex = ACode;
end;

// -----------------------------------------------------------------------------

function TfrmShotChanges.IsTimeCodeOut(const ACode: Integer): Boolean;
begin
  Result := cboTimeCodeExport.ItemIndex = ACode;
end;

// -----------------------------------------------------------------------------

function TfrmShotChanges.DetectTimeCode(const ALine: String): Integer;
var
  s: String;
  v: Integer;
begin
  // the format of a time by its shape (-1 unknown). An integer can be ms or
  // frames: it keeps the selected one if it is one of them
  s := Trim(ALine);
  if (Length(s.Split(':')) = 4) or (Length(s.Split([':', ';'])) = 4) then
    Result := tcHHMMSSFF
  else if (Pos(':', s) > 0) and TimeInFormat(s, 'hh:mm:ss.zzz') then
    Result := tcHHMMSSZZZ
  else if IsInteger(s) then
  begin
    if IsTimeCode(tcFrames) then
      Result := tcFrames
    else
      Result := tcMilliseconds;
  end
  else if (Pos(':', s) = 0) and SecondsToMs(s, v) then
    Result := tcSeconds
  else
    Result := -1;
end;

// -----------------------------------------------------------------------------

function TfrmShotChanges.LineToMs(const ALine: String; out AMs: Integer): Boolean;
var
  s: String;
begin
  // the time in a line, in the selected format or the one it has (e.g. the
  // times of the timeline are always ms, an imported file can have another)
  s := Trim(ALine);
  AMs := 0;
  Result := True;
  case DetectTimeCode(s) of
    tcFrames       : AMs := FramesToTime(StrToIntDef(s, 0), ShotFPS);
    tcMilliseconds : AMs := StrToIntDef(s, 0);
    tcSeconds      : Result := SecondsToMs(s, AMs);
    tcHHMMSSZZZ    : AMs := StringToTime(s);
    tcHHMMSSFF     : AMs := SMPTEStringToMS(s, ShotFPS); // SMPTE (counting frames)
  else
    Result := False;
  end;
  Result := Result and (AMs >= 0);
end;

// -----------------------------------------------------------------------------

// a row per shot, with its start, end and duration as SMPTE timecode, seconds
// and frames (an editing app or a spreadsheet takes the ones it needs, and
// all of them are read back by the import). The last shot ends at the end of
// the media, if it's loaded
procedure TfrmShotChanges.SaveShotChangesCSV(const AFileName: String);
var
  sl: TStringList;
  Cuts: TIntegerDynArray;
  i, x, a, b: Integer;

  function Cols(const AMs: Integer): String;
  begin
    Result := MSToHHMMSSFFTime(AMs, ShotFPS) + ',' + MsToSeconds(AMs) + ',' + IntToStr(TimeToFrames(AMs, ShotFPS));
  end;

begin
  Cuts := NIL;
  x := 0;
  for i := 0 to mmoTimes.Lines.Count-1 do
    if LineToMs(mmoTimes.Lines[i], a) and (a > x) then
    begin
      SetLength(Cuts, Length(Cuts)+1);
      Cuts[High(Cuts)] := a;
      x := a;
    end;

  sl := TStringList.Create;
  try
    sl.Add('Shot,Start Timecode,Start Time (seconds),Start Frame,' +
      'End Timecode,End Time (seconds),End Frame,' +
      'Duration (timecode),Duration (seconds),Duration (frames)');
    for i := 0 to Length(Cuts) do
    begin
      if i = 0 then a := 0 else a := Cuts[i-1];
      if i < Length(Cuts) then
        b := Cuts[i]
      else if frmMain.MPV.Core.IsMediaLoaded and (frmMain.MPV.Core.GetMediaLenInMs > a) then
        b := frmMain.MPV.Core.GetMediaLenInMs
      else
        b := -1;

      if b >= 0 then
        sl.Add(IntToStr(i+1) + ',' + Cols(a) + ',' + Cols(b) + ',' + Cols(b - a))
      else
        sl.Add(IntToStr(i+1) + ',' + Cols(a) + ',,,,,,');
    end;
    sl.SaveToFile(AFileName);
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

function TfrmShotChanges.FillDialogFilter(const AAllSupportedFiles: Boolean): String;

  function GetLocalizeStr(const AID: Integer): String;
  begin
    case AID of
      0: Result := lngscEDL;
      1: Result := lngscShotChangesFile;
      2: Result := lngscXML;
    end;
  end;

var
  i, x: Integer;
  s: String;
begin
  Result := '';
  s := '';

  for i := 0 to High(ShotChangeFilterOrder) do
  begin
    x := ShotChangeFilterOrder[i];
    Result := Result + GetLocalizeStr(x) + ' (*' + TShotChangeExts[x] + ')|*' + TShotChangeExts[x] + '|';
    s := s + '*' + TShotChangeExts[x] + ';';
  end;
  // CSV only here: it isn't loaded with the video as the others
  Result := Result + lngscCSV + ' (*.csv)|*.csv|';
  s := s + '*.csv;';

  if AAllSupportedFiles then
  begin
    System.Delete(s, Length(s), 1);
    Result := lngAllSupportedFiles + ' (' + s + ')|' + s + '|' + Result;
  end;
end;

// -----------------------------------------------------------------------------

end.

