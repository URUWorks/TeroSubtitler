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

unit formStreamExtractor;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, LCLIntf,
  LCLType, laz.VirtualTrees, LCLTranslator, ComCtrls, procLocalize, FGL,
  StrUtils;

type

  { TStreamInfo }

  PStreamInfo = ^TStreamInfo;
  TStreamInfo = record
    Checked: Boolean;
    Id: Integer;
    Kind: String;
    Language: String;
    Codec: String;
    Output: String;
    Convert: Boolean;
  end;

  TStreamInfoList = specialize TFPGList<PStreamInfo>;

  { TfrmStreamExtractor }

  TfrmStreamExtractor = class(TForm)
    btnExtract: TButton;
    btnOpen: TButton;
    btnClose: TButton;
    btnFolder: TButton;
    btnFile: TButton;
    edtFolder: TEdit;
    edtFile: TEdit;
    lblState: TLabel;
    lblFolder: TLabel;
    lblFile: TLabel;
    prbProgress: TProgressBar;
    VST: TLazVirtualStringTree;
    procedure btnCloseClick(Sender: TObject);
    procedure btnExtractClick(Sender: TObject);
    procedure btnFileClick(Sender: TObject);
    procedure btnFolderClick(Sender: TObject);
    procedure btnOpenClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure VSTAdvancedHeaderDraw(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
    procedure VSTChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure VSTFocusChanged(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex);
    procedure VSTDrawText(Sender: TBaseVirtualTree; TargetCanvas: TCanvas;
      Node: PVirtualNode; Column: TColumnIndex; const CellText: String;
      const CellRect: TRect; var DefaultDraw: Boolean);
    procedure VSTGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure VSTHeaderDrawQueryElements(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
    procedure VSTInitNode(Sender: TBaseVirtualTree; ParentNode,
      Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
    procedure VSTResize(Sender: TObject);
  private
    FList: TStreamInfoList;
    FVideoFPS: Double; // of the first video stream, 0 if unknown
    function GetStreamToOpen: Integer;
    function GetProgressStreamId: Integer;
    procedure AllowToExtract;
    procedure SetStateText(const AText: String);
    procedure SetControlsEnabled(const AValue: Boolean);
    procedure FreeStreamList;
    procedure ScanFile(const AFileName: String);
    procedure OpenFolderClick(Sender: TObject);
  public
    InitialFile: String; // scanned when the window is shown (File > Import > From video)
  end;

var
  frmStreamExtractor: TfrmStreamExtractor;
  CancelProcess: Boolean;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procWorkspace, procVST, procColorTheme, FileUtil, procDialogs,
  UWSubtitleAPI.Formats, UWSystem.Process, UWSystem.SysUtils,
  UWSystem.TimeUtils, procImportFromVideo;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmStreamExtractor }

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.FormCreate(Sender: TObject);
begin
  VSTAddColumn(VST, lngseID, 50, taRightJustify);
  VSTAddColumn(VST, lngseKind, 100);
  VSTAddColumn(VST, lngseLanguage, 100);
  VSTAddColumn(VST, lngseCodec, 100);
  VSTAddColumn(VST, lngseOutput, 100);

  FList := TStreamInfoList.Create;
  CancelProcess := False;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.FormClose(Sender: TObject;
  var CloseAction: TCloseAction);
begin
  FreeStreamList;
  FreeAndNil(FList);
  CloseAction := caFree;
  frmStreamExtractor := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.FormShow(Sender: TObject);
begin
  CheckColorTheme(Self);
  VSTResize(NIL);

  // the video open in Tero
  if (InitialFile <> '') and FileExists(InitialFile) then
  begin
    edtFile.Text := InitialFile;
    InitialFile := '';
    Application.ProcessMessages;
    ScanFile(edtFile.Text);
    AllowToExtract;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTAdvancedHeaderDraw(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
begin
  if (hpeBackground in Elements) then
  begin
    PaintInfo.TargetCanvas.Brush.Color := ColorThemeInstance.Colors.Window;

    if Assigned(PaintInfo.Column) then
      DrawFrameControl(PaintInfo.TargetCanvas.Handle, PaintInfo.PaintRectangle, DFC_BUTTON, DFCS_FLAT or DFCS_ADJUSTRECT);

    PaintInfo.TargetCanvas.FillRect(PaintInfo.PaintRectangle);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTChecked(Sender: TBaseVirtualTree;
  Node: PVirtualNode);
begin
  if Assigned(Node) and (FList.Count > 0) then
    FList[Node^.Index]^.Checked := Node^.CheckState = csCheckedNormal;

  AllowToExtract;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTFocusChanged(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex);
begin
  AllowToExtract;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTHeaderDrawQueryElements(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
begin
  if ColorThemeInstance.GetRealColorMode = cmDark then
    Elements := [hpeBackground];
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTInitNode(Sender: TBaseVirtualTree; ParentNode,
  Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
begin
  if FList[Node^.Index]^.Output <> '' then
  begin
    Node^.CheckType  := ctTriStateCheckBox;
    Node^.CheckState := csUncheckedNormal;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTDrawText(Sender: TBaseVirtualTree;
  TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  const CellText: String; const CellRect: TRect; var DefaultDraw: Boolean);
begin
  DefaultDraw := True;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTGetText(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType;
  var CellText: String);
begin
  if FList.Count > 0 then
  begin
    case Column of
      0: CellText := IntToStr(FList[Node^.Index]^.Id);
      1: CellText := FList[Node^.Index]^.Kind;
      2: CellText := FList[Node^.Index]^.Language;
      3: CellText := FList[Node^.Index]^.Codec;
      4: CellText := FList[Node^.Index]^.Output;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.VSTResize(Sender: TObject);
var
  c, wCols: Integer;
begin
  wCols := (VST.Width - VST.Header.Columns[0].Width - GetSystemMetrics(SM_CXVSCROLL)) div (VST.Header.Columns.Count-1);
  for c := 1 to VST.Header.Columns.Count-1 do
    VST.Header.Columns[c].Width := wCols;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.btnFileClick(Sender: TObject);
begin
  edtFile.Text := GetFileFromOpenDialog(edtFile.Text);
  ScanFile(edtFile.Text);
  AllowToExtract;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.btnFolderClick(Sender: TObject);
begin
  with TSelectDirectoryDialog.Create(Self) do
  try
    Options := Options + [ofOldStyleDialog, ofCreatePrompt];

    if Execute then
      edtFolder.Text := FileName;

    AllowToExtract;
  finally
    Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.btnCloseClick(Sender: TObject);
begin
  if (FList.Count = 0) or VST.Enabled then
    Close
  else
    CancelProcess := True;
end;

// -----------------------------------------------------------------------------

procedure ThreadProcessCB(Output: String; var Cancel: Boolean);
var
  sl : TStringList;
  i, x : Integer;
  s : String;
begin
  Cancel := CancelProcess;
  //writeln(output);
  Application.ProcessMessages;
  // process output received
  sl := TStringList.Create;
  try
    sl.Text := Output;

    for i := 0 to sl.Count-1 do
    begin
      // Progress
      x := Pos('time=', sl[i]);
      if x > 0 then
      begin
        s := Copy(sl[i], x+5, Pos(' ', sl[i], x)-x-5).Trim;
        if s.StartsWith('-') then
          x := 0
        else
          x := StringToTime(s);

        //writeln(s);
        //writeln(x);
        frmStreamExtractor.prbProgress.Position := x;
      end;
    end;
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.btnExtractClick(Sender: TObject);
var
  i, x : Integer;
  AParamArray : TStringArray;
  s : String;
  r : Boolean;
  Done, Failed : Integer;
begin
  if (edtFile.Text = '') or (edtFolder.Text = '') or
    not FileExists(edtFile.Text) or (not DirectoryExists(edtFolder.Text) and not CreateDir(edtFolder.Text)) then
    Exit
  else if not FileExists(Tools.FFmpeg) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  if (FList.Count > 0) then
  begin
    SetControlsEnabled(False);
    Done   := 0;
    Failed := 0;
    CancelProcess := False;
    try
      for i := 0 to FList.Count-1 do
        if FList[i]^.Checked and not CancelProcess then
        begin
          r := False;
          s := Format('%s_%d_%s.%s', [ChangeFileExt(ExtractFileName(edtFile.Text), ''), FList[i]^.Id, FList[i]^.Kind, FList[i]^.Output]);
          s := ConcatPaths([edtFolder.Text, s]);

          if SameText(FList[i]^.Kind, 'subtitle') and
            (VideoSubtitleKind(FList[i]^.Codec) in VideoSubtitleVobSubKinds) then
          begin
            // DVD/DVB: ffmpeg can't convert them to text nor write the .idx,
            // the same .sub + .idx as Open in Tero (procImportFromVideo)
            CancelProcess := False;
            r := ExecuteAppEx(Tools.FFmpeg, VideoSubtitleExtractParams(edtFile.Text,
              FList[i]^.Id, VideoSubtitleKind(FList[i]^.Codec), s, GetProgressStreamId), NIL, @ThreadProcessCB);
            if CancelProcess then
            begin
              DeleteVideoSubtitleTempFiles(s);
              r := False;
              Break;
            end;
            r := r and PrepareVobSubIdx(s);
            if r then Inc(Done) else Inc(Failed);
            Continue;
          end;

          if FList[i]^.Convert then
            AParamArray := StringReplace(FFMPEG_ExtractStream, '-c copy ', '', []).Split(' ')
          else
            AParamArray := FFMPEG_ExtractStream.Split(' ');

          for x := 0 to High(AParamArray) do
            AParamArray[x] := StringsReplace(AParamArray[x],
              ['%input', '%output', '%trackid'],
              [edtFile.Text, s, IntToStr(FList[i]^.Id)], []);

          r := ExecuteAppEx(Tools.FFmpeg, AParamArray, NIL, @ThreadProcessCB) and
            FileExists(s) and (FileSize(s) > 0);
          if r then Inc(Done) else Inc(Failed);
        end;

      // every track checked is written to the output folder; before, only the
      // result of the last one was looked at
      if CancelProcess then
        // nothing to say
      else if Failed > 0 then
        ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(Tools.FFmpeg)]))
      else if Done > 0 then
        ShowMessageDialog(lngOperationCompleted, '', lngOpenContainingFolder, @OpenFolderClick);

    finally
      SetControlsEnabled(True);
      AllowToExtract;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.AllowToExtract;

  function HasChecked: Boolean;
  var
    i: Integer;
  begin
    Result := False;
    for i := 0 to FList.Count-1 do
      if FList[i]^.Checked then Exit(True);
  end;

begin
  // the tracks checked are the ones extracted: none, nothing to do
  btnExtract.Enabled := FileExists(edtFile.Text) and DirectoryExists(edtFolder.Text) and HasChecked;
  btnOpen.Enabled := FileExists(edtFile.Text) and (GetStreamToOpen >= 0);
end;

// -----------------------------------------------------------------------------

// the subtitle stream to open in Tero: the selected one or, if it isn't a
// subtitle, the only subtitle checked. -1 if there is none
function TfrmStreamExtractor.GetStreamToOpen: Integer;

  function CanOpen(const AIndex: Integer): Boolean;
  begin
    Result := SameText(FList[AIndex]^.Kind, 'subtitle') and
      (VideoSubtitleKind(FList[AIndex]^.Codec) <> vskUnsupported);
  end;

var
  i: Integer;
begin
  Result := -1;
  if FList.Count = 0 then Exit;

  if Assigned(VST.FocusedNode) and (VST.FocusedNode^.Index < Cardinal(FList.Count)) and
    CanOpen(VST.FocusedNode^.Index) then
    Exit(VST.FocusedNode^.Index);

  for i := 0 to FList.Count-1 do
    if FList[i]^.Checked and CanOpen(i) then
    begin
      if Result >= 0 then Exit(-1); // more than one
      Result := i;
    end;
end;

// -----------------------------------------------------------------------------

// a video (or audio) stream for the progress of a subtitle extraction, -1 if
// there is none (see VideoSubtitleExtractParams)
function TfrmStreamExtractor.GetProgressStreamId: Integer;
var
  x: Integer;
begin
  Result := -1;
  for x := 0 to FList.Count-1 do
    if SameText(FList[x]^.Kind, 'video') or ((Result < 0) and SameText(FList[x]^.Kind, 'audio')) then
    begin
      Result := FList[x]^.Id;
      if SameText(FList[x]^.Kind, 'video') then Break;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.btnOpenClick(Sender: TObject);
var
  i, p : Integer;
  Kind : TVideoSubtitleKind;
  OutFile : String;
begin
  i := GetStreamToOpen;
  if (i < 0) or not FileExists(edtFile.Text) then Exit;

  if not FileExists(Tools.FFmpeg) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  Kind    := VideoSubtitleKind(FList[i]^.Codec);
  OutFile := VideoSubtitleTempFile(edtFile.Text, Kind);

  p := GetProgressStreamId;

  CancelProcess := False;
  SetControlsEnabled(False);
  try
    ExecuteAppEx(Tools.FFmpeg, VideoSubtitleExtractParams(edtFile.Text, FList[i]^.Id, Kind, OutFile, p), NIL, @ThreadProcessCB);
  finally
    SetControlsEnabled(True);
    AllowToExtract;
  end;

  if CancelProcess then
  begin
    DeleteVideoSubtitleTempFiles(OutFile);
    Exit;
  end
  else if ((Kind in VideoSubtitleVobSubKinds) and not PrepareVobSubIdx(OutFile)) or
    not FileExists(OutFile) or (FileSize(OutFile) = 0) then
  begin
    DeleteVideoSubtitleTempFiles(OutFile);
    ShowErrorMessageDialog(Format(lngErrorExecuting, [ExtractFileName(Tools.FFmpeg)]));
    Exit;
  end;

  // it's opened when this (modal) window is closed, see ShowStreamExtractor
  SetPendingVideoSubtitle(edtFile.Text, OutFile, Kind, FList[i]^.Language, FVideoFPS);
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.SetStateText(const AText: String);
begin
  lblState.Caption := AText;
  Application.ProcessMessages;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.SetControlsEnabled(const AValue: Boolean);
begin
  edtFile.Enabled    := AValue;
  btnFile.Enabled    := AValue;
  edtFolder.Enabled  := AValue;
  btnFolder.Enabled  := AValue;
  VST.Enabled        := AValue;
  btnExtract.Enabled := AValue;
  btnOpen.Enabled    := AValue;

  prbProgress.Visible := not AValue;

  if AValue then
  begin
    btnClose.Caption := lngbtnClose;
    btnClose.Tag := 0;
  end
  else
  begin
    btnClose.Caption := lngbtnCancel;
    btnClose.Tag := 1;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.FreeStreamList;
var
  i: Integer;
begin
  for i := 0 to FList.Count-1 do
    Dispose(PStreamInfo(FList[i]));

  FList.Clear;
end;

procedure TfrmStreamExtractor.ScanFile(const AFileName: String);
var
  i, x, n : Integer;
  AParamArray : TStringArray;
  Output : TStringList = NIL;
  s : String;
  Info : PStreamInfo;
begin
  if AFileName.IsEmpty then Exit;

  if not FileExists(Tools.FFmpeg) then
  begin
    ShowErrorMessageDialog(Format(lngExtractAppError, [FFMPEG_EXE]));
    Exit;
  end;

  SetStateText(lngseAnalyzingFile);
  VST.RootNodeCount := 0;
  FreeStreamList;
  FVideoFPS := 0;

  AParamArray := FFMPEG_Info.Split(' ');
  for i := 0 to High(AParamArray) do
    AParamArray[i] := StringReplace(AParamArray[i], '%input', AFileName, []);

  ExecuteAppLoop(Tools.FFmpeg, AParamArray, Output);
  //writeln(output.Text);

  try
    prbProgress.Max := 0;
    s := '';
    for i := 0 to Output.Count-1 do
    begin
      Output[i] := Trim(Output[i]);

      if Output[i].StartsWith('Duration: ') and s.IsEmpty then
        s := Trim(Copy(Output[i], 11, Pos(',', Output[i])-11))
      else if Output[i].StartsWith('Stream #') then
      begin
        AParamArray := Trim(Output[i]).Split(' ');
        if Length(AParamArray) >= 4 then
        begin
          New(Info);
          Info^.Checked := False;
          Info^.Convert := False;

          if Pos('[', AParamArray[1]) > 0 then
            Info^.Id := StrToIntDef(Copy(AParamArray[1], Pos(':', AParamArray[1])+1, Pos('[', AParamArray[1])-Pos(':', AParamArray[1])-1), -1)
          else if Pos('(', AParamArray[1]) > 0 then
            Info^.Id := StrToIntDef(Copy(AParamArray[1], Pos(':', AParamArray[1])+1, Pos('(', AParamArray[1])-Pos(':', AParamArray[1])-1), -1)
          else
            Info^.Id := StrToIntDef(Copy(AParamArray[1], Pos(':', AParamArray[1])+1, Length(AParamArray[1])-Pos(':', AParamArray[1])-1), -1);

          Info^.Kind     := Copy(AParamArray[2], 1, Pos(':', AParamArray[2])-1);
          Info^.Codec    := iff(AParamArray[3].EndsWith(','), Copy(AParamArray[3], 1, Length(AParamArray[3])-1), AParamArray[3]);
          Info^.Language := Copy(AParamArray[1], Pos('(', AParamArray[1])+1, Pos(')', AParamArray[1])-Pos('(', AParamArray[1])-1);

          if Info^.Kind.ToLower = 'video' then
          begin
            // ..., 1920x1080, 23.98 fps, 23.98 tbr, 1k tbn
            if FVideoFPS = 0 then
            begin
              x := Pos(' fps,', Output[i]);
              if x > 0 then
              begin
                n := x;
                while (n > 1) and (Output[i][n-1] in ['0'..'9', '.']) do Dec(n);
                FVideoFPS := StrToFloatDef(Copy(Output[i], n, x-n), 0, DefaultFormatSettings);
              end;
            end;

            if Info^.Codec.Contains('mpeg1') then
              Info^.Output := 'mpg'
            else if Info^.Codec.Contains('prores') then
              Info^.Output := 'mov'
            else if Info^.Codec.Contains('vp9') then
              Info^.Output := 'webm'
            else
              Info^.Output := 'mp4';
          end
          else if Info^.Kind.ToLower = 'audio' then
          begin
            if Info^.Codec.Contains('eac3') then
              Info^.Output := 'eac3'
            else if Info^.Codec.Contains('ac3') then
              Info^.Output := 'ac3'
            else if Info^.Codec.Contains('dts') then
              Info^.Output := 'dts'
            else if Info^.Codec.Contains('truehd') then
              Info^.Output := 'thd'
            else if Info^.Codec.Contains('flac') then
              Info^.Output := 'flac'
            else if Info^.Codec.Contains('alac') then
              Info^.Output := 'm4a'
            else if Info^.Codec.Contains('opus') then
              Info^.Output := 'opus'
            else if Info^.Codec.Contains('vorbis') then
              Info^.Output := 'ogg'
            else if Info^.Codec.Contains('mp3') then
              Info^.Output := 'mp3'
            else if Info^.Codec.Contains('mp2') then
              Info^.Output := 'mp2'
            else if Info^.Codec.Contains('pcm') then
              Info^.Output := 'wav'
            else
              Info^.Output := 'aac';
          end
          else if Info^.Kind.ToLower = 'subtitle' then
          begin
            if Info^.Codec.Contains('pgs') then
              Info^.Output := 'sup'
            else if Info^.Codec.Contains('ass') or Info^.Codec.Contains('ssa') then
              Info^.Output := 'ass'
            else if Info^.Codec.Contains('vtt') then
              Info^.Output := 'vtt'
            else if Info^.Codec.Contains('subrip') then
              Info^.Output := 'srt'
            else if Info^.Codec.Contains('dvd_subtitle') then
              Info^.Output := 'sub' // + .idx, see btnExtractClick
            else if Info^.Codec.Contains('dvb_subtitle') then
              Info^.Output := 'sub' // DVB converted to DVD, + .idx
            else if Info^.Codec.Contains('dvb') then
              Info^.Output := 'sub'
            else
            begin
              Info^.Output := 'srt';
              Info^.Convert := True;
            end;
          end
          else
            Info^.Output := '';

          FList.Add(Info);
        end;
      end;
    end;
    if not s.IsEmpty then
      prbProgress.Max := StringToTime(s);
  finally
    Output.Free;
    VST.RootNodeCount := FList.Count;
    SetStateText('');
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmStreamExtractor.OpenFolderClick(Sender: TObject);
begin
  OpenDocument(edtFolder.Text);
end;

// -----------------------------------------------------------------------------

end.

