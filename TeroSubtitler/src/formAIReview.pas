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
 *  Copyright (C) 2023-2027 URUWorks, uruworks@gmail.com.
 *}

unit formAIReview;

// Review with AI: a language model fixes the spelling, the grammar and the
// punctuation of the entries (the same servers as the translation with AI,
// and their settings). Nothing changes until "Apply": each change is listed
// with the text before and after, the words that change marked, and it can
// be unchecked or edited

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  ComCtrls, Menus, LCLIntf, LCLType, laz.VirtualTrees, UWLayout,
  UWRadioButton, UWSubtitleAPI, LCLTranslator, procLocalize, Math;

type

  { TAIReviewItem }

  TAIReviewItem = record
    Index  : Integer; // of the entry
    Before : String;
    After  : String;
    Apply  : Boolean;
  end;

  { TfrmAIReview }

  TfrmAIReview = class(TForm)
    btnApply: TButton;
    btnClose: TButton;
    btnReview: TButton;
    cboEngine: TComboBox;
    cboInput: TComboBox;
    cboLanguage: TComboBox;
    edtAPIKey: TEdit;
    edtModel: TEdit;
    edtServer: TEdit;
    lblAfter: TLabel;
    lblAPIKey: TLabel;
    lblBefore: TLabel;
    lblEngine: TLabel;
    lblInput: TLabel;
    lblLanguage: TLabel;
    lblModel: TLabel;
    lblScope: TLabel;
    lblServer: TLabel;
    lblSummary: TLabel;
    lyoBottom: TUWLayout;
    lyoDetail: TUWLayout;
    lyoTop: TUWLayout;
    mmoAfter: TMemo;
    mmoBefore: TMemo;
    mnuDeSelectAll: TMenuItem;
    mnuInvertSelection: TMenuItem;
    mnuSelectAll: TMenuItem;
    PopupMenuSelect: TPopupMenu;
    prbReview: TProgressBar;
    rbnAllTheSubtitles: TUWRadioButton;
    rbnFromTheSelectedSubtitle: TUWRadioButton;
    rbnOnlySelectedSubtitles: TUWRadioButton;
    Splitter1: TSplitter;
    VST: TLazVirtualStringTree;
    procedure btnApplyClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure btnReviewClick(Sender: TObject);
    procedure cboEngineSelect(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure lyoDetailResize(Sender: TObject);
    procedure mmoAfterChange(Sender: TObject);
    procedure mnuDeSelectAllClick(Sender: TObject);
    procedure mnuInvertSelectionClick(Sender: TObject);
    procedure mnuSelectAllClick(Sender: TObject);
    procedure VSTAdvancedHeaderDraw(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
    procedure VSTChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure VSTDrawText(Sender: TBaseVirtualTree; TargetCanvas: TCanvas;
      Node: PVirtualNode; Column: TColumnIndex; const CellText: String;
      const CellRect: TRect; var DefaultDraw: Boolean);
    procedure VSTFocusChanged(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex);
    procedure VSTGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure VSTHeaderDrawQueryElements(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
    procedure VSTInitNode(Sender: TBaseVirtualTree; ParentNode,
      Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
    procedure VSTResize(Sender: TObject);
  private
    FItems: array of TAIReviewItem;
    FEngine: Integer;    // the one shown, to keep its server and model
    FReviewing: Boolean;
    FCancel: Boolean;
    FReviewed: Integer;  // entries the model answered
    FFailed: Integer;    // entries without answer
    FChecking: Boolean;
    FShowingDetail: Boolean;
    function SourceMode: TSubtitleMode;
    procedure SaveAISettings;
    procedure EnableControls(const AValue: Boolean);
    procedure UpdateSummary;
    procedure ShowDetail;
    procedure SetChecks(const AMode: Integer); // 0 all, 1 none, 2 invert
    procedure Review(const ASelLoop: Integer);
  public

  end;

var
  frmAIReview: TfrmAIReview;

// -----------------------------------------------------------------------------

implementation

uses
  procTypes, procVST, procWorkspace, procColorTheme, procSubtitle, procUndo,
  procConfig, procDialogs, procTranslateAI, procTextDiff, UWSystem.StrUtils,
  UWTranslateAPI.Google, formMain;

const
  // the items of cboEngine: the engines of the translation (Tools.TranslateEngine)
  // without Google, that can't review
  engOpenAI = 0;
  engOllama = 1;
  // 2: another server, its fields as written

  colIndex  = 0;
  colBefore = 1;
  colAfter  = 2;

var
  ReviewIndexes: array of Integer; // the entries of the scope, in order

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmAIReview }

// -----------------------------------------------------------------------------

procedure TfrmAIReview.FormCreate(Sender: TObject);
begin
  FillComboWithGoogleLanguages(cboLanguage);
  cboLanguage.Items[0] := lngDetect;
  cboLanguage.ItemIndex := 0;

  cboInput.Items.Add(lngasText);
  cboInput.Items.Add(lngasTranslation);
  cboInput.ItemIndex := 0;
  cboInput.Enabled := Workspace.TranslatorMode;

  cboEngine.Items.Add('OpenAI');
  cboEngine.Items.Add(lngTranslateEngineOllama);
  cboEngine.Items.Add(lngTranslateEngineOther);
  // the same settings as the translation with AI: 1 OpenAI, 2 Ollama, 3 other
  if (Tools.TranslateEngine >= 1) and (Tools.TranslateEngine <= 3) then
    cboEngine.ItemIndex := Tools.TranslateEngine-1
  else
    cboEngine.ItemIndex := engOpenAI;
  FEngine := cboEngine.ItemIndex;
  edtServer.Text := Tools.AITranslateURL;
  edtModel.Text  := Tools.AITranslateModel;
  edtAPIKey.Text := Tools.AITranslateKey;
  cboEngineSelect(NIL);

  if (frmMain.VST.SelectedCount = 1) then
    rbnFromTheSelectedSubtitle.Checked := True
  else if (frmMain.VST.SelectedCount > 1) then
    rbnOnlySelectedSubtitles.Checked := True
  else
    rbnAllTheSubtitles.Checked := True;

  // select several changes (Shift/Cmd) and check or uncheck them at once
  VST.TreeOptions.SelectionOptions := VST.TreeOptions.SelectionOptions + [toMultiSelect];
  VSTAddColumn(VST, lngfsIndex, 70);
  VSTAddColumn(VST, lngairBefore, 50, taLeftJustify);
  VSTAddColumn(VST, lngairAfter, 50, taLeftJustify);
  VST.RootNodeCount := 0;

  SetLength(FItems, 0);
  FReviewing := False;
  FCancel := False;
  FReviewed := 0;
  FFailed := 0;
  btnApply.Enabled := False;
  mmoAfter.Enabled := False;
  lblSummary.Caption := '';

  {$IFNDEF WINDOWS}
  PrepareCustomControls(Self);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  SaveFormSettings(Self, Format('%d,%d', [cboLanguage.ItemIndex, lyoDetail.Height]));
  SetLength(FItems, 0);
  CloseAction := caFree;
  frmAIReview := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.FormShow(Sender: TObject);
var
  s: String;
  AParamArray: TStringArray;
  x: Integer;
begin
  CheckColorTheme(Self);
  s := LoadFormSettings(Self);
  if not s.IsEmpty then
  begin
    AParamArray := s.Split(',');
    if Length(AParamArray) = 2 then
    begin
      x := StrToIntDef(AParamArray[0], 0);
      if (x >= 0) and (x < cboLanguage.Items.Count) then cboLanguage.ItemIndex := x;
      x := StrToIntDef(AParamArray[1], 0);
      if x > 50 then lyoDetail.Height := x;
    end;
  end;
  lyoDetailResize(NIL);
end;

// -----------------------------------------------------------------------------

function TfrmAIReview.SourceMode: TSubtitleMode;
begin
  if cboInput.ItemIndex = 1 then
    Result := smTranslation
  else
    Result := smText;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.SaveAISettings;
begin
  Tools.TranslateEngine  := cboEngine.ItemIndex+1;
  Tools.AITranslateURL   := Trim(edtServer.Text);
  Tools.AITranslateModel := Trim(edtModel.Text);
  Tools.AITranslateKey   := Trim(edtAPIKey.Text);
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.cboEngineSelect(Sender: TObject);
begin
  // the defaults of the server chosen, when the fields are of the other one
  // (or empty). Other: what was written stays
  case cboEngine.ItemIndex of
    engOpenAI:
      begin
        if (edtServer.Text = '') or (edtServer.Text = AIDefaultOllamaURL) then
          edtServer.Text := AIDefaultOpenAIURL;
        if (edtModel.Text = '') or ((FEngine = engOllama) and (edtModel.Text = AIDefaultOllamaModel)) then
          edtModel.Text := AIDefaultOpenAIModel;
      end;
    engOllama:
      begin
        if (edtServer.Text = '') or (edtServer.Text = AIDefaultOpenAIURL) then
          edtServer.Text := AIDefaultOllamaURL;
        if (edtModel.Text = '') or ((FEngine = engOpenAI) and (edtModel.Text = AIDefaultOpenAIModel)) then
          edtModel.Text := AIDefaultOllamaModel;
      end;
  end;
  FEngine := cboEngine.ItemIndex;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.btnCloseClick(Sender: TObject);
begin
  if FReviewing then
    FCancel := True
  else
    Close;
end;

// -----------------------------------------------------------------------------

// the text to compare: the same line breaks, without spaces at the ends
function SameLines(const S: String): String;
begin
  Result := StringReplace(S, #13#10, #10, [rfReplaceAll]);
  Result := Trim(StringReplace(Result, #13, #10, [rfReplaceAll]));
end;

// -----------------------------------------------------------------------------

procedure CollectReviewEntry(const Item: PUWSubtitleItem; const Index: Integer);
var
  s: String;
begin
  if frmAIReview.cboInput.ItemIndex = 1 then
    s := Item^.Translation
  else
    s := Item^.Text;
  if Trim(s) = '' then Exit;
  SetLength(ReviewIndexes, Length(ReviewIndexes)+1);
  ReviewIndexes[High(ReviewIndexes)] := Index;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.btnReviewClick(Sender: TObject);
var
  SelLoop: TVSTDoLoopSelection;
begin
  if Trim(edtModel.Text) = '' then
  begin
    ShowErrorMessageDialog(lngAITranslationNoModel);
    Exit;
  end;
  SaveAISettings;

  if rbnAllTheSubtitles.Checked then
    SelLoop := dlAll
  else if rbnFromTheSelectedSubtitle.Checked then
    SelLoop := dlCurrentToLast
  else
    SelLoop := dlSelected;

  FCancel := False;
  FReviewing := True;
  EnableControls(False);
  try
    Review(Integer(SelLoop));
  finally
    FReviewing := False;
    EnableControls(True);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.Review(const ASelLoop: Integer);
var
  ASettings: TAITranslateSettings;
  Job: IAITranslateJob;
  Texts, Res: TStringArray;
  i, b, n, Answered, l: Integer;
  AError, s: String;
begin
  // a new review: the changes listed before are dropped
  VST.RootNodeCount := 0;
  SetLength(FItems, 0);
  FReviewed := 0;
  FFailed := 0;
  ShowDetail;

  SetLength(ReviewIndexes, 0);
  VSTDoLoop(frmMain.VST, @CollectReviewEntry, TVSTDoLoopSelection(ASelLoop), False, False);
  if Length(ReviewIndexes) = 0 then
  begin
    UpdateSummary;
    Exit;
  end;

  ASettings.URL    := Trim(edtServer.Text);
  ASettings.Model  := Trim(edtModel.Text);
  ASettings.APIKey := Trim(edtAPIKey.Text);
  ASettings.MaxCPL := 0;
  ASettings.Target := '';
  if cboLanguage.ItemIndex <= 0 then
    ASettings.Source := ''
  else
    ASettings.Source := GoogleCultureInfo[cboLanguage.ItemIndex].DisplayName;

  AError := '';
  Answered := 0;
  prbReview.Max := Length(ReviewIndexes);
  prbReview.Position := 0;
  prbReview.Visible := True;
  b := 0;
  while (b <= High(ReviewIndexes)) and not FCancel do
  begin
    n := Min(AIBatchSize, Length(ReviewIndexes) - b);
    SetLength(Texts, n);
    for i := 0 to n-1 do
      if SourceMode = smTranslation then
        Texts[i] := Subtitles.Translation[ReviewIndexes[b+i]]
      else
        Texts[i] := Subtitles.Text[ReviewIndexes[b+i]];

    Job := AIReviewStart(ASettings, Texts);
    while not Job.Done do
    begin
      Application.ProcessMessages;
      if FCancel then
      begin
        Job.Cancel; // it ends on its own, its answer is not used
        Break;
      end;
      Sleep(20);
    end;
    if FCancel then Break;

    Res := Job.Results;
    for i := 0 to n-1 do
      if (i < Length(Res)) and (Res[i] <> '') then
      begin
        Inc(Answered);
        // the answer comes trimmed and with the line breaks of the system:
        // only a real change is listed
        s := Res[i];
        if SameLines(s) <> SameLines(Texts[i]) then
        begin
          l := Length(FItems);
          SetLength(FItems, l+1);
          FItems[l].Index  := ReviewIndexes[b+i];
          FItems[l].Before := Texts[i];
          FItems[l].After  := s;
          FItems[l].Apply  := True;
        end;
      end
      else
        Inc(FFailed);
    if (Job.Error <> '') and (AError = '') then AError := Job.Error;
    Job := NIL;

    Inc(b, n);
    prbReview.Position := b;
    FReviewed := Answered;
    // the new changes in the list while the next group is reviewed
    VST.RootNodeCount := Length(FItems);
    if (VST.FocusedNode = NIL) and (VST.RootNodeCount > 0) then
    begin
      VST.FocusedNode := VST.GetFirst;
      VST.Selected[VST.FocusedNode] := True;
    end;
    UpdateSummary;
    // the server refused (key, model, url...): the next groups would too
    if (Answered = 0) and (AError <> '') then Break;
  end;
  SetLength(ReviewIndexes, 0);
  prbReview.Visible := False;
  UpdateSummary;

  if not FCancel and (Answered = 0) then
  begin
    if AError = '' then AError := '?';
    ShowErrorMessageDialog(Format(lngairError, [AError]));
  end
  else if not FCancel and (FFailed > 0) then
    ShowErrorMessageDialog(Format(lngairNotReviewed, [FFailed]))
  else if not FCancel and (Length(FItems) = 0) then
    ShowMessageDialog(lngairNoErrors);
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.UpdateSummary;
var
  i, c: Integer;
begin
  c := 0;
  for i := 0 to High(FItems) do
    if FItems[i].Apply then Inc(c);
  if (FReviewed = 0) and (Length(FItems) = 0) then
    lblSummary.Caption := ''
  else
    lblSummary.Caption := Format(lngairSummary, [FReviewed, Length(FItems), c]);
  btnApply.Enabled := not FReviewing and (c > 0);
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.ShowDetail;
var
  Node: PVirtualNode;
begin
  FShowingDetail := True;
  try
    Node := VST.FocusedNode;
    if Assigned(Node) and (Integer(Node^.Index) <= High(FItems)) then
    begin
      mmoBefore.Text := FItems[Node^.Index].Before;
      mmoAfter.Text := FItems[Node^.Index].After;
      mmoAfter.Enabled := True;
    end
    else
    begin
      mmoBefore.Clear;
      mmoAfter.Clear;
      mmoAfter.Enabled := False;
    end;
  finally
    FShowingDetail := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.mmoAfterChange(Sender: TObject);
var
  Node: PVirtualNode;
begin
  if FShowingDetail then Exit;
  Node := VST.FocusedNode;
  if not Assigned(Node) or (Integer(Node^.Index) > High(FItems)) then Exit;
  // the text written is the one applied
  FItems[Node^.Index].After := StringReplace(
    StringReplace(mmoAfter.Text, #13#10, #10, [rfReplaceAll]), #10, sLineBreak, [rfReplaceAll]);
  // trailing line break of the memo
  while (FItems[Node^.Index].After <> '') and
    (FItems[Node^.Index].After[Length(FItems[Node^.Index].After)] in [#10, #13]) do
    SetLength(FItems[Node^.Index].After, Length(FItems[Node^.Index].After)-1);
  if not FItems[Node^.Index].Apply then
  begin
    FItems[Node^.Index].Apply := True;
    Node^.CheckState := csCheckedNormal;
    UpdateSummary;
  end;
  VST.InvalidateNode(Node);
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.btnApplyClick(Sender: TObject);
var
  i, c: Integer;
  Mode: TSubtitleMode;
begin
  Mode := SourceMode;
  c := 0;
  for i := 0 to High(FItems) do
    with FItems[i] do
      if Apply and (Index < Subtitles.Count) then
      begin
        // the entries can't change while this window is open (it's modal)
        SetSubtitleText(Index, After, Mode, False, False, False);
        Inc(c);
      end;

  if c > 0 then
  begin
    // one undo for all
    UndoInstance.IncrementUndoGroup;
    SubtitleChanged(Mode = smText, Mode = smTranslation);
    DoAutoCheckErrors;
    UpdateValues(True);
  end;
  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.EnableControls(const AValue: Boolean);
begin
  if not AValue then
    btnClose.Caption := lngbtnCancel
  else
    btnClose.Caption := lngbtnClose;

  cboEngine.Enabled                  := AValue;
  edtServer.Enabled                  := AValue;
  edtModel.Enabled                   := AValue;
  edtAPIKey.Enabled                  := AValue;
  cboLanguage.Enabled                := AValue;
  cboInput.Enabled                   := AValue and Workspace.TranslatorMode;
  rbnAllTheSubtitles.Enabled         := AValue;
  rbnFromTheSelectedSubtitle.Enabled := AValue;
  rbnOnlySelectedSubtitles.Enabled   := AValue;
  btnReview.Enabled                  := AValue;
  UpdateSummary;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.lyoDetailResize(Sender: TObject);
var
  w: Integer;
begin
  // the text before and after, side by side
  w := (lyoDetail.ClientWidth - 30) div 2;
  if w < 50 then w := 50;
  mmoBefore.Width := w;
  lblAfter.Left := mmoBefore.Left + w + 10;
  mmoAfter.Left := lblAfter.Left;
  mmoAfter.Width := w;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.SetChecks(const AMode: Integer);
var
  Node: PVirtualNode;
begin
  FChecking := True;
  try
    Node := VST.GetFirst;
    while Assigned(Node) do
    begin
      case AMode of
        0: FItems[Node^.Index].Apply := True;
        1: FItems[Node^.Index].Apply := False;
      else
        FItems[Node^.Index].Apply := not FItems[Node^.Index].Apply;
      end;
      if FItems[Node^.Index].Apply then
        Node^.CheckState := csCheckedNormal
      else
        Node^.CheckState := csUncheckedNormal;
      Node := VST.GetNext(Node);
    end;
  finally
    FChecking := False;
  end;
  VST.Invalidate;
  UpdateSummary;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.mnuSelectAllClick(Sender: TObject);
begin
  SetChecks(0);
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.mnuDeSelectAllClick(Sender: TObject);
begin
  SetChecks(1);
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.mnuInvertSelectionClick(Sender: TObject);
begin
  SetChecks(2);
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.VSTAdvancedHeaderDraw(Sender: TVTHeader;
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

procedure TfrmAIReview.VSTHeaderDrawQueryElements(Sender: TVTHeader;
  var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
begin
  if ColorThemeInstance.GetRealColorMode = cmDark then
    Elements := [hpeBackground];
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.VSTInitNode(Sender: TBaseVirtualTree; ParentNode,
  Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
begin
  Node^.CheckType := ctCheckBox;
  if (Integer(Node^.Index) <= High(FItems)) and not FItems[Node^.Index].Apply then
    Node^.CheckState := csUncheckedNormal
  else
    Node^.CheckState := csCheckedNormal;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.VSTGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
begin
  if Integer(Node^.Index) > High(FItems) then Exit;
  case Column of
    colIndex  : CellText := IntToStr(FItems[Node^.Index].Index+1);
    colBefore : CellText := ReplaceEnters(FItems[Node^.Index].Before);
    colAfter  : CellText := ReplaceEnters(FItems[Node^.Index].After);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.VSTDrawText(Sender: TBaseVirtualTree;
  TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  const CellText: String; const CellRect: TRect; var DefaultDraw: Boolean);
var
  BeforeTokens, AfterTokens: TTextDiffTokens;
  Tokens: TTextDiffTokens;
  i, x, y, w: Integer;
  Mark, MarkText, TextColor: TColor;
  R: TRect;
begin
  DefaultDraw := True;
  if (Column <> colBefore) and (Column <> colAfter) then Exit;
  if Integer(Node^.Index) > High(FItems) then Exit;

  // the words that change, marked: removed in "before", added in "after"
  TextDiff(ReplaceEnters(FItems[Node^.Index].Before),
    ReplaceEnters(FItems[Node^.Index].After), BeforeTokens, AfterTokens);
  if Column = colBefore then
    Tokens := BeforeTokens
  else
    Tokens := AfterTokens;

  if ColorThemeInstance.GetRealColorMode = cmDark then
  begin
    if Column = colBefore then Mark := RGBToColor(120, 45, 45) else Mark := RGBToColor(40, 100, 50);
    MarkText := RGBToColor(255, 255, 255);
  end
  else
  begin
    if Column = colBefore then Mark := RGBToColor(255, 200, 200) else Mark := RGBToColor(190, 240, 190);
    MarkText := RGBToColor(0, 0, 0);
  end;

  DefaultDraw := False;
  TextColor := TargetCanvas.Font.Color;
  x := CellRect.Left;
  y := CellRect.Top + (CellRect.Bottom - CellRect.Top - TargetCanvas.TextHeight('Ag')) div 2;
  for i := 0 to High(Tokens) do
  begin
    if x >= CellRect.Right then Break;
    w := TargetCanvas.TextWidth(Tokens[i].Text);
    R := Rect(x, CellRect.Top + 1, Min(x + w, CellRect.Right), CellRect.Bottom - 1);
    if Tokens[i].Changed then
    begin
      TargetCanvas.Brush.Style := bsSolid;
      TargetCanvas.Brush.Color := Mark;
      TargetCanvas.FillRect(R);
      TargetCanvas.Font.Color := MarkText;
    end
    else
      TargetCanvas.Font.Color := TextColor;
    TargetCanvas.Brush.Style := bsClear;
    TargetCanvas.TextRect(Rect(x, CellRect.Top, CellRect.Right, CellRect.Bottom), x, y, Tokens[i].Text);
    Inc(x, w);
  end;
  TargetCanvas.Font.Color := TextColor;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.VSTChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  Run: PVirtualNode;
begin
  if FChecking or not Assigned(Node) or (Integer(Node^.Index) > High(FItems)) then Exit;

  FItems[Node^.Index].Apply := Node^.CheckState = csCheckedNormal;

  // checking one of several selected changes checks all of them
  if (vsSelected in Node^.States) and (VST.SelectedCount > 1) then
  begin
    FChecking := True;
    try
      Run := VST.GetFirstSelected;
      while Assigned(Run) do
      begin
        if Run <> Node then
        begin
          Run^.CheckState := Node^.CheckState;
          FItems[Run^.Index].Apply := Node^.CheckState = csCheckedNormal;
        end;
        Run := VST.GetNextSelected(Run);
      end;
    finally
      FChecking := False;
    end;
    VST.Invalidate;
  end;
  UpdateSummary;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.VSTFocusChanged(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex);
begin
  ShowDetail;
end;

// -----------------------------------------------------------------------------

procedure TfrmAIReview.VSTResize(Sender: TObject);
var
  c, wCols, ClientW: Integer;
begin
  if VST.Header.Columns.Count > 0 then
  begin
    ClientW := VST.Width - VST.Header.Columns[0].Width - (GetSystemMetrics(SM_CXVSCROLL)+VST.Header.Columns.Count-1);
    wCols := ClientW div (VST.Header.Columns.Count-1);
    for c := 1 to VST.Header.Columns.Count-1 do
      VST.Header.Columns[c].Width := wCols;
  end;
end;

// -----------------------------------------------------------------------------

end.
