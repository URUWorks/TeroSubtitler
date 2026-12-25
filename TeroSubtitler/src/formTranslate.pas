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

unit formTranslate;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  ComCtrls, UWRadioButton, LCLTranslator, procLocalize, Math;

type

  { TfrmTranslate }

  TfrmTranslate = class(TForm)
    btnTranslate: TButton;
    btnClose: TButton;
    cboEngine: TComboBox;
    cboInput: TComboBox;
    cboOutput: TComboBox;
    cboSourceLanguage: TComboBox;
    cboTranslationLanguage: TComboBox;
    edtAPIKey: TEdit;
    edtModel: TEdit;
    edtServer: TEdit;
    lblAPIKey: TLabel;
    lblEngine: TLabel;
    lblInput: TLabel;
    lblModel: TLabel;
    lblServer: TLabel;
    lblOutput: TLabel;
    lblScope: TLabel;
    lblSourceLanguage: TLabel;
    lblTranslationLanguage: TLabel;
    pnlAI: TPanel;
    prbTranslate: TProgressBar;
    rbnAllTheSubtitles: TUWRadioButton;
    rbnFromTheSelectedSubtitle: TUWRadioButton;
    rbnOnlySelectedSubtitles: TUWRadioButton;
    procedure btnTranslateClick(Sender: TObject);
    procedure btnCloseClick(Sender: TObject);
    procedure cboEngineSelect(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FFailedCount: Integer;
    FEngine: Integer; // the one shown, to keep its server and model
    procedure EnableControls(const AValue: Boolean);
    procedure SaveAISettings;
    procedure TranslateWithAI(const ASelLoop: Integer);
  public

  end;

var
  frmTranslate: TfrmTranslate;
  CancelTranslation: Boolean;

// -----------------------------------------------------------------------------

implementation

uses
  procWorkspace, procTypes, procVST, procConfig, procDialogs,
  UWSystem.InetUtils, UWTranslateAPI.Google, UWSubtitleAPI, formMain,
  procSubtitle, procTranslateAI;

const
  engGoogle = 0;
  engOpenAI = 1;
  engOllama = 2;
  // 3: another server, its fields as written

var
  AIIndexes : array of Integer; // the entries to translate, in order
  AIResults : array of String;  // by entry index, '' = not translated

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmTranslate }

// -----------------------------------------------------------------------------

procedure TfrmTranslate.FormCreate(Sender: TObject);
begin
  FillComboWithGoogleLanguages(cboSourceLanguage);
  FillComboWithGoogleLanguages(cboTranslationLanguage, 109);
  cboTranslationLanguage.Items.Delete(0);

  cboSourceLanguage.Items[0] := lngDetect;
  cboInput.Items.Add(lngasText);
  cboInput.Items.Add(lngasTranslation);

  cboOutput.Items.Assign(cboInput.Items);
  cboInput.ItemIndex  := 0;
  cboOutput.ItemIndex := 1;

  CancelTranslation := False;

  // #328: a language model, through the API of OpenAI that Ollama and most
  // servers also give
  cboEngine.Items.Add('Google Translate');
  cboEngine.Items.Add('OpenAI');
  cboEngine.Items.Add(lngTranslateEngineOllama);
  cboEngine.Items.Add(lngTranslateEngineOther);
  if (Tools.TranslateEngine >= 0) and (Tools.TranslateEngine < cboEngine.Items.Count) then
    cboEngine.ItemIndex := Tools.TranslateEngine
  else
    cboEngine.ItemIndex := engGoogle;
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

  {$IFNDEF WINDOWS}
  PrepareCustomControls(Self);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.FormClose(Sender: TObject; var CloseAction: TCloseAction
  );
begin
  SaveFormSettings(Self, Format('%d,%d,%d,%d', [cboSourceLanguage.ItemIndex, cboTranslationLanguage.ItemIndex, cboInput.ItemIndex, cboOutput.ItemIndex]));
  SaveAISettings;
  CloseAction := caFree;
  frmTranslate := NIL;
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.FormShow(Sender: TObject);
var
  s: String;
  AParamArray: TStringArray;
begin
  CheckColorTheme(Self);
  // the color theme paints every TPanel with the "Window" color: this one is
  // only a container, it must look like the form background
  pnlAI.Color      := Color;
  pnlAI.BevelOuter := bvNone;
  pnlAI.BevelColor := Color;
  s := LoadFormSettings(Self);
  if not s.IsEmpty then
  begin
    AParamArray := s.Split(',');
    if Length(AParamArray) = 4 then
    begin
      cboSourceLanguage.ItemIndex := AParamArray[0].ToInteger;
      cboTranslationLanguage.ItemIndex := AParamArray[1].ToInteger;
      cboInput.ItemIndex := AParamArray[2].ToInteger;
      cboOutput.ItemIndex := AParamArray[3].ToInteger;
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.SaveAISettings;
begin
  Tools.TranslateEngine := cboEngine.ItemIndex;
  if cboEngine.ItemIndex <> engGoogle then
  begin
    Tools.AITranslateURL   := Trim(edtServer.Text);
    Tools.AITranslateModel := Trim(edtModel.Text);
    Tools.AITranslateKey   := Trim(edtAPIKey.Text);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.cboEngineSelect(Sender: TObject);
var
  IsAI: Boolean;
begin
  IsAI := cboEngine.ItemIndex <> engGoogle;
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
  if cboEngine.ItemIndex <> engGoogle then FEngine := cboEngine.ItemIndex;

  pnlAI.Visible := IsAI;
  if IsAI then
    lblSourceLanguage.AnchorSideTop.Control := pnlAI
  else
    lblSourceLanguage.AnchorSideTop.Control := cboEngine;
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.btnCloseClick(Sender: TObject);
begin
  if btnTranslate.Enabled then
    Close
  else
    CancelTranslation := True;
end;

// -----------------------------------------------------------------------------

procedure ApplyGoogleTranslate(const Item: PUWSubtitleItem; const Index: Integer);
var
  s1, s2: String;
begin
  with frmTranslate, Item^ do
  begin
    case cboInput.ItemIndex of
      0: s1 := Text;
      1: s1 := Translation;
    end;

    if Trim(s1) = '' then Exit;
    s2 := GoogleTranslateText(s1,
      GoogleCultureInfo[cboSourceLanguage.ItemIndex].CultureName,
      GoogleCultureInfo[cboTranslationLanguage.ItemIndex+1].CultureName);

    //quick but precise way?
    //s2 := s2.Replace(' <', '<', [rfReplaceAll]);
    //s2 := s2.Replace('> ', '>', [rfReplaceAll]);
    //s2 := HTMLTagsToTS(s2);

    if Trim(s2) = '' then
    begin
      Inc(FFailedCount);
      Exit;
    end;

    // use SetSubtitleTexts so the change can be undone
    case cboOutput.ItemIndex of
      0: SetSubtitleTexts(Index, s2, Translation, False, False, False);
      1: SetSubtitleTexts(Index, Text, s2, False, False, False);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure CollectAIEntry(const Item: PUWSubtitleItem; const Index: Integer);
var
  s: String;
begin
  case frmTranslate.cboInput.ItemIndex of
    0: s := Item^.Text;
  else
    s := Item^.Translation;
  end;
  if Trim(s) = '' then Exit;
  SetLength(AIIndexes, Length(AIIndexes)+1);
  AIIndexes[High(AIIndexes)] := Index;
end;

// -----------------------------------------------------------------------------

procedure ApplyAITranslation(const Item: PUWSubtitleItem; const Index: Integer);
begin
  if (Index > High(AIResults)) or (AIResults[Index] = '') then Exit;
  // use SetSubtitleTexts so the change can be undone
  case frmTranslate.cboOutput.ItemIndex of
    0: SetSubtitleTexts(Index, AIResults[Index], Item^.Translation, False, False, False);
    1: SetSubtitleTexts(Index, Item^.Text, AIResults[Index], False, False, False);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.TranslateWithAI(const ASelLoop: Integer);
var
  ASettings: TAITranslateSettings;
  Job: IAITranslateJob;
  Texts, Res: TStringArray;
  i, b, n, Done, Translated: Integer;
  AError: String;
begin
  SetLength(AIIndexes, 0);
  SetLength(AIResults, 0);
  // the entries of the scope, without changing anything yet
  VSTDoLoop(frmMain.VST, @CollectAIEntry, TVSTDoLoopSelection(ASelLoop), False, False);
  if Length(AIIndexes) = 0 then Exit;
  SetLength(AIResults, Subtitles.Count);

  ASettings.URL    := Trim(edtServer.Text);
  ASettings.Model  := Trim(edtModel.Text);
  ASettings.APIKey := Trim(edtAPIKey.Text);
  ASettings.MaxCPL := AppOptions.Conventions.CPL;
  if cboSourceLanguage.ItemIndex <= 0 then
    ASettings.Source := ''
  else
    ASettings.Source := GoogleCultureInfo[cboSourceLanguage.ItemIndex].DisplayName;
  ASettings.Target := GoogleCultureInfo[cboTranslationLanguage.ItemIndex+1].DisplayName;

  AError := '';
  Done := 0;
  Translated := 0;
  prbTranslate.Max := Length(AIIndexes);
  prbTranslate.Position := 0;
  b := 0;
  while (b <= High(AIIndexes)) and not CancelTranslation do
  begin
    n := Min(AIBatchSize, Length(AIIndexes) - b);
    SetLength(Texts, n);
    for i := 0 to n-1 do
      with Subtitles.ItemPointer[AIIndexes[b+i]]^ do
        if cboInput.ItemIndex = 0 then Texts[i] := Text else Texts[i] := Translation;

    Job := AITranslateStart(ASettings, Texts);
    while not Job.Done do
    begin
      Application.ProcessMessages;
      if CancelTranslation then
      begin
        Job.Cancel; // it ends on its own, its answer is not used
        Break;
      end;
      Sleep(20);
    end;
    if CancelTranslation then Break;

    Res := Job.Results;
    for i := 0 to Min(n, Length(Res))-1 do
      if Res[i] <> '' then
      begin
        AIResults[AIIndexes[b+i]] := Res[i];
        Inc(Translated);
      end;
    if (Job.Error <> '') and (AError = '') then AError := Job.Error;
    Job := NIL;

    Inc(Done, n);
    prbTranslate.Position := Done;
    Inc(b, n);
    // the server refused (key, model, url...): the next groups would too
    if (Translated = 0) and (AError <> '') then Break;
  end;

  // what was translated stays, also when cancelled; one undo for all
  if Translated > 0 then
    VSTDoLoop(frmMain.VST, @ApplyAITranslation, dlAll, True, True);

  if not CancelTranslation then
  begin
    FFailedCount := Length(AIIndexes) - Translated;
    if Translated = 0 then
    begin
      if AError = '' then AError := '?';
      ShowErrorMessageDialog(Format(lngAITranslationError, [AError]));
      FFailedCount := 0;
    end;
  end;
  SetLength(AIIndexes, 0);
  SetLength(AIResults, 0);
end;

// -----------------------------------------------------------------------------

procedure UpdateTranslateState(const CurrentItem, TotalCount: Integer; var Cancel: Boolean);
begin
  with frmTranslate.prbTranslate do
  begin
    Max      := TotalCount;
    Position := CurrentItem;
  end;
  Cancel := CancelTranslation;
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.btnTranslateClick(Sender: TObject);
var
  SelLoop: TVSTDoLoopSelection;
begin
  if rbnAllTheSubtitles.Checked then
    SelLoop := dlAll
  else if rbnFromTheSelectedSubtitle.Checked then
    SelLoop := dlCurrentToLast
  else
    SelLoop := dlSelected;

  if cboEngine.ItemIndex <> engGoogle then
  begin
    if Trim(edtModel.Text) = '' then
    begin
      ShowErrorMessageDialog(lngAITranslationNoModel);
      Exit;
    end;
    SaveAISettings;
    // a local server (Ollama...) works without Internet
    CancelTranslation := False;
    FFailedCount := 0;
    EnableControls(False);
    try
      TranslateWithAI(Integer(SelLoop));
    finally
      EnableControls(True);
    end;
    if FFailedCount > 0 then
      ShowErrorMessageDialog(Format(lngTranslationFailed, [FFailedCount]));
  end
  else if IsInternetAlive then
  begin
    CancelTranslation := False;
    FFailedCount := 0;
    EnableControls(False);
    try
      VSTDoLoop(frmMain.VST, @ApplyGoogleTranslate, SelLoop, True, True, @UpdateTranslateState);
    finally
      EnableControls(True);
    end;
    if FFailedCount > 0 then
      ShowErrorMessageDialog(Format(lngTranslationFailed, [FFailedCount]));
  end
  else
    ShowErrorMessageDialog(lngNoInternetConnection);

  Close;
end;

// -----------------------------------------------------------------------------

procedure TfrmTranslate.EnableControls(const AValue: Boolean);
begin
  if not AValue then
    btnClose.Caption := lngbtnCancel
  else
    btnClose.Caption := lngbtnClose;

  cboEngine.Enabled                  := AValue;
  pnlAI.Enabled                      := AValue;
  cboSourceLanguage.Enabled          := AValue;
  cboTranslationLanguage.Enabled     := AValue;
  cboInput.Enabled                   := AValue;
  cboOutput.Enabled                  := AValue;
  rbnAllTheSubtitles.Enabled         := AValue;
  rbnFromTheSelectedSubtitle.Enabled := AValue;
  rbnOnlySelectedSubtitles.Enabled   := AValue;
  btnTranslate.Enabled               := AValue;
end;

// -----------------------------------------------------------------------------

end.

