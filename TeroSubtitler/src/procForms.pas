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

unit procForms;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, Forms;

{ Show }
procedure ShowAbout;
procedure ShowWelcome;
procedure ShowWizard;
procedure ShowFindAndReplace(const ReplaceMode: Boolean = False);
procedure ShowGoTo;
procedure ShowDurationLimits;
procedure ShowAutomaticDurations;
procedure ShowTimeExpander;
procedure ShowSetDelay;
procedure ShowShiftTimes;
procedure ShowRoundTime;
procedure ShowSetPauses;
procedure ShowConvertCase;
procedure ShowCharacterMap;
procedure ShowAdjustSubtitle;
procedure ShowMultipleReplace;
procedure ShowModifySelection;
procedure ShowTranslate;
procedure ShowWaveExtractor(const AAutoStart: Boolean = False);
procedure ShowSettings;
procedure ShowFormatProperties;
procedure ShowRestoreBackup;
procedure ShowFixSubtitles;
procedure ShowTranslationMemory;
procedure ShowTranslationMemorySettings;
procedure ShowTranslationMemoryList;
procedure ShowSpellCheck;
procedure ShowAIReview;
procedure ShowGoToTime;
procedure ShowActors;
procedure ShowStyles;
procedure ShowShotChanges;
procedure ShowAudioToText(const ASyncTexts: Boolean = False);
procedure ShowAudioToTextModels;
procedure ShowAudioSync;
procedure ShowBatchConvert;
procedure ShowQualityCheck;
procedure ShowCompare;
procedure ShowStatistics;
procedure ShowCustomTextFormat;
procedure ShowCustomImageFormat;
procedure ShowExportSUP;
procedure ShowImportSUP(const AFileName: String = ''; const ALanguage: String = ''; const ADeleteOnClose: Boolean = False);
procedure ShowImportPlainText(const AFileName: String);
procedure ShowImportSUPLanguages;
// Media > Hardcoded subtitles (OCR): the subtitles found are opened in the
// OCR window (Import SUP)
procedure ShowVideoOCR;
// the window of Hardcoded subtitles (OCR) asked without media: once the video
// chosen is loaded and its size known (True: it's that video, the offer of its
// subtitle tracks is not shown), see TfrmMain.DoCheckRoundTimesOnLoad
function OpenPendingVideoOCR: Boolean;
procedure ShowGenerateVideo;
procedure ShowGenerateBlankVideo;
procedure ShowStreamExtractor(const AFileName: String = '');
procedure ShowEmbedSubtitles;
procedure ShowTTS;
procedure ShowVideoDubbing;
procedure ShowVideoOffset;
procedure ShowDolbyVision;
procedure ShowTBXSettings;
procedure ShowTBX;
procedure ShowTBXList;
procedure ShowTBXEdit;
{ Translation memory }
function OpenTranslationMemory(const AFileName, ASrcLang, ADstLang: String; const AWarnIfEmpty: Boolean = True): Boolean;
procedure UpdateTranslationMemoryActions;
procedure AddTranslatedLinesToTranslationMemory;
procedure SaveTranslationMemoryCopy;
{ Close }
procedure CloseTranslationMemory;
procedure CloseTBX;

// -----------------------------------------------------------------------------

implementation

uses
  formAbout, formWelcome, formFindAndReplace, formGoTo, formDurationLimits,
  formAutomaticDurations, formTimeExpander, formDelay, formConvertCase,
  formMain, formAdjustSubtitle, formMultipleReplace, formModifySelection,
  formTranslate, formWaveExtractor, formSettings, formRestoreBackup,
  formFixSubtitles, formTranslationMemory, formTranslationMemorySettings,
  formSpellCheck, formAIReview, formGoToTime, formShotChanges, formBatchConvert,
  formQualityCheck, formCompare, formTranslationMemoryList, formTBXList,
  formTBX, formTBXSettings, formTBXEdit, formWizard, formShiftTimes,
  formAudioToText, formAudioToTextModel, formAudioSync, procTypes, procConfig, procWorkspace,
  formFormatProperties, formCustomTextFormat, formCustomImageFormat,
  formActors, formStyles, formExportSUP, formGenerateVideo, formCharacterMap, procMPV,
  formRoundTime, formStatistics, formGenerateBlankVideo, formStreamExtractor, formEmbedSubtitles,
  formPauses, formTTS, formVideoDubbing, formVideoOffset, formDolbyVision, formImportSUP, formVideoOCR, formImportPlainText,
  formImportSUPLanguages, LCLTranslator, procLocalize, procDialogs, SysUtils, Dialogs, procFiles,
  UWSubtitleAPI, procVST, procImportFromVideo;

// -----------------------------------------------------------------------------

{ Show }

// -----------------------------------------------------------------------------

procedure ShowForm(const AForm: TForm; const AModal: Boolean = True);
begin
  if AForm <> NIL then
  begin
    if AModal then
      AForm.ShowModal
    else
      AForm.Show;
  end;
end;

// -----------------------------------------------------------------------------

procedure ShowAbout;
begin
  if frmAbout = NIL then
  begin
    frmAbout := TfrmAbout.Create(Application);
    ShowForm(frmAbout);
  end
  else
    frmAbout.BringToFront;
end;

// -----------------------------------------------------------------------------

{$IFDEF WINDOWS}
// at startup the main form is still hidden (Application.ShowMainForm = False)
// and with MainFormOnTaskBar the forms shown before it have no taskbar
// button: if Windows doesn't let them take the focus (the user clicked
// another window while Tero was starting), they stay behind the other
// windows and it seems that Tero didn't open. With their own button they can
// be found and Windows flashes it.
procedure ShowOnTaskBarAtStartup(const AForm: TForm);
begin
  if not frmMain.Visible then
    AForm.ShowInTaskBar := stAlways;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure ShowWelcome;
begin
  if frmWelcome = NIL then
  begin
    frmWelcome := TfrmWelcome.Create(Application);
    {$IFDEF WINDOWS}
    ShowOnTaskBarAtStartup(frmWelcome);
    {$ENDIF}
    ShowForm(frmWelcome{$IFDEF DARWIN}, False{$ENDIF});
  end;
end;

// -----------------------------------------------------------------------------

procedure ShowWizard;
begin
  if frmWizard = NIL then
  begin
    frmWizard := TfrmWizard.Create(Application);
    {$IFDEF WINDOWS}
    ShowOnTaskBarAtStartup(frmWizard);
    {$ENDIF}
    ShowForm(frmWizard);
  end;
end;

// -----------------------------------------------------------------------------

procedure ShowFindAndReplace(const ReplaceMode: Boolean = False);
begin
  if frmFindAndReplace = NIL then
  begin
    frmFindAndReplace := TfrmFindAndReplace.Create(Application);
    frmFindAndReplace.chkReplaceWith.Checked := ReplaceMode;
    // not modal: the entries can be edited with it open (#524)
    ShowForm(frmFindAndReplace, False);
  end
  else
  begin
    frmFindAndReplace.chkReplaceWith.Checked := ReplaceMode;
    frmFindAndReplace.BringToFront;
  end;
end;

// -----------------------------------------------------------------------------

procedure ShowGoTo;
begin
  if frmGoTo = NIL then
  begin
    frmGoTo := TfrmGoTo.Create(Application);
    ShowForm(frmGoTo);
  end
  else
    frmGoTo.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowDurationLimits;
begin
  if frmDurationLimits = NIL then
  begin
    frmDurationLimits := TfrmDurationLimits.Create(Application);
    ShowForm(frmDurationLimits);
  end
  else
    frmDurationLimits.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowAutomaticDurations;
begin
  if frmAutomaticDurations = NIL then
  begin
    frmAutomaticDurations := TfrmAutomaticDurations.Create(Application);
    ShowForm(frmAutomaticDurations);
  end
  else
    frmAutomaticDurations.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTimeExpander;
begin
  if frmTimeExpander = NIL then
  begin
    frmTimeExpander := TfrmTimeExpander.Create(Application);
    ShowForm(frmTimeExpander);
  end
  else
    frmTimeExpander.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowSetDelay;
begin
  if frmDelay = NIL then
  begin
    frmDelay := TfrmDelay.Create(Application);
    ShowForm(frmDelay);
  end
  else
    frmDelay.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowShiftTimes;
begin
  if frmShiftTimes = NIL then
  begin
    frmShiftTimes := TfrmShiftTimes.Create(Application);
    ShowForm(frmShiftTimes);
  end
  else
    frmShiftTimes.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowRoundTime;
begin
  if frmRoundTime = NIL then
  begin
    frmRoundTime := TfrmRoundTime.Create(Application);
    ShowForm(frmRoundTime);
  end
  else
    frmRoundTime.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowSetPauses;
begin
  if frmPauses = NIL then
  begin
    frmPauses := TfrmPauses.Create(Application);
    ShowForm(frmPauses);
  end
  else
    frmPauses.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowConvertCase;
begin
  if frmConvertCase = NIL then
  begin
    frmConvertCase := TfrmConvertCase.Create(Application);
    ShowForm(frmConvertCase);
  end
  else
    frmConvertCase.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowCharacterMap;
begin
  if frmCharacterMap = NIL then
  begin
    frmCharacterMap := TfrmCharacterMap.Create(Application);
    frmCharacterMap.OnInsertCharacter := @frmMain.DoInsertUnicodeChar;
    ShowForm(frmCharacterMap, False);
  end
  else
    frmCharacterMap.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowAdjustSubtitle;
begin
  if frmAdjustSubtitle = NIL then
  begin
    frmAdjustSubtitle := TfrmAdjustSubtitle.Create(Application);
    ShowForm(frmAdjustSubtitle, False);
  end
  else
    frmAdjustSubtitle.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowMultipleReplace;
begin
  if frmMultipleReplace = NIL then
  begin
    frmMultipleReplace := TfrmMultipleReplace.Create(Application);
    ShowForm(frmMultipleReplace);
  end
  else
    frmMultipleReplace.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowModifySelection;
begin
  if frmModifySelection = NIL then
  begin
    frmModifySelection := TfrmModifySelection.Create(Application);
    ShowForm(frmModifySelection);
  end
  else
    frmModifySelection.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTranslate;
begin
  if frmTranslate = NIL then
  begin
    frmTranslate := TfrmTranslate.Create(Application);
    ShowForm(frmTranslate);
  end
  else
    frmTranslate.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowWaveExtractor(const AAutoStart: Boolean);
begin
  if frmWaveExtractor = NIL then
  begin
    frmWaveExtractor := TfrmWaveExtractor.Create(Application);
    frmWaveExtractor.AutoStart := AAutoStart;
    ShowForm(frmWaveExtractor);
  end
  else
    frmWaveExtractor.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowSettings;
var
  OldLang: String;
  OldShiftMs: Integer;
  OldHandleByMPV: Boolean;
  OldFontSize: Integer;
begin
  if frmSettings = NIL then
  begin
    OldLang        := AppOptions.GUILanguage;
    OldShiftMs     := AppOptions.ShiftTimeMS;
    OldHandleByMPV := MPVOptions.SubtitleHandleByMPV;
    OldFontSize    := frmMain.VST.Font.Size;

    frmSettings := TfrmSettings.Create(Application);
    frmSettings.ShowModal;
    if OldLang <> AppOptions.GUILanguage then
    begin
      SetGUILanguage;
      UpdateVideoLengthString;
      // the texts set at runtime ("Text (n characters...)", the tip)
      UpdateCPSAndTexts(procVST.VSTFocusedNode(frmMain.VST));
      SetStatusBarText(GetRandomTipString, 0, False);
    end
    else if OldShiftMs <> AppOptions.ShiftTimeMS then
      UpdateCommonActionString;

    with frmMain do
      if (OldFontSize <> VST.Font.Size) or (OldLang <> AppOptions.GUILanguage) then
      begin
        VSTDrawInitialize(VSTOptions.DrawMode);
        VSTResize(NIL);
      end;

    if frmMain.MPV.Core.IsMediaLoaded then
    begin
      if (OldHandleByMPV <> MPVOptions.SubtitleHandleByMPV) then
      begin
        if MPVOptions.SubtitleHandleByMPV then
        begin
          // the text drawn by Tero is an osd-overlay, ShowText doesn't clear it
          frmMain.MPV.Core.ShowOverlayText('');
          if MPVSaveSubtitleTempTrack then
            MPVLoadSubtitleTempTrack;
        end
        else
        begin
          MPVRemoveSubtitleTempTrack;
          MPVDeleteSubtitleTempTrack;
        end;
      end
      else if MPVOptions.SubtitleHandleByMPV then
        MPVReloadSubtitleTempTrack(True);
    end;

    DoAutoCheckErrors;
  end
  else
    frmSettings.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowFormatProperties;
begin
  if frmFormatProperties = NIL then
  begin
    frmFormatProperties := TfrmFormatProperties.Create(Application);
    ShowForm(frmFormatProperties);
  end
  else
    frmFormatProperties.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowRestoreBackup;
begin
  if frmRestoreBackup = NIL then
  begin
    frmRestoreBackup := TfrmRestoreBackup.Create(Application);
    ShowForm(frmRestoreBackup);
  end
  else
    frmRestoreBackup.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowFixSubtitles;
begin
  if frmFixSubtitles = NIL then
  begin
    frmFixSubtitles := TfrmFixSubtitles.Create(Application);
    ShowForm(frmFixSubtitles);
  end
  else
    frmFixSubtitles.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTranslationMemory;
begin
  if frmTranslationMemory = NIL then
  begin
    frmTranslationMemory := TfrmTranslationMemory.Create(Application);
    ShowForm(frmTranslationMemory, False);
  end
  else
    frmTranslationMemory.BringToFront;

  frmMain.tlbValidate.Visible := TMX.Ready;
end;

// -----------------------------------------------------------------------------

function OpenTranslationMemory(const AFileName, ASrcLang, ADstLang: String; const AWarnIfEmpty: Boolean = True): Boolean;
begin
  // save the pending changes of the current one, then load (it replaces)
  TMX.Save;
  TMX.Langs^.SrcLang := ASrcLang;
  TMX.Langs^.DstLang := ADstLang;
  TMX.LoadFromFile(AFileName);
  Result := TMX.Ready;

  // remember it, so it's reopened with the next subtitles and at startup
  if Result then
  begin
    AppOptions.TMFileName := AFileName;
    AppOptions.TMSrcLang  := ASrcLang;
    AppOptions.TMDstLang  := ADstLang;
  end;

  if AWarnIfEmpty and FileExists(AFileName) and (TMX.Items.Count = 0) then
    ShowErrorMessageDialog(lngTMNoEntriesLoaded);

  UpdateTranslationMemoryActions;
end;

// -----------------------------------------------------------------------------

procedure UpdateTranslationMemoryActions;
begin
  with frmMain do
  begin
    actTranslationMemoryClose.Enabled  := TMX.Ready;
    actTranslationMemory.Enabled       := TMX.Ready;
    actTranslationMemoryList.Enabled   := TMX.Ready;
    actTranslationMemoryAddAll.Enabled := TMX.Ready;
    actTranslationMemorySaveCopy.Enabled := TMX.Ready;
  end;
end;

// -----------------------------------------------------------------------------

procedure AddTranslatedLinesToTranslationMemory;
var
  i, c, x: Integer;
begin
  if not TMX.Ready or (Subtitles.Count = 0) then Exit;

  c := TMX.Items.Count;
  for i := 0 to Subtitles.Count-1 do
    if (Subtitles[i].Text <> '') and (Subtitles[i].Translation <> '') then
    begin
      x := TMX.AddItem(Subtitles[i].Text, Subtitles[i].Translation, '');
      if x > 0 then Subtitles.ItemPointer[i]^.Data := x;
    end;

  ShowMessageDialog(Format(lngTMEntriesAdded, [TMX.Items.Count - c]));
end;

// -----------------------------------------------------------------------------

procedure SaveTranslationMemoryCopy;
var
  SD: TSaveDialog;
  CurrentFile: String;
begin
  if not TMX.Ready or (TMX.Items.Count = 0) then Exit;

  SD := TSaveDialog.Create(NIL);
  try
    SD.Filter     := lngAllSupportedFiles + ' (*.tmx)|*.tmx';
    SD.DefaultExt := 'tmx';
    SD.FileName   := SaveDialogFileName(ExtractFileName(TMX.FileName), '.tmx');
    SD.Options    := [ofOverwritePrompt, ofEnableSizing];

    if SD.Execute then
    begin
      // save the current one, write the copy and keep working with the current
      TMX.Save;
      CurrentFile := TMX.FileName;
      try
        TMX.SaveToFile(EnsureSaveFileExt(SD.FileName, '.tmx'));
      finally
        TMX.FileName := CurrentFile;
      end;
    end;
  finally
    SD.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure ShowTranslationMemorySettings;
begin
  if frmTranslationMemorySettings = NIL then
  begin
    frmTranslationMemorySettings := TfrmTranslationMemorySettings.Create(Application);
    ShowForm(frmTranslationMemorySettings);
    if TMX.Ready then
      with frmMain do
      begin
        actTranslationMemoryClose.Enabled := True;
        actTranslationMemory.Enabled      := True;
        actTranslationMemoryList.Enabled  := True;
      end;
  end
  else
    frmTranslationMemorySettings.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTranslationMemoryList;
begin
  if frmTranslationMemoryList = NIL then
  begin
    frmTranslationMemoryList := TfrmTranslationMemoryList.Create(Application);
    ShowForm(frmTranslationMemoryList);
  end
  else
    frmTranslationMemoryList.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowSpellCheck;
begin
  if frmSpellCheck = NIL then
  begin
    frmSpellCheck := TfrmSpellCheck.Create(Application);
    ShowForm(frmSpellCheck);
  end
  else
    frmSpellCheck.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowAIReview;
begin
  if frmAIReview = NIL then
  begin
    frmAIReview := TfrmAIReview.Create(Application);
    ShowForm(frmAIReview);
  end
  else
    frmAIReview.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowGoToTime;
begin
  if frmGoToTime = NIL then
  begin
    frmGoToTime := TfrmGoToTime.Create(Application);
    ShowForm(frmGoToTime);
  end
  else
    frmGoToTime.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowActors;
begin
  if frmActors = NIL then
  begin
    frmActors := TfrmActors.Create(Application);
    ShowForm(frmActors);
  end
  else
    frmActors.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowStyles;
begin
  if frmStyles = NIL then
  begin
    frmStyles := TfrmStyles.Create(Application);
    ShowForm(frmStyles);
  end
  else
    frmStyles.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowShotChanges;
begin
  if frmShotChanges = NIL then
  begin
    frmShotChanges := TfrmShotChanges.Create(Application);
    ShowForm(frmShotChanges);
  end
  else
    frmShotChanges.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowAudioToText(const ASyncTexts: Boolean = False);
begin
  if frmAudioToText = NIL then
  begin
    frmAudioToText := TfrmAudioToText.Create(Application);
    // ASyncTexts: synchronize the texts of the entries (e.g. a plain text imported)
    if ASyncTexts and frmAudioToText.rbnSyncText.Enabled then
      frmAudioToText.rbnSyncText.Checked := True;
    ShowForm(frmAudioToText);
  end
  else
    frmAudioToText.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowAudioSync;
begin
  if frmAudioSync = NIL then
  begin
    frmAudioSync := TfrmAudioSync.Create(Application);
    ShowForm(frmAudioSync);
  end
  else
    frmAudioSync.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowAudioToTextModels;
begin
  if frmAudioToTextModel = NIL then
  begin
    frmAudioToTextModel := TfrmAudioToTextModel.Create(Application);
    ShowForm(frmAudioToTextModel);
  end
  else
    frmAudioToTextModel.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowBatchConvert;
begin
  if frmBatchConvert = NIL then
  begin
    frmBatchConvert := TfrmBatchConvert.Create(Application);
    ShowForm(frmBatchConvert);
  end
  else
    frmBatchConvert.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowQualityCheck;
begin
  if frmQualityCheck = NIL then
  begin
    frmQualityCheck := TfrmQualityCheck.Create(Application);
    ShowForm(frmQualityCheck);
  end
  else
    frmQualityCheck.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowCompare;
begin
  if frmCompare = NIL then
  begin
    frmCompare := TfrmCompare.Create(Application);
    ShowForm(frmCompare);
  end
  else
    frmCompare.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowStatistics;
begin
  if frmStatistics = NIL then
  begin
    frmStatistics := TfrmStatistics.Create(Application);
    ShowForm(frmStatistics);
  end
  else
    frmStatistics.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowCustomTextFormat;
begin
  if frmCustomTextFormat = NIL then
  begin
    frmCustomTextFormat := TfrmCustomTextFormat.Create(Application);
    ShowForm(frmCustomTextFormat);
  end
  else
    frmCustomTextFormat.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowCustomImageFormat;
begin
  if frmCustomImageFormat = NIL then
  begin
    frmCustomImageFormat := TfrmCustomImageFormat.Create(Application);
    ShowForm(frmCustomImageFormat);
  end
  else
    frmCustomImageFormat.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowExportSUP;
begin
  if frmExportSUP = NIL then
  begin
    frmExportSUP := TfrmExportSUP.Create(Application);
    ShowForm(frmExportSUP);
  end
  else
    frmExportSUP.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowImportSUP(const AFileName: String = ''; const ALanguage: String = ''; const ADeleteOnClose: Boolean = False);
begin
  if frmImportSUP = NIL then
  begin
    // FormCreate opens it without asking
    ImportSUPFileName := AFileName;
    ImportSUPLanguage := ALanguage;
    ImportSUPDeleteOnClose := ADeleteOnClose;
    frmImportSUP := TfrmImportSUP.Create(Application);
    ShowForm(frmImportSUP);
  end
  else
    frmImportSUP.BringToFront;
end;

// -----------------------------------------------------------------------------

var
  // the video chosen in ShowVideoOCR without media, '' if none
  VideoOCRPendingFile: String = '';

procedure ShowVideoOCR;
begin
  // without media: the video is chosen first and the window opens once it's
  // loaded (it reads the size, fps and duration from the player). Before, the
  // action was disabled without media (tester list of 31/12)
  if (frmVideoOCR = NIL) and not (frmMain.MPV.Core.GetMediaLenInMs > 0) then
  begin
    VideoOCRPendingFile := '';
    if LoadVideoWithDialog then
      VideoOCRPendingFile := MediaOpeningFile;
    Exit;
  end;

  if frmVideoOCR = NIL then
  begin
    frmVideoOCR := TfrmVideoOCR.Create(Application);
    ShowForm(frmVideoOCR);
    // modal: closed now, with what it found
    if Length(VideoOCRFound) > 0 then
    begin
      ImportSUPVideoItems := VideoOCRFound;
      ImportSUPVideoGeometry := VideoOCRFoundGeometry;
      VideoOCRFound := NIL;
      ShowImportSUP;
    end;
  end
  else
    frmVideoOCR.BringToFront;
end;

// -----------------------------------------------------------------------------

function OpenPendingVideoOCR: Boolean;
begin
  Result := (VideoOCRPendingFile <> '') and
    SameFileName(VideoOCRPendingFile, frmMain.MPV.Core.FileName);
  if not Result then
  begin
    // another media was opened meanwhile
    if (VideoOCRPendingFile <> '') and (MediaOpeningFile = '') then
      VideoOCRPendingFile := '';
    Exit;
  end;
  // the size of the video is known on the video reconfig (called again)
  if frmMain.MPV.Core.GetVideoWidth <= 0 then Exit;
  VideoOCRPendingFile := '';
  ShowVideoOCR;
end;

// -----------------------------------------------------------------------------

procedure ShowImportPlainText(const AFileName: String);
begin
  if frmImportPlainText = NIL then
  begin
    frmImportPlainText := TfrmImportPlainText.Create(Application);
    frmImportPlainText.LoadFile(AFileName);
    ShowForm(frmImportPlainText);
    // the texts imported, now their times from the audio
    if ImportPlainTextSyncRequested then
    begin
      ImportPlainTextSyncRequested := False;
      ShowAudioToText(True);
    end;
  end
  else
    frmImportPlainText.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowImportSUPLanguages;
begin
  if frmImportSUPLanguages = NIL then
  begin
    frmImportSUPLanguages := TfrmImportSUPLanguages.Create(Application);
    ShowForm(frmImportSUPLanguages);
  end
  else
    frmImportSUPLanguages.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowGenerateVideo;
begin
  if frmGenerateVideo = NIL then
  begin
    frmGenerateVideo := TfrmGenerateVideo.Create(Application);
    ShowForm(frmGenerateVideo);
  end
  else
    frmGenerateVideo.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowGenerateBlankVideo;
begin
  if frmGenerateBlankVideo = NIL then
  begin
    frmGenerateBlankVideo := TfrmGenerateBlankVideo.Create(Application);
    ShowForm(frmGenerateBlankVideo);
  end
  else
    frmGenerateBlankVideo.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowStreamExtractor(const AFileName: String = '');
begin
  if frmStreamExtractor = NIL then
  begin
    frmStreamExtractor := TfrmStreamExtractor.Create(Application);
    frmStreamExtractor.InitialFile := AFileName;
    ShowForm(frmStreamExtractor);
    // "Open in Tero": the track extracted, once the window is closed
    OpenPendingVideoSubtitle;
  end
  else
    frmStreamExtractor.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowEmbedSubtitles;
begin
  if frmEmbedSubtitles = NIL then
  begin
    frmEmbedSubtitles := TfrmEmbedSubtitles.Create(Application);
    ShowForm(frmEmbedSubtitles);
  end
  else
    frmEmbedSubtitles.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTTS;
begin
  if frmTTS = NIL then
  begin
    frmTTS := TfrmTTS.Create(Application);
    ShowForm(frmTTS);
  end
  else
    frmTTS.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowVideoDubbing;
begin
  if frmVideoDubbing = NIL then
  begin
    frmVideoDubbing := TfrmVideoDubbing.Create(Application);
    ShowForm(frmVideoDubbing);
  end
  else
    frmVideoDubbing.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowVideoOffset;
begin
  if frmVideoOffset = NIL then
  begin
    frmVideoOffset := TfrmVideoOffset.Create(Application);
    ShowForm(frmVideoOffset);
  end
  else
    frmVideoOffset.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowDolbyVision;
begin
  // not modal: the video and the timeline are used while it is open
  if frmDolbyVision = NIL then
  begin
    frmDolbyVision := TfrmDolbyVision.Create(Application);
    ShowForm(frmDolbyVision, False);
  end
  else
    frmDolbyVision.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTBXSettings;
begin
  if frmTBXSettings = NIL then
  begin
    frmTBXSettings := TfrmTBXSettings.Create(Application);
    ShowForm(frmTBXSettings);
    if TBX.Ready then
      with frmMain do
      begin
        actTBXClose.Enabled := True;
        actTBXEdit.Enabled  := True;
        actTBXList.Enabled  := True;
        actTBX.Enabled      := True;
      end;
  end
  else
    frmTBXSettings.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTBX;
begin
  if frmTBX = NIL then
  begin
    frmTBX := TfrmTBX.Create(Application);
    ShowForm(frmTBX, False);
  end
  else
    frmTBX.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTBXList;
begin
  if frmTBXList = NIL then
  begin
    frmTBXList := TfrmTBXList.Create(Application);
    ShowForm(frmTBXList);
  end
  else
    frmTBXList.BringToFront;
end;

// -----------------------------------------------------------------------------

procedure ShowTBXEdit;
begin
  if frmTBXEdit = NIL then
  begin
    frmTBXEdit := TfrmTBXEdit.Create(Application);
    ShowForm(frmTBXEdit);
  end
  else
    frmTBXEdit.BringToFront;
end;

// -----------------------------------------------------------------------------

{ Close }

// -----------------------------------------------------------------------------

procedure CloseTranslationMemory;
begin
  TMX.Close;
  TMX.FileName := '';
  // closed by the user, don't reopen it
  AppOptions.TMFileName := '';
  if frmTranslationMemory <> NIL then
    frmTranslationMemory.Close;

  if frmTranslationMemoryList <> NIL then
    frmTranslationMemoryList.Close;

  with frmMain do
  begin
    tlbValidate.Hide;
    actTranslationMemoryClose.Enabled := False;
    actTranslationMemory.Enabled      := False;
    actTranslationMemoryList.Enabled  := False;
    actTranslationMemoryAddAll.Enabled := False;
    actTranslationMemorySaveCopy.Enabled := False;
  end;
end;

// -----------------------------------------------------------------------------

procedure CloseTBX;
begin
  TBX.Close;
  if frmTBX <> NIL then
    frmTBX.Close;

  if frmTBXList <> NIL then
    frmTBXList.Close;

  with frmMain do
  begin
    actTBXClose.Enabled := False;
    actTBXEdit.Enabled  := False;
    actTBXList.Enabled  := False;
    actTBX.Enabled      := False;
  end;
end;

// -----------------------------------------------------------------------------

end.
