program tero;

{$mode objfpc}{$H+}

// the console (DebugLn, heaptrc) only in the Debug build mode, which defines
// TERO_CONSOLE. Before it was {$IFOPT D+}, debug information: the nightly
// builds have it (Release_LineInfo, for the line numbers of the crash log),
// so the Windows nightlies opened with a console window
{$IFDEF TERO_CONSOLE}
  {$IFDEF WINDOWS}
    {$APPTYPE CONSOLE}
  {$ENDIF}
{$ENDIF}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  {$IFDEF DARWIN}
  procMacPath, // before anything starts mpv/yt-dlp
  {$ENDIF}
  {$IFDEF HASAMIGA}
  athreads,
  {$ENDIF}
  {$IF DEFINED(LCLGTK2) or DEFINED(LCLGTK3)}
  procXLib,
  {$ENDIF}
  Interfaces, // this includes the LCL widgetset
  Forms, lazcontrols, formMain, formWaveform, formVideo, procUndo,
  formFindAndReplace, formGoTo, formDurationLimits, formAutomaticDurations,
  formTimeExpander, formDelay, formConvertCase, formAdjustSubtitle,
  formMultipleReplace, formModifySelection, formCustomFileDlg, formAbout,
  formTranslate, formWaveExtractor, formSettings, formRestoreBackup,
  formFixSubtitles, formWelcome, formTranslationMemory,
  formTranslationMemorySettings, formSpellCheck, formAIReview,
  formCustomInputDlg,
  formGoToTime, formCustomQuestionDlg, formShotChanges, formBatchConvert,
  formQualityCheck, procQualityCheck, formCompare, procFixSubtitles, procFiles,
  procForms, procMPV, procSubtitle, procVST_Loops, formConventions,
  formTranslationMemoryList, formWizard, formDownload, procMRU, formShiftTimes,
  formAudioToText, formAudioToTextModel, formAudioSync, procAudioSync, formTBX, formFormatProperties,
  procFileTypes, formCustomTextFormat, formActors, formStyles, formCustomSelectDlg,
  procProjectFile, formCustomImageFormat, procCustomFormat, procDialogs,
  formExportSUP, formGenerateVideo, procGenerateVideo, procLocalize,
  formCharacterMap, formRoundTime, formStatistics, formGenerateBlankVideo,
  procThumbnails, procShotChangePreview, procTextEditMenu, formStreamExtractor, formEmbedSubtitles, formPauses, formImportPlainText,
  formCustomSelectDlgWithPreview, formTTS, formVideoDubbing, formImportSUP,
  formVideoOCR, procVideoOCR,
  formImportSUPLanguages, procMacOpenFiles, procMacMediaKeys, procMacMenuKeys,
  procMacSystemMenus, procMacTextView, procMacAdjustSizeFix, procMacWindowPath,
  procCrashLog, procSingleInstance, procSystemBrowser;

{$R *.res}

begin
  RequireDerivedFormResource:=True;
  {$IFDEF DARWIN}
  // no Dictation, Emoji & Symbols, Full Screen, tabs... in our menus
  MacDisableSystemMenuItems;
  {$ENDIF}
  Application.Title:='Tero Subtitler';
  Application.Scaled:=True;
  Application.Initialize;
  // [Windows] only one Tero: a second start brings the running one to the
  // front and opens its file there
  if not SingleInstanceStart then Halt;
  // DIAGNOSTIC (temporary): see procCrashLog
  InstallCrashLog;
  {$IFDEF WINDOWS}
  // the taskbar button belongs to the main form instead of the hidden
  // application window, so Windows shows it on the taskbar of the monitor
  // where the window is (Show taskbar buttons on: taskbar where window is open)
  Application.MainFormOnTaskBar := True;
  {$ENDIF}
  {$IFDEF DARWIN}
  // Let macOS use the bundle icon (tero.icns). Otherwise the LCL picks the
  // 48x48 image from MAINICON (closest to SM_CXICON = 128) for the Dock.
  Application.Icon.Clear;
  // files dropped on the app icon on macOS < 10.13 (Lazarus 4+)
  InstallMacOpenFilesFix;
  // a form freed with an AdjustSize of LCL Cocoa still queued (access
  // violation with legacy scroll bars, Lazarus 5)
  MacAdjustSizeFixInstall;
  // the path menu of the title bar only in the main window (LCL Cocoa gives
  // every window the one of the app)
  MacWindowPathInstall;
  {$ENDIF}
  Application.ShowMainForm := False;
  Application.CreateForm(TfrmMain, frmMain);
  InitializeApp;
  {$IFDEF DARWIN}
  // media keys (Control Center) on macOS 10.12.2+
  MacMediaKeysInitialize;
  // main menu shortcuts through NSMenu, so the top menu flashes
  MacMenuKeysInstall(frmMain);
  // AutoFill, Writing Tools... added by macOS to the Edit/View menus
  MacSystemMenusInstall([frmMain.mnuEdit, frmMain.mnuView]);
  // no Font panel updates from the text fields (access violation in AppKit
  // on some Macs when the selection changes)
  MacFontPanelInstall;
  {$ENDIF}
  Application.Run;
end.

