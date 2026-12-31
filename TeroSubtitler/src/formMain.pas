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

unit formMain;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Menus, ComCtrls,
  StdCtrls, ExtCtrls, Types, UWLayout, WAVDisplayer, UWTimeEdit, UWMemo,
  UWFlatButton, UWSeekBar, UWStatusBar, UWEditAction, UWSubtitleAPI, BGRABitmap,
  BGRABitmapTypes, UWSystem.TimeUtils, LCLIntf, LCLType, ActnList, Buttons,
  laz.VirtualTrees, MPVPlayer, MPVPlayer.Core, UWSubtitleAPI.Formats, procTypes, procUndo,
  LCLTranslator, UWSystem.Globalization, procLocalize, LMessages,
  procShotChangePreview;

type

  { TfrmMain }

  TfrmMain = class(TForm)
    actFind: TAction;
    actFindNext: TAction;
    actFindPrevious: TAction;
    actAbout: TAction;
    actOpenCrashLog: TAction;
    actCopyDiagnosticInfo: TAction;
    actResetSettings: TAction;
    actInsertEntryBefore: TAction;
    actInsertEntry: TAction;
    actDeleteEntry: TAction;
    actFontBold: TAction;
    actFontItalic: TAction;
    actFontUnderline: TAction;
    actFontStrikeout: TAction;
    actFontClear: TAction;
    actAlignToLeft: TAction;
    actAlignToCenter: TAction;
    actAlignToRight: TAction;
    actAlignToNone: TAction;
    actCombineEntries: TAction;
    actCloseMedia: TAction;
    actFixSubtitles: TAction;
    actFontColorDlg: TAction;
    actFontColor: TAction;
    actInsertCurrentTime: TAction;
    actGoToTime: TAction;
    actBatchConvert: TAction;
    actCompare: TAction;
    actInsertShotChange: TAction;
    actDeleteShotChange: TAction;
    actCenterWaveform: TAction;
    actDetectSilentZones: TAction;
    actExportMarkedSubtitles: TAction;
    actExportForcedSubtitles: TAction;
    actForcedEntry: TAction;
    actImportSubtitles: TAction;
    actExportTextOnly: TAction;
    actAddQuotationMarks: TAction;
    actAudioToText: TAction;
    actCheckForUpdates: TAction;
    actSetupWizard: TAction;
    actFormatProperties: TAction;
    actExportCustomTextFormat: TAction;
    actActor: TAction;
    actStyles: TAction;
    actExportCustomImageFormat: TAction;
    actDetectDialogSegments: TAction;
    actExportSUP: TAction;
    actCopyVideoPosToClipboard: TAction;
    actGenerateVideo: TAction;
    actEmbedSubtitles: TAction;
    actAudioFilterDialoguEnhance: TAction;
    actAudioFilterSurround: TAction;
    actAudioFilterSpeechNormalizer: TAction;
    actAudioChannelBoth: TAction;
    actAudioChannelLeft: TAction;
    actAudioChannelRight: TAction;
    actFocusInitialTime: TAction;
    actFocusFinalTime: TAction;
    actCharacterMap: TAction;
    actClearText: TAction;
    actGenerateBlankVideo: TAction;
    actGoToNextEntryAndPlay: TAction;
    actGoToPreviousEntryAndPlay: TAction;
    actGoToCurrentEntryInitialTime: TAction;
    actGoToCurrentEntryFinalTime: TAction;
    actDistributeEntriesEvenly: TAction;
    actImportSUP: TAction;
    actVideoOCR: TAction;
    mnuFileImportVideoOCR: TMenuItem;
    actImportFromVideo: TAction;
    actImportPlainText: TAction;
    actVideoOffset: TAction;
    actShowVideoToolbarVolume: TAction;
    actVideoDubbing: TAction;
    actTTS: TAction;
    actSetGapping: TAction;
    actStreamExtractor: TAction;
    actShowToolbarGeneral: TAction;
    actShowToolbarEntry: TAction;
    actShowToolbarView: TAction;
    actShowVideoToolbarControls: TAction;
    actShowVideoToolbarOther: TAction;
    actShowVideoToolbarEntry: TAction;
    actShowEditorToolbarBasic: TAction;
    actShowEditorToolbarFormat: TAction;
    actShowEditorToolbarAlignment: TAction;
    actShowEditorToolbarEntry: TAction;
    actShowEditorToolbarLines: TAction;
    actShowEditorToolbarWords: TAction;
    actShowWaveformToolbarShotchanges: TAction;
    actShowWaveformToolbarZoom: TAction;
    actShowWaveformToolbarOther: TAction;
    actShowWaveformToolbarEntry: TAction;
    actShowWaveformToolbarControls: TAction;
    actShowThumbnails: TAction;
    actShowSpectrogram: TAction;
    actRegenerateThumbnails: TAction;
    actVideoInformation: TAction;
    actPanAndScan: TAction;
    actVideoFilterDeinterlace: TAction;
    actPlayCurrentEntry: TAction;
    actTextEffectTypewriter: TAction;
    actTextEffectFlash: TAction;
    actJumpToNextNote: TAction;
    actJumpToPreviousNote: TAction;
    actMergeWithNext: TAction;
    actMergeWithPrevious: TAction;
    actMediaSplitEntryAtCursorPosition: TAction;
    actStatistics: TAction;
    actJumpToNextEmpty: TAction;
    actJumpToPreviousEmpty: TAction;
    actPushWordUp: TAction;
    actPushWordDown: TAction;
    actPushWordToPreviousEntry: TAction;
    actPushWordToNextEntry: TAction;
    actVAR1851: TAction;
    actVARCycle: TAction;
    actVAR2351: TAction;
    actVAR1661: TAction;
    actVAR1751: TAction;
    actVAR2391: TAction;
    mnuVideoAR1661: TMenuItem;
    mnuVideoAR1751: TMenuItem;
    mnuVideoAR2391: TMenuItem;
    actVARAutoCrop: TAction;
    actVAR169: TAction;
    actVAR43: TAction;
    actVARDefault: TAction;
    actSetGUILayout0: TAction;
    actSetGUILayout1: TAction;
    actSetGUILayout2: TAction;
    actVideoFilterHFlip: TAction;
    actVideoFilterVFlip: TAction;
    actVideoFilterSharpen: TAction;
    actVideoFilterBlur: TAction;
    actVideoFilterEdgeEnhance: TAction;
    actVideoFilterEmboss: TAction;
    actVideoFilterNegative: TAction;
    actVideoFilterVintage: TAction;
    actRemoveUnicodeControlChars: TAction;
    actPullLastLineFromPreviousEntry: TAction;
    actPullFirstLineFromNextEntry: TAction;
    actPushLastLineToNextEntry: TAction;
    actPushFirstLineToPreviousEntry: TAction;
    actUnicodeCtrlLRM: TAction;
    actUnicodeCtrlRLM: TAction;
    actUnicodeZWJ: TAction;
    actUnicodeCtrlZWNJ: TAction;
    actUnicodeCtrlLRE: TAction;
    actUnicodeCtrlRLE: TAction;
    actUnicodeCtrlLRO: TAction;
    actUnicodeCtrlRLO: TAction;
    actUnicodeCtrlPDF: TAction;
    actScreenshotToFile: TAction;
    actRemoveLineFromEntry: TAction;
    actWebPreview: TAction;
    actShowActorOnPreview: TAction;
    actRoundTimes: TAction;
    actJumpToNextShotChange: TAction;
    actJumpToPrevShotChange: TAction;
    actSaveProject: TAction;
    actSaveProjectAs: TAction;
    actLoadProject: TAction;
    actMediaMoveSubtitleEntry: TAction;
    actLoadTranslation: TAction;
    actSort: TAction;
    actTBX: TAction;
    actMediaBack1Sec: TAction;
    actMediaForward1Sec: TAction;
    actMediaBack1Min: TAction;
    actMediaForward1Min: TAction;
    actSelectCurrentToBeginning: TAction;
    actSelectCurrentToEnd: TAction;
    actShiftTimes: TAction;
    actAudioSync: TAction;
    actShowToolbarFile: TAction;
    actShowToolbarEncoding: TAction;
    actShowToolbarFormat: TAction;
    actShowToolbarFPS: TAction;
    actShowToolbarQuickAction: TAction;
    actMediaVolumeMute: TAction;
    actMediaVolumeDown: TAction;
    actMediaVolumeUp: TAction;
    actMediaSubSizeInc: TAction;
    actMediaSubSizeDec: TAction;
    actTBXEdit: TAction;
    actTBXClose: TAction;
    actTBXList: TAction;
    actTBXSettings: TAction;
    actSetAsDefaultEncoding: TAction;
    actSetAsDefaultFormat: TAction;
    actTranslationMemoryList: TAction;
    actTranslationMemoryAddAll: TAction;
    actTranslationMemorySaveCopy: TAction;
    actTranslationMemoryOpenFolder: TAction;
    actViewShotChange: TAction;
    actMediaDeleteEntry: TAction;
    actQualityCheck: TAction;
    actShotChanges: TAction;
    actDolbyVision: TAction;
    actLoadTranscription: TAction;
    actSaveTranscription: TAction;
    actTranslationMemoryClose: TAction;
    actTranslationMemory: TAction;
    actSpellCheck: TAction;
    actAIReview: TAction;
    actValidateTM: TAction;
    actTM1: TAction;
    actTM2: TAction;
    actTM3: TAction;
    actTranslationMemorySettings: TAction;
    actRestoreBackup: TAction;
    actSettings: TAction;
    actWaveExtract: TAction;
    actInvertSelection: TAction;
    actDurationLimits: TAction;
    actAutomaticDuration: TAction;
    actConvertCase: TAction;
    actFixRTLPunctuation: TAction;
    actDivideEntry: TAction;
    actAdjustSubtitle: TAction;
    actEndCueAddOneFrame: TAction;
    actEndCueSubtractOneFrame: TAction;
    actExtendLengthToPrevious: TAction;
    actExtendLengthToNext: TAction;
    actExtendStartToShotChange: TAction;
    actExtendEndToShotChange: TAction;
    mnuEditTimingsExtendStartShot: TMenuItem;
    mnuEditTimingsExtendEndShot: TMenuItem;
    mnuVSTExtendStartShot: TMenuItem;
    mnuVSTExtendEndShot: TMenuItem;
    mnuWAVEExtendStartShot: TMenuItem;
    mnuWAVEExtendEndShot: TMenuItem;
    actAddNote: TAction;
    actHelp: TAction;
    actTranslate: TAction;
    actLoadMediaFromURL: TAction;
    actSplitEntryAtPosition: TAction;
    actWebReference: TAction;
    actShowColumnCPL: TAction;
    actShowColumnWPM: TAction;
    actShowColumnCPS: TAction;
    actShowColumnDuration: TAction;
    actShowColumnTimes: TAction;
    actShowColumnNumber: TAction;
    actShowColumnStyleAndActor: TAction;
    actSwapTexts: TAction;
    actSetAutomaticDuration: TAction;
    actSetDefaultGap: TAction;
    actReadTextsFromFile: TAction;
    actReadTimingsFromFile: TAction;
    actModifySelection: TAction;
    actMultipleReplace: TAction;
    actJumpToPreviousMarked: TAction;
    actJumpToNextMarked: TAction;
    actMarkEntry: TAction;
    actUnMarkEntry: TAction;
    actReverseText: TAction;
    actUnbreakEntry: TAction;
    actShiftTimeLess: TAction;
    actShiftTimeMore: TAction;
    actSetDelay: TAction;
    actTimeExpander: TAction;
    actSaveTranslation: TAction;
    actSaveSubtitle: TAction;
    actLoadMedia: TAction;
    actSelectAll: TAction;
    actAutoBreakEntry: TAction;
    actMediaZoomSelection: TAction;
    actMediaZoomOut: TAction;
    actMediaZoomIn: TAction;
    actMediaAddEntry: TAction;
    actMediaPlayAfterSelection: TAction;
    actMediaPlayBeforeSelection: TAction;
    actMediaPlayFromSelection: TAction;
    actMediaPlaySelection: TAction;
    actMediaEndSubtitleEntry: TAction;
    actMediaStartSubtitleEntry: TAction;
    actMediaSetFinalTime: TAction;
    actMediaSetInitialTime: TAction;
    actMediaNextFrame: TAction;
    actMediaPreviousFrame: TAction;
    actMediaForward: TAction;
    actMediaRewind: TAction;
    actMediaChangePlayRate: TAction;
    actMediaAutoScroll: TAction;
    actMediaStop: TAction;
    actMediaPlay: TAction;
    actVAlignToTop: TAction;
    actVAlignToMiddle: TAction;
    actVAlignToBottom: TAction;
    actNextSubtitle: TAction;
    actPreviousSubtitle: TAction;
    actListMode: TAction;
    actTranscriptionMode: TAction;
    actTimeMode: TAction;
    actFramesMode: TAction;
    actSourceMode: TAction;
    actUnDockWaveform: TAction;
    actVideoPreview: TAction;
    actTimeline: TAction;
    actTranslatorMode: TAction;
    actUnDockVideo: TAction;
    actReplace: TAction;
    actGoTo: TAction;
    actUndo: TAction;
    actRedo: TAction;
    actCut: TAction;
    actCopy: TAction;
    actPaste: TAction;
    MenuItem296: TMenuItem;
    mnuVSTDivideEntry: TMenuItem;
    mnuVSTDistributeEvenly: TMenuItem;
    mnuWAVEDistributeEvenly: TMenuItem;
    mnuEditPasteSpecial: TMenuItem;
    mnuVideoDolbyVision: TMenuItem;
    mnuVSTPasteSpecial: TMenuItem;
    mnuEditPasteSpecial0: TMenuItem;
    mnuVSTPasteSpecial0: TMenuItem;
    mnuEditPasteSpecial1: TMenuItem;
    mnuVSTPasteSpecial1: TMenuItem;
    mnuEditPasteSpecial2: TMenuItem;
    mnuVSTPasteSpecial2: TMenuItem;
    mnuEditPasteSpecial3: TMenuItem;
    mnuVSTPasteSpecial3: TMenuItem;
    actPasteTexts: TAction;
    actPasteTranslations: TAction;
    actPasteAsTranslations: TAction;
    actPasteTimes: TAction;
    actLoadSubtitle: TAction;
    actSaveSubtitleAs: TAction;
    actSaveTranslationAs: TAction;
    actCloseSubtitle: TAction;
    actCloseApp: TAction;
    actNewSubtitle: TAction;
    ActionList: TActionList;
    btnActor: TUWFlatButton;
    btnFinalTime: TUWFlatButton;
    btnDuration: TUWFlatButton;
    btnPause: TUWFlatButton;
    btnInitialTime: TUWFlatButton;
    cboActor: TComboBox;
    cboFPS: TComboBox;
    cboFormat: TComboBox;
    cboEncoding: TComboBox;
    cboInputFPS: TComboBox;
    CoolBarVideo: TCoolBar;
    CoolBarEditor: TCoolBar;
    CoolBarWaveform: TCoolBar;
    CoolBarMain: TCoolBar;
    etlb18: TToolButton;
    etlb19: TToolButton;
    etlb20: TToolButton;
    etlb21: TToolButton;
    etlb22: TToolButton;
    etlb23: TToolButton;
    etlb30: TToolButton;
    etlb31: TToolButton;
    etlb32: TToolButton;
    etlb33: TToolButton;
    etlb34: TToolButton;
    etlb35: TToolButton;
    etlb36: TToolButton;
    etlb37: TToolButton;
    etlb38: TToolButton;
    etlb39: TToolButton;
    etlb40: TToolButton;
    etlb41: TToolButton;
    etlb42: TToolButton;
    etlb43: TToolButton;
    etlb44: TToolButton;
    etlb45: TToolButton;
    etlbdiv6: TToolButton;
    ImageList_ET_Default: TImageList;
    ImageList_ET_Dark: TImageList;
    ImageList_Default: TImageList;
    ImageList_Dark: TImageList;
    lblSeparatorFPS: TLabel;
    LayoutEditor: TUWLayout;
    LayoutEditorTimes: TUWLayout;
    LayoutSource: TUWLayout;
    LayoutSubtitles: TUWLayout;
    LayoutTranscription: TUWLayout;
    LayoutVST: TUWLayout;
    lblMediaLength: TLabel;
    lblMediaTime: TLabel;
    MainMenu: TMainMenu;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem100: TMenuItem;
    MenuItem101: TMenuItem;
    MenuItem102: TMenuItem;
    MenuItem103: TMenuItem;
    MenuItem104: TMenuItem;
    MenuItem105: TMenuItem;
    MenuItem106: TMenuItem;
    MenuItem107: TMenuItem;
    MenuItem108: TMenuItem;
    MenuItem109: TMenuItem;
    MenuItem112: TMenuItem;
    MenuItem134: TMenuItem;
    MenuItem135: TMenuItem;
    MenuItem136: TMenuItem;
    MenuItem157: TMenuItem;
    MenuItem158: TMenuItem;
    MenuItem159: TMenuItem;
    MenuItem160: TMenuItem;
    MenuItem193: TMenuItem;
    MenuItem267: TMenuItem;
    MenuItem268: TMenuItem;
    MenuItem269: TMenuItem;
    MenuItem270: TMenuItem;
    MenuItem271: TMenuItem;
    MenuItem272: TMenuItem;
    MenuItem273: TMenuItem;
    MenuItem274: TMenuItem;
    MenuItem275: TMenuItem;
    MenuItem276: TMenuItem;
    MenuItem277: TMenuItem;
    MenuItem278: TMenuItem;
    MenuItem279: TMenuItem;
    MenuItem280: TMenuItem;
    MenuItem281: TMenuItem;
    MenuItem282: TMenuItem;
    MenuItem283: TMenuItem;
    MenuItem284: TMenuItem;
    MenuItem285: TMenuItem;
    MenuItem286: TMenuItem;
    MenuItem287: TMenuItem;
    MenuItem288: TMenuItem;
    MenuItem289: TMenuItem;
    MenuItem290: TMenuItem;
    MenuItem291: TMenuItem;
    MenuItem292: TMenuItem;
    mnuViewToolbarVideo: TMenuItem;
    mnuViewToolbarWaveform: TMenuItem;
    mnuViewToolbarEditor: TMenuItem;
    mnuViewToolbarMain: TMenuItem;
    MenuItem179: TMenuItem;
    MenuItem199: TMenuItem;
    MenuItem200: TMenuItem;
    MenuItem201: TMenuItem;
    MenuItem202: TMenuItem;
    MenuItem222: TMenuItem;
    MenuItem223: TMenuItem;
    MenuItem224: TMenuItem;
    MenuItem225: TMenuItem;
    MenuItem226: TMenuItem;
    MenuItem229: TMenuItem;
    MenuItem230: TMenuItem;
    MenuItem231: TMenuItem;
    MenuItem232: TMenuItem;
    MenuItem293: TMenuItem;
    MenuItem294: TMenuItem;
    MenuItem295: TMenuItem;
    MenuItem234: TMenuItem;
    MenuItem235: TMenuItem;
    MenuItem236: TMenuItem;
    MenuItem237: TMenuItem;
    MenuItem238: TMenuItem;
    MenuItem239: TMenuItem;
    MenuItem240: TMenuItem;
    MenuItem241: TMenuItem;
    MenuItem242: TMenuItem;
    MenuItem243: TMenuItem;
    MenuItem244: TMenuItem;
    MenuItem245: TMenuItem;
    MenuItem246: TMenuItem;
    MenuItem247: TMenuItem;
    MenuItem248: TMenuItem;
    MenuItem249: TMenuItem;
    MenuItem250: TMenuItem;
    MenuItem251: TMenuItem;
    MenuItem252: TMenuItem;
    MenuItem253: TMenuItem;
    MenuItem254: TMenuItem;
    MenuItem255: TMenuItem;
    MenuItem256: TMenuItem;
    MenuItem257: TMenuItem;
    MenuItem258: TMenuItem;
    MenuItem259: TMenuItem;
    MenuItem260: TMenuItem;
    MenuItem261: TMenuItem;
    MenuItem262: TMenuItem;
    MenuItem263: TMenuItem;
    MenuItem264: TMenuItem;
    MenuItem265: TMenuItem;
    MenuItem266: TMenuItem;
    mnuVideoPopupAR: TMenuItem;
    mnuVideoPopupAS: TMenuItem;
    mnuVideoPopupAC: TMenuItem;
    mnuVideoPopupSA: TMenuItem;
    mnuVideoSafeArea: TMenuItem;
    mnuVideoSafeAreaNone: TMenuItem;
    mnuVideoSafeAreaEBU: TMenuItem;
    mnuVideoSafeAreaClassic: TMenuItem;
    actSafeAreaNone: TAction;
    actSafeAreaEBU: TAction;
    actSafeAreaClassic: TAction;
    mnuVideoPopupAF: TMenuItem;
    mnuVideoPopupVF: TMenuItem;
    MenuItem56: TMenuItem;
    mnuVSTVideo: TMenuItem;
    mnuTextEffects: TMenuItem;
    mnuWAVEShowThumbnails: TMenuItem;
    mnuWAVEShowSpectrogram: TMenuItem;
    mnuWAVERegenerateThumbnails: TMenuItem;
    mnuViewShowThumbnails: TMenuItem;
    mnuViewShowSpectrogram: TMenuItem;
    popCoolBarWaveform: TPopupMenu;
    popCoolBarEditor: TPopupMenu;
    popCoolBarVideo: TPopupMenu;
    popDictionaries: TPopupMenu;
    sbrVolume: TUWSeekBar;
    Separator50: TMenuItem;
    Separator57: TMenuItem;
    MenuItem233: TMenuItem;
    mnuTextWords: TMenuItem;
    mnuTextLines: TMenuItem;
    MenuItem215: TMenuItem;
    MenuItem216: TMenuItem;
    MenuItem217: TMenuItem;
    mnuVideoAspectRatio: TMenuItem;
    mnuVideoAutoCrop: TMenuItem;
    MenuItem218: TMenuItem;
    MenuItem219: TMenuItem;
    MenuItem220: TMenuItem;
    MenuItem221: TMenuItem;
    mnuWorkspaceLayout: TMenuItem;
    MenuItem137: TMenuItem;
    MenuItem138: TMenuItem;
    MenuItem139: TMenuItem;
    MenuItem140: TMenuItem;
    MenuItem141: TMenuItem;
    MenuItem142: TMenuItem;
    MenuItem143: TMenuItem;
    MenuItem144: TMenuItem;
    MenuItem145: TMenuItem;
    MenuItem146: TMenuItem;
    MenuItem147: TMenuItem;
    mnuFileExportForced: TMenuItem;
    mnuEditForced: TMenuItem;
    mnuVSTForced: TMenuItem;
    MenuItem148: TMenuItem;
    MenuItem149: TMenuItem;
    MenuItem150: TMenuItem;
    MenuItem151: TMenuItem;
    MenuItem152: TMenuItem;
    MenuItem153: TMenuItem;
    MenuItem154: TMenuItem;
    MenuItem155: TMenuItem;
    MenuItem156: TMenuItem;
    MenuItem161: TMenuItem;
    MenuItem162: TMenuItem;
    MenuItem163: TMenuItem;
    MenuItem164: TMenuItem;
    MenuItem166: TMenuItem;
    MenuItem167: TMenuItem;
    MenuItem168: TMenuItem;
    MenuItem169: TMenuItem;
    MenuItem170: TMenuItem;
    MenuItem171: TMenuItem;
    MenuItem172: TMenuItem;
    MenuItem297: TMenuItem;
    MenuItem173: TMenuItem;
    MenuItem174: TMenuItem;
    MenuItem175: TMenuItem;
    MenuItem176: TMenuItem;
    MenuItem177: TMenuItem;
    MenuItem178: TMenuItem;
    MenuItem180: TMenuItem;
    MenuItem181: TMenuItem;
    MenuItem182: TMenuItem;
    MenuItem183: TMenuItem;
    MenuItem184: TMenuItem;
    MenuItem185: TMenuItem;
    MenuItem186: TMenuItem;
    MenuItem187: TMenuItem;
    MenuItem188: TMenuItem;
    MenuItem189: TMenuItem;
    MenuItem190: TMenuItem;
    MenuItem191: TMenuItem;
    MenuItem192: TMenuItem;
    MenuItem194: TMenuItem;
    MenuItem195: TMenuItem;
    MenuItem196: TMenuItem;
    MenuItem197: TMenuItem;
    MenuItem198: TMenuItem;
    MenuItem203: TMenuItem;
    MenuItem204: TMenuItem;
    MenuItem205: TMenuItem;
    MenuItem206: TMenuItem;
    MenuItem207: TMenuItem;
    MenuItem208: TMenuItem;
    MenuItem209: TMenuItem;
    MenuItem210: TMenuItem;
    MenuItem211: TMenuItem;
    MenuItem212: TMenuItem;
    MenuItem213: TMenuItem;
    MenuItem214: TMenuItem;
    mnuVideoVideoFilters: TMenuItem;
    mnuVideoAudioFilters: TMenuItem;
    mnuMemoInsertUnicodeControlChar: TMenuItem;
    mnuVSTFormat: TMenuItem;
    mnuMemoFormat: TMenuItem;
    mnuFormatProperties: TMenuItem;
    mnuStyles: TMenuItem;
    mnuCheckForUpdates: TMenuItem;
    MenuItem17: TMenuItem;
    MenuItem38: TMenuItem;
    MenuItem52: TMenuItem;
    MenuItem69: TMenuItem;
    MenuItem70: TMenuItem;
    mnuAudioSyncTimings: TMenuItem;
    mnuAudioSyncVideo: TMenuItem;
    mnuSelect: TMenuItem;
    mnuViewToolbars: TMenuItem;
    mnuVideoVolume: TMenuItem;
    mnuToolsTerminology: TMenuItem;
    mnuMemoInsertSymbol: TMenuItem;
    mnuEditInsertChar: TMenuItem;
    MenuItem8: TMenuItem;
    mnuAbout: TMenuItem;
    mnuOpenCrashLog: TMenuItem;
    mnuCopyDiagnosticInfo: TMenuItem;
    mnuResetSettings: TMenuItem;
    mnuHelpSeparator2: TMenuItem;
    MenuItem110: TMenuItem;
    MenuItem111: TMenuItem;
    mnuSettings: TMenuItem;
    MenuItem113: TMenuItem;
    MenuItem114: TMenuItem;
    MenuItem115: TMenuItem;
    MenuItem124: TMenuItem;
    MenuItem125: TMenuItem;
    mnuTranscriptionInsertTime: TMenuItem;
    MenuItem126: TMenuItem;
    mnuFileImportPlainText: TMenuItem;
    mnuFileImportFromVideo: TMenuItem;
    MenuItem127: TMenuItem;
    MenuItem128: TMenuItem;
    MenuItem129: TMenuItem;
    MenuItem130: TMenuItem;
    MenuItem131: TMenuItem;
    MenuItem132: TMenuItem;
    MenuItem133: TMenuItem;
    mnuFileImport: TMenuItem;
    mnuFileExport: TMenuItem;
    mnuViewWindows: TMenuItem;
    MenuItem24: TMenuItem;
    MenuItem25: TMenuItem;
    mnuToolsTranslationMemory: TMenuItem;
    mnuToolsTMAddAll: TMenuItem;
    mnuToolsTMSep: TMenuItem;
    mnuToolsTMSaveCopy: TMenuItem;
    mnuToolsTMOpenFolder: TMenuItem;
    MenuItem116: TMenuItem;
    mnuToolsAIReview: TMenuItem;
    MenuItem117: TMenuItem;
    MenuItem118: TMenuItem;
    MenuItem119: TMenuItem;
    MenuItem120: TMenuItem;
    MenuItem121: TMenuItem;
    MenuItem122: TMenuItem;
    MenuItem123: TMenuItem;
    mnuEditFormat: TMenuItem;
    mnuAddNote: TMenuItem;
    mnuFileMRU: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem13: TMenuItem;
    MenuItem14: TMenuItem;
    MenuItem15: TMenuItem;
    MenuItem16: TMenuItem;
    MenuItem18: TMenuItem;
    MenuItem19: TMenuItem;
    MenuItem20: TMenuItem;
    MenuItem21: TMenuItem;
    MenuItem22: TMenuItem;
    MenuItem23: TMenuItem;
    MenuItem26: TMenuItem;
    MenuItem27: TMenuItem;
    MenuItem28: TMenuItem;
    MenuItem29: TMenuItem;
    MenuItem30: TMenuItem;
    MenuItem31: TMenuItem;
    MenuItem33: TMenuItem;
    MenuItem34: TMenuItem;
    MenuItem35: TMenuItem;
    MenuItem36: TMenuItem;
    MenuItem37: TMenuItem;
    MenuItem39: TMenuItem;
    MenuItem40: TMenuItem;
    MenuItem41: TMenuItem;
    MenuItem42: TMenuItem;
    MenuItem43: TMenuItem;
    MenuItem44: TMenuItem;
    MenuItem45: TMenuItem;
    MenuItem46: TMenuItem;
    MenuItem47: TMenuItem;
    MenuItem48: TMenuItem;
    MenuItem49: TMenuItem;
    MenuItem50: TMenuItem;
    MenuItem51: TMenuItem;
    MenuItem53: TMenuItem;
    MenuItem54: TMenuItem;
    MenuItem55: TMenuItem;
    MenuItem57: TMenuItem;
    MenuItem58: TMenuItem;
    MenuItem59: TMenuItem;
    MenuItem60: TMenuItem;
    MenuItem61: TMenuItem;
    MenuItem62: TMenuItem;
    MenuItem63: TMenuItem;
    MenuItem64: TMenuItem;
    MenuItem65: TMenuItem;
    MenuItem66: TMenuItem;
    MenuItem67: TMenuItem;
    MenuItem68: TMenuItem;
    MenuItem71: TMenuItem;
    MenuItem72: TMenuItem;
    MenuItem73: TMenuItem;
    MenuItem74: TMenuItem;
    MenuItem75: TMenuItem;
    MenuItem76: TMenuItem;
    MenuItem77: TMenuItem;
    MenuItem78: TMenuItem;
    MenuItem79: TMenuItem;
    MenuItem80: TMenuItem;
    MenuItem81: TMenuItem;
    MenuItem82: TMenuItem;
    MenuItem83: TMenuItem;
    MenuItem84: TMenuItem;
    MenuItem85: TMenuItem;
    MenuItem86: TMenuItem;
    MenuItem87: TMenuItem;
    MenuItem88: TMenuItem;
    MenuItem89: TMenuItem;
    MenuItem90: TMenuItem;
    MenuItem91: TMenuItem;
    MenuItem92: TMenuItem;
    MenuItem93: TMenuItem;
    MenuItem94: TMenuItem;
    MenuItem95: TMenuItem;
    MenuItem96: TMenuItem;
    MenuItem97: TMenuItem;
    MenuItem98: TMenuItem;
    MenuItem99: TMenuItem;
    mnuHunspellSeparator: TMenuItem;
    mnuViewColumns: TMenuItem;
    mnuEditTimingsExtend: TMenuItem;
    mnuEditTimingsEndCue: TMenuItem;
    mnuEditEntries: TMenuItem;
    mnuEditRTL: TMenuItem;
    mnuEditTexts: TMenuItem;
    mnuEditTimings: TMenuItem;
    mnuVideoPlayback: TMenuItem;
    mnuVideoAudioStream: TMenuItem;
    mnuVideoAudioChannel: TMenuItem;
    mnuVideoAudioChannelBoth: TMenuItem;
    mnuVideoAudioChannelLeft: TMenuItem;
    mnuVideoAudioChannelRight: TMenuItem;
    mnuVideoSubtitles: TMenuItem;
    MenuItem32: TMenuItem;
    popLoopCount: TPopupMenu;
    popMemo: TPopupMenu;
    mnuSetupWizard: TMenuItem;
    popTimeEdit: TPopupMenu;
    mnuTimeEditCopy: TMenuItem;
    mnuTimeEditPaste: TMenuItem;
    popTranscription: TPopupMenu;
    popSilentZones: TPopupMenu;
    popCoolBarMain: TPopupMenu;
    popWAVE: TPopupMenu;
    popVideo: TPopupMenu;
    popVST: TPopupMenu;
    popVSTHeader: TPopupMenu;
    Separator10: TMenuItem;
    Separator11: TMenuItem;
    Separator12: TMenuItem;
    Separator13: TMenuItem;
    Separator14: TMenuItem;
    Separator15: TMenuItem;
    Separator16: TMenuItem;
    Separator17: TMenuItem;
    Separator19: TMenuItem;
    Separator20: TMenuItem;
    Separator21: TMenuItem;
    Separator22: TMenuItem;
    mnuNoteSeparator: TMenuItem;
    Separator23: TMenuItem;
    Separator25: TMenuItem;
    Separator26: TMenuItem;
    Separator27: TMenuItem;
    Separator28: TMenuItem;
    Separator29: TMenuItem;
    Separator30: TMenuItem;
    Separator31: TMenuItem;
    Separator32: TMenuItem;
    Separator33: TMenuItem;
    Separator34: TMenuItem;
    Separator35: TMenuItem;
    Separator36: TMenuItem;
    Separator37: TMenuItem;
    Separator38: TMenuItem;
    Separator39: TMenuItem;
    Separator40: TMenuItem;
    Separator41: TMenuItem;
    Separator61: TMenuItem;
    Separator42: TMenuItem;
    Separator43: TMenuItem;
    Separator44: TMenuItem;
    Separator45: TMenuItem;
    Separator46: TMenuItem;
    mnuHelpSeparator: TMenuItem;
    Separator47: TMenuItem;
    Separator48: TMenuItem;
    Separator49: TMenuItem;
    Separator51: TMenuItem;
    Separator52: TMenuItem;
    Separator53: TMenuItem;
    Separator54: TMenuItem;
    Separator55: TMenuItem;
    Separator56: TMenuItem;
    Separator59: TMenuItem;
    Separator60: TMenuItem;
    Separator8: TMenuItem;
    Separator9: TMenuItem;
    Separator7: TMenuItem;
    Separator6: TMenuItem;
    Separator5: TMenuItem;
    Separator4: TMenuItem;
    Separator3: TMenuItem;
    Separator2: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    mnuExit: TMenuItem;
    MenuItem9: TMenuItem;
    Separator1: TMenuItem;
    mnuFile: TMenuItem;
    mnuEdit: TMenuItem;
    mnuFind: TMenuItem;
    mnuTools: TMenuItem;
    mnuView: TMenuItem;
    mnuVideo: TMenuItem;
    mnuHelp: TMenuItem;
    mmoSourceView: TMemo;
    mmoText: TUWMemo;
    mmoTranslation: TUWMemo;
    MPV: TMPVPlayer;
    popDropInsert: TPopupMenu;
    popMRU: TPopupMenu;
    popPlayRate: TPopupMenu;
    SplitterVideo: TSplitter;
    SplitterWaveform: TSplitter;
    SplitterEditor: TSplitter;
    StatusBar: TUWStatusBar;
    tedFinal: TUWTimeEdit;
    tedDuration: TUWTimeEdit;
    tedPause: TUWTimeEdit;
    tedInitial: TUWTimeEdit;
    TimerStatus: TTimer;
    TimerAutoBackup: TTimer;
    TimerPlayback: TTimer;
    tlb24: TToolButton;
    tlb25: TToolButton;
    tlb26: TToolButton;
    tlb27: TToolButton;
    tlb28: TToolButton;
    tlb34: TToolButton;
    tlb35: TToolButton;
    tlb36: TToolButton;
    tlb40: TToolButton;
    tlb41: TToolButton;
    tlb42: TToolButton;
    tlb43: TToolButton;
    tlb44: TToolButton;
    tlb45: TToolButton;
    tlb46: TToolButton;
    tlb47: TToolButton;
    tlb48: TToolButton;
    tlb49: TToolButton;
    tlb50: TToolButton;
    tlb51: TToolButton;
    tlb52: TToolButton;
    tlb53: TToolButton;
    tlb54: TToolButton;
    tlb55: TToolButton;
    tlbdiv11: TToolButton;
    tlbdiv12: TToolButton;
    tlbdiv13: TToolButton;
    tlbdiv14: TToolButton;
    tlbdiv7: TToolButton;
    tlbValidate: TToolButton;
    ToolBarEditorLines: TToolBar;
    ToolBarEditorFormat: TToolBar;
    ToolBarEditorAlignment: TToolBar;
    ToolBarEditorEntry: TToolBar;
    ToolBarEditorWords: TToolBar;
    ToolBarEncoding: TToolBar;
    ToolBarFPS: TToolBar;
    ToolBarFormat: TToolBar;
    ToolBarEditorBasic: TToolBar;
    ToolBarMainEntry: TToolBar;
    ToolBarMainView: TToolBar;
    ToolBarMainFile2: TToolBar;
    ToolBarMainGeneral: TToolBar;
    ToolBarVideoControls: TToolBar;
    ToolBarMainFile: TToolBar;
    tlb0: TToolButton;
    LayoutWaveform: TUWLayout;
    LayoutVideo: TUWLayout;
    LayoutVideoClient: TUWLayout;
    tlb1: TToolButton;
    etlb0: TToolButton;
    etlb1: TToolButton;
    tlb2: TToolButton;
    edtQuickAction: TUWEditAction;
    ToolBarVideoOther: TToolBar;
    ToolBarVideoEntry: TToolBar;
    ToolBarVideoVolume: TToolBar;
    ToolBarWaveformControls: TToolBar;
    ToolBarWaveformEntry: TToolBar;
    ToolBarWaveformOther: TToolBar;
    ToolBarWaveformZoom: TToolBar;
    ToolBarWaveformShotchanges: TToolBar;
    ToolButton1: TToolButton;
    ToolButton2: TToolButton;
    ToolButton3: TToolButton;
    ToolButton4: TToolButton;
    ToolButton5: TToolButton;
    ToolButton6: TToolButton;
    LayoutEditorMemo: TUWLayout;
    tlb3: TToolButton;
    vtlb14: TToolButton;
    vtlb15: TToolButton;
    vtlb16: TToolButton;
    vtlb24: TToolButton;
    vtlb25: TToolButton;
    vtlb26: TToolButton;
    vtlb27: TToolButton;
    wtlb0: TToolButton;
    wtlb1: TToolButton;
    wtlb15: TToolButton;
    vtlb0: TToolButton;
    vtlb1: TToolButton;
    vtlb4: TToolButton;
    vtlb5: TToolButton;
    vtlb6: TToolButton;
    vtlb7: TToolButton;
    tlb19: TToolButton;
    tlb20: TToolButton;
    LayoutEditorClient: TUWLayout;
    sbrSeek: TUWSeekBar;
    VST: TLazVirtualStringTree;
    WAVE: TUWWaveformDisplayer;
    wtlb2: TToolButton;
    wtlb27: TToolButton;
    wtlb28: TToolButton;
    wtlb29: TToolButton;
    wtlb3: TToolButton;
    wtlb42: TToolButton;
    wtlb44: TToolButton;
    wtlb46: TToolButton;
    // formMain
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormDropFiles(Sender: TObject; const FileNames: array of string);
    procedure FormResize(Sender: TObject);
    procedure FormShortCut(var Msg: TLMKey; var Handled: Boolean);
    procedure FormShow(Sender: TObject);
    procedure LayoutVSTResize(Sender: TObject);
    procedure MenuItem291Click(Sender: TObject);
    procedure StatusBarMouseMove(Sender: TObject; Shift: TShiftState; X,
      Y: Integer);
    procedure StatusBarMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure tedTimeChange(Sender: TObject; const NewTime: Cardinal);
    procedure UndoChanged(const ChangeType: TUndoChangeType);
    procedure mmoTextChange(Sender: TObject);
    procedure mmoTextUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
    procedure mmoSourceViewChange(Sender: TObject);
    procedure cboInputFPSSelect(Sender: TObject);
    procedure cboFPSKeyPress(Sender: TObject; var Key: char);
    procedure cboFPSSelect(Sender: TObject);
    procedure cboFormatSelect(Sender: TObject);
    procedure mnuViewPropertiesClick(Sender: TObject);
    procedure mnuViewPropertyItemClick(Sender: TObject);
    procedure cboActorChange(Sender: TObject);
    procedure cboActorKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure edtQuickActionClickAction(Sender: TObject; const AAction: TAction);
    procedure MRUItemClick(Sender: TObject);
    procedure MRUOnChange(Sender: TObject);
    procedure PlayRateClick(Sender: TObject);
    procedure LoopCountClick(Sender: TObject);
    procedure DoAudioTrackSet(Sender: TObject);
    procedure DoHunspellItemClick(Sender: TObject);
    procedure DoDictionaryItemClick(Sender: TObject);
    procedure DoAddDictionaryClick(Sender: TObject);
    procedure DoUnicodeSymbolClick(Sender: TObject);
    procedure DoInsertUnicodeChar(const C: TUTF8Char);
    procedure DoSilentZoneClick(Sender: TObject);
    procedure DoMemoPopup(Sender: TObject);
    procedure DoVSTPopup(Sender: TObject);
    procedure DoTranscriptionPopup(Sender: TObject);
    procedure DoWAVEPopup(Sender: TObject);
    procedure DoVideoPopup(Sender: TObject);
    procedure DoAutoBackupTimer(Sender: TObject);
    procedure DoStatusTimer(Sender: TObject);
    {$IFDEF WINDOWS}
    procedure DoPopupQuickActionList(Sender: TObject);
    {$ENDIF}
    {$IFDEF UNIX}
    procedure DoSaveDialogTypeChange(Sender: TObject);
    {$ENDIF}
    // TMX
    procedure TMXOnFindFinished(Sender: TObject; const ACount: Integer);
    // TBX
    procedure TBXOnFindFinished(Sender: TObject; const ACount: Integer);
    // Memo (ATSynEdit)
    procedure MemoClickLink(Sender: TObject; const ALink: String);
    procedure MemoContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
    procedure MemoChange(Sender: TObject);
    // formMain_VST
    procedure VSTDrawInitialize(const ADrawMode: TVSTDrawMode);
    procedure VSTDrawErrors(TargetCanvas: TCanvas; CellRect: TRect; AIndex: Integer; AX: Integer = 4; AW: Integer = 18; ALeftMargin: Integer = 4; ABottomMargin: Integer = 18);
    procedure VSTDrawValidateIcon(TargetCanvas: TCanvas; CellRect: TRect; AX, AY, AIndex: Integer);
    procedure VSTFocusChanged(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex);
    procedure VSTGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure VSTBeforeCellPaint(Sender: TBaseVirtualTree;
      TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
      CellPaintMode: TVTCellPaintMode; CellRect: TRect; var ContentRect: TRect);
    procedure VSTAfterItemPaint(Sender: TBaseVirtualTree;
      TargetCanvas: TCanvas; Node: PVirtualNode; const ItemRect: TRect);
    procedure VSTDrawText(Sender: TBaseVirtualTree; TargetCanvas: TCanvas;
      Node: PVirtualNode; Column: TColumnIndex; const CellText: String;
      const CellRect: TRect; var DefaultDraw: Boolean);
    procedure VSTBeforeCellPaint_Block(Sender: TBaseVirtualTree;
      TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
      CellPaintMode: TVTCellPaintMode; CellRect: TRect; var ContentRect: TRect);
    procedure VSTResize(Sender: TObject);
    procedure VSTHeaderDrawQueryElements(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; var Elements: THeaderPaintElements);
    procedure VSTAdvancedHeaderDraw(Sender: TVTHeader;
      var PaintInfo: THeaderPaintInfo; const Elements: THeaderPaintElements);
    procedure VSTGetHint(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; var LineBreakStyle: TVTTooltipLineBreakStyle;
      var HintText: String);
    procedure VSTDblClick(Sender: TObject);
    procedure VSTContextPopup(Sender: TObject; MousePos: TPoint;
      var Handled: Boolean);
    procedure WAVEContextPopup(Sender: TObject; MousePos: TPoint;
      var Handled: Boolean);
    // formMain_WAVE
    procedure WAVESelectedSubtitleItem(Sender: TObject; const Index: Integer;
      const SubtitleItem: TUWSubtitleItem; const IsDynamic: Boolean);
    procedure WAVESelectedSubtitleItemChange(Sender: TObject);
    procedure WAVESelectedSubtitleItemChanged(Sender: TObject;
      const Index: Integer; const OldInitialTime, OldFinalTime: Integer;
      const NeedSort: Boolean);
    procedure WAVESelectionChange(Sender: TObject);
    procedure WAVEClick(Sender: TObject);
    procedure WAVETimeLineClick(Sender: TObject; const Time: Integer);
    procedure WAVESubtitleItemToggle(Sender: TObject; const Index: Integer);
    procedure WAVESubtitleItemsMoved(Sender: TObject; const Items: TMovedSubtitleItems);
    procedure WAVESubtitleItemsEdgeChanged(Sender: TObject; const Items: TMovedSubtitleItems);
    procedure WAVESubtitleItemRangeSelect(Sender: TObject; const Index: Integer);
    procedure VSTChange(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure VSTSelectionChanged(Data: PtrInt);
    procedure UpdateWAVEMultiSelection;
    procedure SelectFocusedEntryInWAVE;
    procedure GoToNextShotChange(const APrevious: Boolean = False);
    procedure DetectDialogSegments;
    procedure GenerateThumbnails;
    procedure FreeThumbnails;
    procedure DoThumbnailReady(Sender: TObject; const ATimeMS: Integer; const AFileName: String);
    procedure DoThumbnailsDone(Sender: TObject);
    procedure WAVESceneChangeListChange(Sender: TObject);
    procedure WAVESceneChangeHover(Sender: TObject; const AIndex, ATimeMS, X: Integer);
    procedure DoShotPreviewReady(Sender: TObject; const ATimeMS: Integer; const AFileName: String);
    procedure DoShotPreviewDone(Sender: TObject);
    procedure HideShotPreview;
    procedure FocusMemoForNewEntry;
    procedure WAVEDynamicEditTime(Sender: TObject; const Time: Integer);
    procedure WAVEDynamicEditEnd(Sender: TObject);
    procedure DragPreviewTimerTimer(Sender: TObject);
    procedure WAVEKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure VSTKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    function DoTimelineListKey(const Key: Word; const Shift: TShiftState; const AFromTimeline: Boolean): Boolean;
    procedure MemoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure KeySelectEntry(const AIndex: Integer; const AExtend: Boolean);
    // formMain_MPV
    procedure MPVClick(Sender: TObject);
    procedure MPVEndFile(ASender: TObject; AReason, AError: Integer);
    procedure DoMPVLoadError(Data: PtrInt);
    procedure ShowURLLoadError(const AURL: String);
    procedure URLErrorLinkClick(Sender: TObject);
    procedure DoAutoExtractWaveform(Data: PtrInt);
    procedure DoCheckRoundTimesOnLoad(Data: PtrInt);
    procedure MPVStartFile(Sender: TObject);
    procedure MPVFileLoaded(Sender: TObject);
    procedure MPVPause(Sender: TObject);
    procedure MPVPlay(Sender: TObject);
    procedure MPVStop(Sender: TObject);
    procedure MPVTracksReconfigured(Sender: TObject);
    procedure MPVTimeChanged(ASender: TObject; AParam: Integer);
    procedure MPVDoTimeChanged(const Time: Integer);
    procedure MPVMouseWheelDown(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; var Handled: Boolean);
    procedure MPVMouseWheelUp(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; var Handled: Boolean);
    procedure DoPlaybackTimer(Sender: TObject);
    procedure sbrSeekMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure sbrSeekMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure sbrSeekMouseLeave(Sender: TObject);
    procedure sbrSeekMouseMove(Sender: TObject; Shift: TShiftState; X,
      Y: Integer);
    procedure sbrSeekDragPreview(const APos: Integer; const AForce: Boolean = False);
    procedure sbrSeekDragFlush(const AForce: Boolean = False);
    procedure sbrSeekDragTimer(Sender: TObject);
    procedure sbrVolumeChange(Sender: TObject);
    // formMain_Actions
    procedure actAboutExecute(Sender: TObject);
    procedure actOpenCrashLogExecute(Sender: TObject);
    procedure actCopyDiagnosticInfoExecute(Sender: TObject);
    procedure actResetSettingsExecute(Sender: TObject);
    procedure actHelpExecute(Sender: TObject);
    procedure actCheckForUpdatesExecute(Sender: TObject);
    procedure actSetupWizardExecute(Sender: TObject);
    procedure actListModeExecute(Sender: TObject);
    procedure actSourceModeExecute(Sender: TObject);
    procedure actTranscriptionModeExecute(Sender: TObject);
    procedure actTranslatorModeExecute(Sender: TObject);
    procedure actVideoPreviewExecute(Sender: TObject);
    procedure actTimelineExecute(Sender: TObject);
    procedure actNewSubtitleExecute(Sender: TObject);
    procedure actLoadSubtitleExecute(Sender: TObject);
    procedure actLoadTranslationExecute(Sender: TObject);
    procedure actSaveSubtitleExecute(Sender: TObject);
    procedure actSaveSubtitleAsExecute(Sender: TObject);
    procedure actSaveTranslationExecute(Sender: TObject);
    procedure actSaveTranslationAsExecute(Sender: TObject);
    procedure actCloseAppExecute(Sender: TObject);
    procedure actCloseSubtitleExecute(Sender: TObject);
    procedure actUndoExecute(Sender: TObject);
    procedure actRedoExecute(Sender: TObject);
    procedure actCutExecute(Sender: TObject);
    procedure actCopyExecute(Sender: TObject);
    procedure actPasteExecute(Sender: TObject);
    procedure actPasteTextsExecute(Sender: TObject);
    procedure actPasteTranslationsExecute(Sender: TObject);
    procedure actPasteAsTranslationsExecute(Sender: TObject);
    procedure actPasteTimesExecute(Sender: TObject);
    procedure actCopyVideoPosToClipboardExecute(Sender: TObject);
    procedure actInsertEntryBeforeExecute(Sender: TObject);
    procedure actInsertEntryExecute(Sender: TObject);
    procedure actDeleteEntryExecute(Sender: TObject);
    procedure actFramesModeExecute(Sender: TObject);
    procedure actTimeModeExecute(Sender: TObject);
    procedure actUnDockVideoExecute(Sender: TObject);
    procedure actUnDockWaveformExecute(Sender: TObject);
    procedure actShowActorOnPreviewExecute(Sender: TObject);
    procedure actPreviousSubtitleExecute(Sender: TObject);
    procedure actNextSubtitleExecute(Sender: TObject);
    procedure actFontBoldExecute(Sender: TObject);
    procedure actFontItalicExecute(Sender: TObject);
    procedure actFontUnderlineExecute(Sender: TObject);
    procedure actFontStrikeoutExecute(Sender: TObject);
    procedure actFontClearExecute(Sender: TObject);
    procedure actFontColorDlgExecute(Sender: TObject);
    procedure actFontColorExecute(Sender: TObject);
    procedure actAddQuotationMarksExecute(Sender: TObject);
    procedure actAlignToLeftExecute(Sender: TObject);
    procedure actAlignToCenterExecute(Sender: TObject);
    procedure actAlignToRightExecute(Sender: TObject);
    procedure actAlignToNoneExecute(Sender: TObject);
    procedure actVAlignToBottomExecute(Sender: TObject);
    procedure actVAlignToMiddleExecute(Sender: TObject);
    procedure actVAlignToTopExecute(Sender: TObject);
    procedure actMediaPlayExecute(Sender: TObject);
    procedure actMediaStopExecute(Sender: TObject);
    procedure actMediaAutoScrollExecute(Sender: TObject);
    procedure actMediaChangePlayRateExecute(Sender: TObject);
    procedure actMediaRewindExecute(Sender: TObject);
    procedure actMediaForwardExecute(Sender: TObject);
    procedure actMediaPreviousFrameExecute(Sender: TObject);
    procedure actMediaNextFrameExecute(Sender: TObject);
    procedure actMediaBack1SecExecute(Sender: TObject);
    procedure actMediaForward1SecExecute(Sender: TObject);
    procedure actMediaBack1MinExecute(Sender: TObject);
    procedure actMediaForward1MinExecute(Sender: TObject);
    procedure actMediaMoveSubtitleEntryExecute(Sender: TObject);
    procedure actMediaSetInitialTimeExecute(Sender: TObject);
    procedure actMediaSetFinalTimeExecute(Sender: TObject);
    procedure actMediaStartSubtitleEntryExecute(Sender: TObject);
    procedure actMediaEndSubtitleEntryExecute(Sender: TObject);
    procedure actMediaPlaySelectionExecute(Sender: TObject);
    procedure actMediaPlayFromSelectionExecute(Sender: TObject);
    procedure actMediaPlayBeforeSelectionExecute(Sender: TObject);
    procedure actMediaPlayAfterSelectionExecute(Sender: TObject);
    procedure actMediaAddEntryExecute(Sender: TObject);
    procedure actMediaDeleteEntryExecute(Sender: TObject);
    procedure actMediaSplitEntryAtCursorPositionExecute(Sender: TObject);
    procedure actMediaZoomInExecute(Sender: TObject);
    procedure actMediaZoomOutExecute(Sender: TObject);
    procedure actMediaZoomSelectionExecute(Sender: TObject);
    procedure actGoToNextEntryAndPlayExecute(Sender: TObject);
    procedure actGoToPreviousEntryAndPlayExecute(Sender: TObject);
    procedure actGoToCurrentEntryFinalTimeExecute(Sender: TObject);
    procedure actGoToCurrentEntryInitialTimeExecute(Sender: TObject);
    procedure actPlayCurrentEntryExecute(Sender: TObject);
    procedure actCombineEntriesExecute(Sender: TObject);
    procedure actAutoBreakEntryExecute(Sender: TObject);
    procedure actSelectAllExecute(Sender: TObject);
    procedure actInvertSelectionExecute(Sender: TObject);
    procedure actSelectCurrentToBeginningExecute(Sender: TObject);
    procedure actSelectCurrentToEndExecute(Sender: TObject);
    procedure actModifySelectionExecute(Sender: TObject);
    procedure actLoadMediaExecute(Sender: TObject);
    procedure actCloseMediaExecute(Sender: TObject);
    procedure actFindExecute(Sender: TObject);
    procedure actFindNextExecute(Sender: TObject);
    procedure actFindPreviousExecute(Sender: TObject);
    procedure actReplaceExecute(Sender: TObject);
    procedure actMultipleReplaceExecute(Sender: TObject);
    procedure actGoToExecute(Sender: TObject);
    procedure actDurationLimitsExecute(Sender: TObject);
    procedure actAutomaticDurationExecute(Sender: TObject);
    procedure actTimeExpanderExecute(Sender: TObject);
    procedure actSetDelayExecute(Sender: TObject);
    procedure actShiftTimesExecute(Sender: TObject);
    procedure actAudioSyncExecute(Sender: TObject);
    procedure actShiftTimeMoreExecute(Sender: TObject);
    procedure actShiftTimeLessExecute(Sender: TObject);
    procedure actConvertCaseExecute(Sender: TObject);
    procedure actUnbreakEntryExecute(Sender: TObject);
    procedure actReverseTextExecute(Sender: TObject);
    procedure actFixRTLPunctuationExecute(Sender: TObject);
    procedure actDivideEntryExecute(Sender: TObject);
    procedure actMarkEntryExecute(Sender: TObject);
    procedure actUnMarkEntryExecute(Sender: TObject);
    procedure actAdjustSubtitleExecute(Sender: TObject);
    procedure actJumpToNextMarkedExecute(Sender: TObject);
    procedure actJumpToPreviousMarkedExecute(Sender: TObject);
    procedure actJumpToNextNoteExecute(Sender: TObject);
    procedure actJumpToPreviousNoteExecute(Sender: TObject);
    procedure actEndCueAddOneFrameExecute(Sender: TObject);
    procedure actEndCueSubtractOneFrameExecute(Sender: TObject);
    procedure actRoundTimesExecute(Sender: TObject);
    procedure actReadTimingsFromFileExecute(Sender: TObject);
    procedure actReadTextsFromFileExecute(Sender: TObject);
    procedure actExtendLengthToNextExecute(Sender: TObject);
    procedure actExtendLengthToPreviousExecute(Sender: TObject);
    procedure actExtendStartToShotChangeExecute(Sender: TObject);
    procedure actExtendEndToShotChangeExecute(Sender: TObject);
    procedure actExtendToShotChangeUpdate(Sender: TObject);
    procedure actJumpToShotChangeUpdate(Sender: TObject);
    procedure actDeleteShotChangeUpdate(Sender: TObject);
    procedure actEntryStateUpdate(Sender: TObject);
    procedure actExtendLengthUpdate(Sender: TObject);
    procedure actExportMarkedSubtitlesUpdate(Sender: TObject);
    procedure actExportForcedSubtitlesUpdate(Sender: TObject);
    procedure actForcedEntryUpdate(Sender: TObject);
    procedure actEntriesCaptionUpdate(Sender: TObject);
    procedure mnuEditTextsClick(Sender: TObject);
    function CanRemoveLeadingHyphens: Boolean;
    function EditOfOtherForm: TCustomEdit;
    function ActionsByValEnabled(const AAction: TBasicAction): Boolean;
    function FindNextShotChange(const APrevious: Boolean): Integer;
    function ShotChangesToDelete(out AStart, AStop: Integer): Integer;
    procedure actSetAutomaticDurationExecute(Sender: TObject);
    procedure actSetDefaultGapExecute(Sender: TObject);
    procedure actSetGappingExecute(Sender: TObject);
    procedure actSwapTextsExecute(Sender: TObject);
    procedure actShowColumnNumberExecute(Sender: TObject);
    procedure actShowColumnTimesExecute(Sender: TObject);
    procedure actShowColumnDurationExecute(Sender: TObject);
    procedure actShowColumnCPSExecute(Sender: TObject);
    procedure actShowColumnWPMExecute(Sender: TObject);
    procedure actShowColumnCPLExecute(Sender: TObject);
    procedure actShowColumnStyleAndActorExecute(Sender: TObject);
    procedure actWebReferenceExecute(Sender: TObject);
    procedure actSplitEntryAtPositionExecute(Sender: TObject);
    procedure actAddNoteExecute(Sender: TObject);
    procedure actLoadMediaFromURLExecute(Sender: TObject);
    procedure actTranslateExecute(Sender: TObject);
    procedure actWaveExtractExecute(Sender: TObject);
    procedure actSettingsExecute(Sender: TObject);
    procedure actFormatPropertiesExecute(Sender: TObject);
    procedure actRestoreBackupExecute(Sender: TObject);
    procedure actFixSubtitlesExecute(Sender: TObject);
    procedure actTranslationMemorySettingsExecute(Sender: TObject);
    procedure actTranslationMemoryListExecute(Sender: TObject);
    procedure actTranslationMemoryAddAllExecute(Sender: TObject);
    procedure actTranslationMemorySaveCopyExecute(Sender: TObject);
    procedure actTranslationMemoryOpenFolderExecute(Sender: TObject);
    procedure actTranslationMemoryExecute(Sender: TObject);
    procedure actTranslationMemoryCloseExecute(Sender: TObject);
    procedure actTM1Execute(Sender: TObject);
    procedure actTM2Execute(Sender: TObject);
    procedure actTM3Execute(Sender: TObject);
    procedure actValidateTMExecute(Sender: TObject);
    procedure actSpellCheckExecute(Sender: TObject);
    procedure actAIReviewExecute(Sender: TObject);
    procedure actInsertCurrentTimeExecute(Sender: TObject);
    procedure actLoadTranscriptionExecute(Sender: TObject);
    procedure actSaveTranscriptionExecute(Sender: TObject);
    procedure actGoToTimeExecute(Sender: TObject);
    procedure actShotChangesExecute(Sender: TObject);
    procedure actDolbyVisionExecute(Sender: TObject);
    procedure actAudioToTextExecute(Sender: TObject);
    procedure actBatchConvertExecute(Sender: TObject);
    procedure actQualityCheckExecute(Sender: TObject);
    procedure actCompareExecute(Sender: TObject);
    procedure actStatisticsExecute(Sender: TObject);
    procedure actInsertShotChangeExecute(Sender: TObject);
    procedure actInsertShotChangeUpdate(Sender: TObject);
    procedure actDeleteShotChangeExecute(Sender: TObject);
    procedure actJumpToNextShotChangeExecute(Sender: TObject);
    procedure actJumpToPrevShotChangeExecute(Sender: TObject);
    procedure actViewShotChangeExecute(Sender: TObject);
    procedure actCenterWaveformExecute(Sender: TObject);
    procedure actSetAsDefaultEncodingExecute(Sender: TObject);
    procedure actSetAsDefaultFormatExecute(Sender: TObject);
    procedure actDetectSilentZonesExecute(Sender: TObject);
    procedure actDetectDialogSegmentsExecute(Sender: TObject);
    procedure actShowThumbnailsExecute(Sender: TObject);
    procedure actShowSpectrogramExecute(Sender: TObject);
    procedure actRegenerateThumbnailsExecute(Sender: TObject);
    procedure actTBXExecute(Sender: TObject);
    procedure actTBXListExecute(Sender: TObject);
    procedure actTBXSettingsExecute(Sender: TObject);
    procedure actTBXCloseExecute(Sender: TObject);
    procedure actTBXEditExecute(Sender: TObject);
    procedure actExportMarkedSubtitlesExecute(Sender: TObject);
    procedure actExportForcedSubtitlesExecute(Sender: TObject);
    procedure actForcedEntryExecute(Sender: TObject);
    procedure actExportTextOnlyExecute(Sender: TObject);
    procedure actImportSubtitlesExecute(Sender: TObject);
    procedure actMediaSubSizeDecExecute(Sender: TObject);
    procedure actMediaSubSizeIncExecute(Sender: TObject);
    procedure actMediaVolumeDownExecute(Sender: TObject);
    procedure actMediaVolumeMuteExecute(Sender: TObject);
    procedure actMediaVolumeUpExecute(Sender: TObject);
    procedure actShowToolbarFileExecute(Sender: TObject);
    procedure actShowToolbarGeneralExecute(Sender: TObject);
    procedure actShowToolbarEntryExecute(Sender: TObject);
    procedure actShowToolbarViewExecute(Sender: TObject);
    procedure actShowToolbarFPSExecute(Sender: TObject);
    procedure actShowToolbarFormatExecute(Sender: TObject);
    procedure actShowToolbarEncodingExecute(Sender: TObject);
    procedure actShowToolbarQuickActionExecute(Sender: TObject);
    procedure actShowWaveformToolbarControlsExecute(Sender: TObject);
    procedure actShowWaveformToolbarEntryExecute(Sender: TObject);
    procedure actShowWaveformToolbarZoomExecute(Sender: TObject);
    procedure actShowWaveformToolbarShotchangesExecute(Sender: TObject);
    procedure actShowWaveformToolbarOtherExecute(Sender: TObject);
    procedure actShowEditorToolbarBasicExecute(Sender: TObject);
    procedure actShowEditorToolbarAlignmentExecute(Sender: TObject);
    procedure actShowEditorToolbarFormatExecute(Sender: TObject);
    procedure actShowEditorToolbarEntryExecute(Sender: TObject);
    procedure actShowEditorToolbarLinesExecute(Sender: TObject);
    procedure actShowEditorToolbarWordsExecute(Sender: TObject);
    procedure actShowVideoToolbarControlsExecute(Sender: TObject);
    procedure actShowVideoToolbarEntryExecute(Sender: TObject);
    procedure actShowVideoToolbarOtherExecute(Sender: TObject);
    procedure actShowVideoToolbarVolumeExecute(Sender: TObject);
    procedure actSortExecute(Sender: TObject);
    procedure actExportCustomTextFormatExecute(Sender: TObject);
    procedure actExportCustomImageFormatExecute(Sender: TObject);
    procedure actExportSUPExecute(Sender: TObject);
    procedure actImportSUPExecute(Sender: TObject);
    procedure actVideoOCRExecute(Sender: TObject);
    procedure actImportFromVideoExecute(Sender: TObject);
    procedure actImportPlainTextExecute(Sender: TObject);
    procedure actActorExecute(Sender: TObject);
    procedure actStylesExecute(Sender: TObject);
    procedure actLoadProjectExecute(Sender: TObject);
    procedure actSaveProjectExecute(Sender: TObject);
    procedure actSaveProjectAsExecute(Sender: TObject);
    procedure actWebPreviewExecute(Sender: TObject);
    procedure actScreenshotToFileExecute(Sender: TObject);
    procedure actRemoveLineFromEntryExecute(Sender: TObject);
    procedure actPushFirstLineToPreviousEntryExecute(Sender: TObject);
    procedure actPushLastLineToNextEntryExecute(Sender: TObject);
    procedure actPullLastLineFromPreviousEntryExecute(Sender: TObject);
    procedure actPullFirstLineFromNextEntryExecute(Sender: TObject);
    procedure actRemoveUnicodeControlCharsExecute(Sender: TObject);
    procedure actPushWordUpExecute(Sender: TObject);
    procedure actPushWordDownExecute(Sender: TObject);
    procedure actPushWordToPreviousEntryExecute(Sender: TObject);
    procedure actPushWordToNextEntryExecute(Sender: TObject);
    procedure actMergeWithNextExecute(Sender: TObject);
    procedure actMergeWithPreviousExecute(Sender: TObject);
    procedure actClearTextExecute(Sender: TObject);
    procedure actGenerateVideoExecute(Sender: TObject);
    procedure actEmbedSubtitlesExecute(Sender: TObject);
    procedure actGenerateBlankVideoExecute(Sender: TObject);
    procedure actUnicodeCtrlLRMExecute(Sender: TObject);
    procedure actUnicodeCtrlRLMExecute(Sender: TObject);
    procedure actUnicodeZWJExecute(Sender: TObject);
    procedure actUnicodeCtrlZWNJExecute(Sender: TObject);
    procedure actUnicodeCtrlLREExecute(Sender: TObject);
    procedure actUnicodeCtrlRLEExecute(Sender: TObject);
    procedure actUnicodeCtrlLROExecute(Sender: TObject);
    procedure actUnicodeCtrlRLOExecute(Sender: TObject);
    procedure actUnicodeCtrlPDFExecute(Sender: TObject);
    procedure actVideoFilterBlurExecute(Sender: TObject);
    procedure actVideoFilterEdgeEnhanceExecute(Sender: TObject);
    procedure actVideoFilterEmbossExecute(Sender: TObject);
    procedure actVideoFilterHFlipExecute(Sender: TObject);
    procedure actVideoFilterNegativeExecute(Sender: TObject);
    procedure actVideoFilterSharpenExecute(Sender: TObject);
    procedure actVideoFilterVFlipExecute(Sender: TObject);
    procedure actVideoFilterVintageExecute(Sender: TObject);
    procedure actVideoFilterDeinterlaceExecute(Sender: TObject);
    procedure actAudioFilterDialoguEnhanceExecute(Sender: TObject);
    procedure actAudioFilterSpeechNormalizerExecute(Sender: TObject);
    procedure actAudioFilterSurroundExecute(Sender: TObject);
    procedure actAudioChannelExecute(Sender: TObject);
    procedure actSafeAreaExecute(Sender: TObject);
    procedure MPVResize(Sender: TObject);
    procedure actSetGUILayout0Execute(Sender: TObject);
    procedure actSetGUILayout1Execute(Sender: TObject);
    procedure actSetGUILayout2Execute(Sender: TObject);
    procedure actVARDefaultExecute(Sender: TObject);
    procedure actVAR43Execute(Sender: TObject);
    procedure actVAR169Execute(Sender: TObject);
    procedure actVAR1851Execute(Sender: TObject);
    procedure actVAR2351Execute(Sender: TObject);
    procedure actVAR1661Execute(Sender: TObject);
    procedure actVAR1751Execute(Sender: TObject);
    procedure actVAR2391Execute(Sender: TObject);
    procedure actVARAutoCropExecute(Sender: TObject);
    procedure actVARCycleExecute(Sender: TObject);
    procedure actPanAndScanExecute(Sender: TObject);
    procedure actVideoInformationExecute(Sender: TObject);
    procedure actFocusInitialTimeExecute(Sender: TObject);
    procedure actFocusFinalTimeExecute(Sender: TObject);
    procedure actCharacterMapExecute(Sender: TObject);
    procedure actJumpToNextEmptyExecute(Sender: TObject);
    procedure actJumpToPreviousEmptyExecute(Sender: TObject);
    procedure actTextEffectFlashExecute(Sender: TObject);
    procedure actTextEffectTypewriterExecute(Sender: TObject);
    procedure actDistributeEntriesEvenlyExecute(Sender: TObject);
    procedure actStreamExtractorExecute(Sender: TObject);
    procedure actTTSExecute(Sender: TObject);
    procedure actVideoDubbingExecute(Sender: TObject);
    procedure actVideoOffsetExecute(Sender: TObject);
  private
    mnuViewProperties: TMenuItem; // View > Subtitle properties
    FThumbnailThread: TThread;    // TGenerateThumbnails, see formMain_WAVE
    FThumbnailsKey: String;       // video + crop of the thumbnails loaded
    FShotPreview: TShotChangePreviewWindow; // frame of the shot change under the mouse
    FShotPreviewThread: TThread;  // TGenerateThumbnails of that frame, if it isn't in the cache
    FShotPreviewTime: Integer;    // the shot change shown, or -1
    FURLLoadTimer: TTimer;        // elapsed time while yt-dlp resolves an url
    FURLLoadStart: QWord;
    FLoadingURL: String;          // url being opened (for the error message)
    FSeekDragTick: QWord;         // last seek sent while dragging sbrSeek
    FSeekDragPos: Integer;        // its position (video ms), -1 = none
    FSeekDragPending: Integer;    // the last one asked, not sent yet, -1 = none
    FSeekDragTimer: TTimer;       // sends the pending one when mpv is ready
    {$IFDEF LCLCocoa}
    FVSTOldWindowProc: TWndMethod;
    {$ENDIF}
    FCoolBarsFitted: Boolean;
    FVSTSelectionQueued: Boolean; // VSTSelectionChanged is queued
    FVSTSelectionKind: Integer;   // entries selected the last time: 0, 1 or 2 (several)
    FWAVEValuesTimer: TTimer;     // times/CPS while dragging in the timeline
    FDragPreviewRestoreMS: Integer; // video position before the frame preview of a drag (-1: none)
    FDragPreviewTimer: TTimer;      // the view of the timeline is kept until the video is back
    FWAVESelInStatus: Boolean;    // the status bar shows the timeline selection
    FKeySelAnchor: Integer;       // Shift+Up/Down in the timeline: where the selection started
    FURLErrorLink: String;        // link of the yt-dlp error shown, opened from the dialog
    FEnterSeekIdx: Integer;       // Enter in the list/timeline: entry the video went to, Enter again edits it
    FEditReturnCtrl: TWinControl; // Enter edited the entry from the list or timeline: Esc goes back there
    FTimelineWithoutMedia: Boolean; // timeline used without video (its length is the one of the entries)
    // the text doesn't change while an entry is dragged: its length and the
    // label (chars of each line) are calculated once, only the CPS changes
    FDragIdx: Integer;
    FDragText, FDragTrans: String;
    FDragTextLen, FDragTransLen: Integer;
    FDragTextLines, FDragTransLines: String;
    procedure UpdateDraggedCPS(const AIdx: Integer);
    procedure URLLoadTimerTimer(Sender: TObject);
    procedure WAVEValuesTimerTimer(Sender: TObject);
    procedure UpdateWAVEDraggedValues;
    procedure StopURLLoadTimer;
    {$IFDEF LCLCocoa}
    procedure VSTWindowProc(var TheMessage: TLMessage);
    {$ENDIF}
    procedure CreateViewPropertiesMenu;
    function ViewPropertiesCombo(const AIndex: Integer): TComboBox;
  public
    // the video of the subtitle/project wasn't found (procFiles, ShowMediaNotFound)
    MediaNotFoundText: String;
    MediaNotFoundFile: String; // its path, to locate it with a click
    function IsShortcut(var Message: TLMKey): Boolean; override;
    // False: quitting from the welcome window, that on macOS is shown instead
    // of the main one (see SaveSettings)
    property HasBeenShown: Boolean read FCoolBarsFitted;
    // also queued by procWorkspace (UpdateToolBarIconSize)
    procedure DoFitCoolBars(Data: PtrInt);
  end;

  { SubtileAPI OnLoadDataFunc }

  function SAPILoadDataFunc(const AData: Pointer; const ADataClass: ShortString): Integer;

var
  frmMain: TfrmMain;

// -----------------------------------------------------------------------------

implementation

uses
  Math, FormVideo, UWSpellcheck.Hunspell, RegExpr, procShortCut, procTranscription,
  procConfig, procDialogs, procWorkspace, procVST, procVST_Loops,
  procUnDockVideoControls, procColorTheme, procFiles, procMPV, procSubtitle,
  procForms, UWSubtitleAPI.Tags, UWSubtitles.Utils, LazUTF8, procMRU, UWSystem.SysUtils,
  UWSystem.StrUtils, UWSubtitleAPI.TMX, UWSubtitleAPI.TBX, procThumbnails, procProjectFile,
  formCustomQuestionDlg, formCustomSelectDlg, formTranslationMemory, formTBX,
  libMPV.Client, procMacMediaKeys, procMacTextView, procConventions, FileUtil, Clipbrd, procCrashLog,
  UWSystem.Process, procImportFromVideo;

{$R *.lfm}

// -----------------------------------------------------------------------------

{ TfrmMain }

// -----------------------------------------------------------------------------

{$IFDEF LCLCocoa}
procedure TfrmMain.VSTWindowProc(var TheMessage: TLMessage);
var
  Msg: TLMessage;
begin
  // LCL Cocoa passes navigation keys to Cocoa before sending LM_KEYDOWN,
  // Cocoa finds no handler for moveUp:/moveDown: and beeps even though the
  // tree moves the focus afterwards. Handle them at CN_KEYDOWN instead.
  FVSTOldWindowProc(TheMessage); // KeyPreview, OnKeyDown, shortcuts

  if (TheMessage.Msg = CN_KEYDOWN) and (TheMessage.Result = 0) and
    (TLMKeyDown(TheMessage).CharCode in [VK_UP, VK_DOWN, VK_LEFT, VK_RIGHT,
    VK_PRIOR, VK_NEXT, VK_HOME, VK_END]) then
  begin
    Msg := TheMessage;
    Msg.Msg := LM_KEYDOWN;
    Msg.Result := 0;
    FVSTOldWindowProc(Msg);
    TheMessage.Result := 1;
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure TfrmMain.FormCreate(Sender: TObject);
{$IFDEF DARWIN}
var
  AppMenu, AboutMenu, SettingsMenu, //FormatPropertiesMenu,
  AppUpdate, WizardMenu, SepMenu: TMenuItem;
{$ENDIF}
begin
  Randomize; // used for tips
  DoubleBuffered := True;
  // smart quotes while typing
  mmoText.OnUTF8KeyPress        := @mmoTextUTF8KeyPress;
  mmoTranslation.OnUTF8KeyPress := @mmoTextUTF8KeyPress;
  {$IFDEF LCLCocoa}
  FVSTOldWindowProc := VST.WindowProc;
  VST.WindowProc := @VSTWindowProc;
  {$ENDIF}
  // Initialize SubtitleAPI
  Subtitles := TUWSubtitles.Create;
  Subtitles.OnLoadDataFunc := @SAPILoadDataFunc;
  // Link subtitles to Waveform
  // without video too: the timeline can be used with the length of the entries
  WAVE.EmptyText := lngasWaveformText;
  WAVE.SpectrogramMissingText := lngasSpectrogramMissing;
  WAVE.Subtitles := Subtitles;
  // multiple selection in the timeline (it shows the entries selected in the list)
  WAVE.OnSubtitleItemToggle := @WAVESubtitleItemToggle;
  WAVE.OnSubtitleItemsMoved := @WAVESubtitleItemsMoved;
  WAVE.OnSubtitleItemsEdgeChanged := @WAVESubtitleItemsEdgeChanged;
  WAVE.OnSubtitleItemRangeSelect := @WAVESubtitleItemRangeSelect;
  VST.OnChange := @VSTChange;
  {$IFDEF WINDOWS}
  // an install: libmpv by its full path, the one of the installer or the one
  // downloaded by the Wizard in the user folder (see libmpvFolder), not found
  // by name
  if UserFilesOutsideApp and FileExists(libMPVFileName) then
    MPV.Core.MPVFileName := libMPVFileName;
  {$ENDIF}
  {$IFDEF DARWIN}
  // yt-dlp needs macOS 10.15 or newer: on older systems (the legacy Intel
  // build) Open media from URL can't work, so it isn't offered (#519)
  if not IsMacOSAtLeast(10, 15) then
  begin
    actLoadMediaFromURL.Visible := False;
    actLoadMediaFromURL.Enabled := False;
  end;
  {$ENDIF}
  // the Microsoft Store updates the MSIX package. Not in the nightly and
  // beta builds either (see ChannelCanUpdate)
  if IsPackagedApp or not ChannelCanUpdate then
  begin
    actCheckForUpdates.Visible := False;
    actCheckForUpdates.Enabled := False;
  end;
  // Link undo event
  UndoInstance.OnChange := @UndoChanged;
  // Set default values
  DefaultValues;
  LoadSettings;
  // whisper.cpp/faster-whisper from the Whisper folder to their own folders
  MigrateWhisperFolders;
  LoadShortCutsFromFile(ShortCutFileName, ActionList);
  // Init language
  SetGUILanguage;
  // VST
  VSTDrawInitialize(VSTOptions.DrawMode);
  LoadSettings(True);
  // Prepare combos and menus
  FillComboWithFPS(cboInputFPS, Workspace.FPS.InputFPS);
  FillComboWithFPS(cboFPS, Workspace.FPS.InputFPS);
  FillComboWithEncodings(cboEncoding);
  FillComboWithFormats(cboFormat);
  CreateViewPropertiesMenu;
  FillMenuWithPlayRate(popPlayRate);
  FillMenuWithLoopCount(popLoopCount);
  FillWithDictionaries(popDictionaries, NIL);
  FillMenuWithUnicodeChars(mnuEditInsertChar);
  mnuVSTFormat.Assign(mnuEditFormat);
  mnuMemoFormat.Assign(mnuEditFormat);
  mnuMemoInsertSymbol.Assign(mnuEditInsertChar);
  // Media labels
  lblMediaTime.Caption := '';
  lblMediaLength.Caption := '';
  // Tag controls
  tedInitial.Tag     := TAG_CONTROL_INITIALTIME;
  tedFinal.Tag       := TAG_CONTROL_FINALTIME;
  tedDuration.Tag    := TAG_CONTROL_DURATION;
  tedDuration.AllowNegative := True; // show final time < initial time as negative
  tedPause.Tag       := TAG_CONTROL_PAUSE;
  mmoText.Tag        := TAG_CONTROL_TEXT;
  mmoTranslation.Tag := TAG_CONTROL_TRANSLATION;
  // MPV
  PrepareMPV;
  MPV.OnResize := @MPVResize;
  case MPVOptions.SafeArea of
    saEBU     : actSafeAreaEBU.Checked := True;
    saClassic : actSafeAreaClassic.Checked := True;
  else
    actSafeAreaNone.Checked := True;
  end;
  // WAVE
  WAVE.DefaultThumbnail.LoadFromLazarusResource('video_countdown');
  WAVE.OnSceneChangeListChange := @WAVESceneChangeListChange;
  WAVE.OnSceneChangeHover := @WAVESceneChangeHover;
  FShotPreview := NIL;
  FShotPreviewThread := NIL;
  FShotPreviewTime := -1;
  WAVE.OnDynamicEditTime := @WAVEDynamicEditTime;
  WAVE.OnDynamicEditEnd  := @WAVEDynamicEditEnd;
  FDragPreviewRestoreMS  := -1;
  WAVE.OnKeyDown := @WAVEKeyDown;
  VST.OnKeyDown  := @VSTKeyDown;
  FKeySelAnchor  := -1;
  FEnterSeekIdx  := -1;
  FEditReturnCtrl := NIL;
  // Esc in the text boxes: back to the list or the timeline (#513)
  mmoText.OnKeyDown        := @MemoKeyDown;
  mmoTranslation.OnKeyDown := @MemoKeyDown;
  FDragIdx := -1;
  // QuickAction
  edtQuickAction.LocalizeFunc := @LocalizeCategory;
  // MRU
  MRU := TMRU.Create(popMRU);
  MRU.OnMRUItemClick := @MRUItemClick;
  MRU.OnChange       := @MRUOnChange;
  MRU.LoadFromXML(MRUFileName);
  // also without a recent files list yet (LoadFromXML exits without a
  // file), so the empty Recent files menu is disabled like the others
  MRU.UpdateMenu(mnuFileMRU);
  // Actors
  LoadActors;
  // TMX
  TMX := TUWTMX.Create('', '', '', @TMXOnFindFinished);
  // reopen the last translation memory
  if (AppOptions.TMFileName <> '') and FileExists(AppOptions.TMFileName) then
    OpenTranslationMemory(AppOptions.TMFileName, AppOptions.TMSrcLang, AppOptions.TMDstLang, False)
  else
    UpdateTranslationMemoryActions;
  // TBX
  TBX := TUWTBX.Create('', '', '', @TBXOnFindFinished);
  // Hunspell
  if not HunspellInstance.Ready then
    HunspellInstance.LoadHunspell(HunspellFileName);
  LoadHunspellDictionary(AppOptions.HunspellLanguage);
  // prepare special folders
  ForceDirectories(WaveformsFolder);
  ForceDirectories(ShotChangesFolder);
  ForceDirectories(ScreenshotsFolder);
  ForceDirectories(BackupFolder);
  ForceDirectories(ProjectsFolder);
  ForceDirectories(TranslationMemoryFolder);
  ForceDirectories(TerminologyFolder);
  ForceDirectories(WhisperModelsFolder);
  ForceDirectories(WhisperTranscriptionsFolder);

  {$IFDEF WINDOWS}
  edtQuickAction.OnPopupList := @DoPopupQuickActionList;
  {$ENDIF}

  SplitterVideo.ResizeStyle    := rsUpdate;
  SplitterWaveform.ResizeStyle := SplitterVideo.ResizeStyle;

  {$IFDEF DARWIN}
  // prepare macOS menu
  AppMenu := TMenuItem.Create(Self); {Application menu}
  AppMenu.Caption := #$EF#$A3#$BF;   {Unicode Apple logo char}
  MainMenu.Items.Insert(0, AppMenu);

  AboutMenu := TMenuItem.Create(Self);
  AboutMenu.Action := actAbout;
  AppMenu.Add(AboutMenu); {Add About as item in application menu}

  //SepMenu := TMenuItem.Create(Self);
  //SepMenu.Caption := '-';
  //AppMenu.Add(SepMenu); {Add - as item in application menu}

  AppUpdate := TMenuItem.Create(Self);
  AppUpdate.Action := actCheckForUpdates;
  AppMenu.Add(AppUpdate); {Add Check for updates as item in application menu}

  SepMenu := TMenuItem.Create(Self);
  SepMenu.Caption := '-';
  AppMenu.Add(SepMenu); {Add - as item in application menu}

  //FormatPropertiesMenu := TMenuItem.Create(Self);
  //FormatPropertiesMenu.Action := actFormatProperties;
  //AppMenu.Add(FormatPropertiesMenu); {Add format properties as item in application menu}

  SettingsMenu := TMenuItem.Create(Self);
  SettingsMenu.Action := actSettings;
  AppMenu.Add(SettingsMenu); {Add Settings as item in application menu}

  WizardMenu := TMenuItem.Create(Self);
  WizardMenu.Action := actSetupWizard;
  AppMenu.Add(WizardMenu); {Add Setup wizard as item in application menu}

  SepMenu := TMenuItem.Create(Self);
  SepMenu.Caption := '-';
  AppMenu.Add(SepMenu); {Add - as item in application menu}

  mnuAbout.Visible            := False;
  mnuCheckForUpdates.Visible  := False;
  mnuSetupWizard.Visible      := False;
  mnuHelpSeparator.Visible    := False;
  //mnuFormatProperties.Visible := False;
  mnuSettings.Visible         := False;
  mnuExit.Visible             := False;

  lblMediaTime.AutoSize := False;
  {$ENDIF}

  // update workspace
  SetWorkMode(Workspace.WorkMode);
  EnableWorkArea(False);
  UpdateStatusBar(True);
  // the sized toolbar icons, before the theme gives them to the toolbars
  UpdateToolBarIconSize;
  CheckColorTheme(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  // Settings
  SaveSettings;
  SetLength(AppOptions.UnicodeChars, 0);
  SetLength(MPVOptions.AdditionalOptions, 0);
  // Transcription
  TranscriptionUnInitializeControls;
  // TMX
  TMX.Free;
  // TBX
  TBX.Free;
  // MRU
  MRU.SaveToXML(MRUFileName);
  MRU.Free;
  // Actors
  SaveActors;
  // MPV
  MPV.Core.Close;
  // VST
  VST.RootNodeCount := 0;
  if Assigned(VSTOptions.BackgroundBlock) then VSTOptions.BackgroundBlock.Free;
  // Thumbnails
  FreeThumbnails;
  WAVE.OnSceneChangeHover := NIL;
  if Assigned(FShotPreviewThread) then
  begin
    // not OnTerminate := NIL: see TGenerateThumbnails.Cancel
    TGenerateThumbnails(FShotPreviewThread).Cancel;
    FShotPreviewThread := NIL;
  end;
  // Unlink Subtitles
  WAVE.Subtitles := NIL;
  // Free SubtitleAPI
  Subtitles.Free;
  // Temp subtitle
  MPVDeleteSubtitleTempTrack;
  // Temp Web preview file
  if FileExists(WebPreviewTempFileName) then DeleteFile(WebPreviewTempFileName);
  // the calls still queued (load error, auto waveform, round times, fit the
  // toolbars) ran when the application was destroyed, with the subtitles,
  // the MRU, etc. already freed above: crash on exit (macOS crash logs,
  // TApplication.Destroy > ProcessAsyncCallQueue)
  Application.RemoveAsyncCalls(Self);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // the transcription is kept in List and Source too: asked in any view
  CanClose := True;
  with Workspace.Transcription do
    if Assigned(Memo) and (Memo.Modified) then
      CanClose := (MsgExitTranscriptionMode = mrYes);

  if CanClose and (Workspace.ViewMode <> vmTranscription) then
    CanClose := CloseSubtitle(False);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.FormResize(Sender: TObject);
var
  i, c: Integer;
begin
  c := 0;
  for i := 1 to StatusBar.Panels.Count-1 do
    c += StatusBar.Panels[i].Width;

  StatusBar.Panels[0].Width := ClientWidth - c;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.FormShow(Sender: TObject);
begin
  LoadFormSettings(Self);
  // Show random tip (or the media of the subtitle opened at startup that
  // wasn't found, see ShowMediaNotFound)
  if MediaNotFoundText <> '' then
    SetStatusBarText(MediaNotFoundText, 0, False)
  else
    SetStatusBarText(GetRandomTipString, 0, False);
  // after the first layout, when the toolbars have their real width
  if not FCoolBarsFitted then
  begin
    FCoolBarsFitted := True;
    Application.QueueAsyncCall(@DoFitCoolBars, 0);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoFitCoolBars(Data: PtrInt);
begin
  FitCoolBars;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.FormShortCut(var Msg: TLMKey; var Handled: Boolean);
var
  NumChar: Char;
begin
  Handled := False;
  if ((Screen.ActiveControl is TUWMemo) or (Screen.ActiveControl is TUWEditAction))
    and (Msg.CharCode in [VK_NUMPAD0..VK_NUMPAD9]) and (KeyDataToShiftState(Msg.KeyData) = []) then
  begin
    NumChar := Chr(Ord('0') + (Msg.CharCode - VK_NUMPAD0));
    PostMessage(Screen.ActiveControl.Handle, LM_CHAR, Ord(NumChar), 0);
    Handled := True;
  end;
end;

// -----------------------------------------------------------------------------

function TfrmMain.IsShortcut(var Message: TLMKey): Boolean;
begin
  // with the focus in a text field, the keys to type or to move the caret
  // are for the field and not shortcuts (#308, #310)
  if IsTextControl(Screen.ActiveControl) and
    IsTextEditingKey(Message.CharCode, MsgKeyDataToShiftState(Message.KeyData)) then
    Exit(False);

  {$IFDEF DARWIN}
  // the Macs have no Insert key: at its place there is Help (and the Insert
  // of a PC keyboard is Help too), that LCL gives as VK_HELP. The shortcuts
  // with Ins (Insert entry, Shift+Ins Insert entry before) never worked (#513)
  if Message.CharCode = VK_HELP then
    Message.CharCode := VK_INSERT;
  {$ENDIF}

  Result := inherited IsShortcut(Message);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.FormDropFiles(Sender: TObject;
  const FileNames: array of string);
begin
  DropFilesProcess(FileNames);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.LayoutVSTResize(Sender: TObject);
var
  Margin,
  NewWidth: Integer;
begin
  // update our memo bounds
  Margin   := 6;
  NewWidth := LayoutEditorMemo.Width;

  if Workspace.TranslatorMode then
  begin
    NewWidth := (NewWidth - Margin) div 2;
    mmoText.Width        := NewWidth;
    mmoTranslation.Width := NewWidth;
    mmoTranslation.Left  := NewWidth + Margin;
  end
  else
    mmoText.Width := NewWidth;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.StatusBarMouseMove(Sender: TObject; Shift: TShiftState; X,
  Y: Integer);
var
  idx : Integer;
begin
  idx := StatusBar.GetPanelIndexAt(X, Y);
  case idx of
    1: StatusBar.Hint := lngsbSpellCheckerLanguage;
    else
      StatusBar.Hint := '';
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.StatusBarMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
var
  idx : Integer;
  p : TPoint;
begin
  if Button = mbLeft then
  begin
    idx := StatusBar.GetPanelIndexAt(X, Y);
    if idx = 1 then
    begin
      p := StatusBar.ClientToScreen(Point(X, Y));
      popDictionaries.PopUp(p.X, p.Y);
    end
    // "Media not found: ... Click here to locate it."
    else if (idx = 0) and (MediaNotFoundFile <> '') and
      (StatusBar.Panels[0].Text = MediaNotFoundText) then
      LocateMissingMedia;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.tedTimeChange(Sender: TObject; const NewTime: Cardinal);
var
  Idx, Delta, SS, SL : Integer;
  Block              : Boolean;
begin
  if not VSTUpdating(VST) and (VSTFocusedNode(VST) > -1) then
  begin
    with (Sender as TUWTimeEdit) do
    begin
      Idx   := VSTFocusedNode(VST);
      // Shift + up/down (keys, spin buttons or wheel) on the start or end time
      // moves the whole entries, keeping their durations (also with only one)
      Block := ((Tag = TAG_CONTROL_INITIALTIME) or (Tag = TAG_CONTROL_FINALTIME)) and (ssShift in GetKeyShiftState);
      if ((Tag = TAG_CONTROL_INITIALTIME) or (Tag = TAG_CONTROL_FINALTIME)) and (Block or (VST.SelectedCount > 1)) then
      begin
        // the edit shows the start of the first selected entry and the end of
        // the last one (the focused one if only one): move every selected
        // entry by the same amount that one changed (raw values, like the edit)
        if (VST.SelectedCount > 1) and Assigned(VST.GetFirstSelected) then
        begin
          if Tag = TAG_CONTROL_INITIALTIME then
            Idx := VST.GetFirstSelected^.Index
          else
            Idx := VSTLastSelectedNodeIndex(VST);
          if not Subtitles.ValidIndex(Idx) then Exit;
        end;

        if Tag = TAG_CONTROL_INITIALTIME then
          Delta := Integer(NewTime) - Subtitles.ItemPointer[Idx]^.InitialTime
        else
          Delta := Integer(NewTime) - Subtitles.ItemPointer[Idx]^.FinalTime;

        if Delta = 0 then Exit; // e.g. the second change event of the arrow keys

        if not VSTShiftSelectedTimes(VST, Tag, Delta, Block, ssAlt in GetKeyShiftState) then
        begin
          // some entry can't move further: nothing changed, show it again
          DoBeep;
          SS := SelStart;
          SL := SelLength;
          UpdateTimeValuesForSelection;
          SelStart  := SS;
          SelLength := SL;
          Exit;
        end;
      end
      // Alt/Option + start or end time: the previous/next entry is moved
      // too when the minimum gap would shrink (#515). The duration too: it
      // changes the end, so it moves the next entry like the end time
      else if (VST.SelectedCount = 1) and (Tag = TAG_CONTROL_DURATION) and
        (ssAlt in GetKeyShiftState) then
      begin
        Delta := Subtitles.ItemPointer[Idx]^.InitialTime + Integer(NewTime);
        if SetSubtitleTimePushingNeighbour(Idx, Delta, TAG_CONTROL_FINALTIME) <> Delta then
        begin
          // limited (the neighbour keeps one frame): show the time set
          DoBeep;
          SS := SelStart;
          SL := SelLength;
          UpdateTimeValuesForSelection;
          SelStart  := SS;
          SelLength := SL;
        end;
      end
      else if (VST.SelectedCount = 1) and ((Tag = TAG_CONTROL_INITIALTIME) or (Tag = TAG_CONTROL_FINALTIME)) and
        (ssAlt in GetKeyShiftState) then
      begin
        if SetSubtitleTimePushingNeighbour(Idx, NewTime, Tag) <> Integer(NewTime) then
        begin
          // limited (the neighbour keeps one frame): show the time set
          DoBeep;
          SS := SelStart;
          SL := SelLength;
          UpdateTimeValuesForSelection;
          SelStart  := SS;
          SelLength := SL;
        end;
      end
      else if VST.SelectedCount = 1 then
        SetSubtitleTime(VSTFocusedNode(VST), NewTime, Tag)
      else
        case Tag of
          TAG_CONTROL_DURATION    : VSTDoLoop(VST, @ApplySetTimeDurationFromSpin);
          TAG_CONTROL_PAUSE       : VSTDoLoop(VST, @ApplySetTimePauseFromSpin);
        end;
    end;
    WAVE.DoUpdate;
    DoAutoCheckErrors(False);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.UndoChanged(const ChangeType: TUndoChangeType);
begin
  actUndo.Enabled := UndoInstance.CanUndo;
  actRedo.Enabled := UndoInstance.CanRedo;

  if ChangeType = uctReIndex then
  begin
    VST.RootNodeCount := Subtitles.Count;
    UpdateValues(True);
  end
  else if ChangeType = uctItems then
    UpdateValues(True);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.mmoTextUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
var
  Memo: TUWMemo;
  q: String;
begin
  // " and ' as the quotes of the settings, by the char before the caret
  if not AppOptions.SmartQuotesTyping or (AppOptions.QuoteStyle <= 0) or
    ((UTF8Key <> '"') and (UTF8Key <> '''')) or not (Sender is TUWMemo) then Exit;

  Memo := TUWMemo(Sender);
  q := SmartQuoteChar(UTF8Copy(Memo.Text, 1, Memo.SelStart), UTF8Key[1], AppOptions.QuoteStyle);
  if q = UTF8Key then Exit;

  // inserted by us, a changed UTF8Key is not taken by every widgetset (cocoa
  // ignores it), a cleared one is (the key is not processed)
  UTF8Key := '';
  Memo.SelText := q;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.mmoTextChange(Sender: TObject);
begin
  if not VSTUpdating(VST) and (VSTFocusedNode(VST) > -1) then
    with (Sender as TUWMemo) do
      if VST.SelectedCount = 1 then
      begin
        SetSubtitleText(VSTFocusedNode(VST), Text, TSubtitleMode(TAG_CONTROL_TEXT - Tag));
        // redraw only the subtitles layer over the cached wave: it is cheap, so
        // it is also done while playing (before, the new text appeared only
        // after pausing or scrolling)
        if WAVE.IsTimeLineEnabled then WAVE.DoUpdateSubtitles;
        if (GetTickCount - LastTickCount) > 700 then // only if > 700ms
        begin
          CheckForTerminology(VSTFocusedNode(VST));
          CheckForTranslationMemory(VSTFocusedNode(VST));
          LastTickCount := GetTickCount;
        end;
      end
      else
      begin
        case Tag of
          TAG_CONTROL_TEXT        : VSTDoLoop(VST, @ApplySetTextFromMemo, dlSelected, True, True);
          TAG_CONTROL_TRANSLATION : VSTDoLoop(VST, @ApplySetTranslationFromMemo, dlSelected, True, True);
        end;
        if WAVE.IsTimeLineEnabled then WAVE.DoUpdateSubtitles;
      end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.mmoSourceViewChange(Sender: TObject);
begin
  if (mmoSourceView.Tag = TAG_CONTROL_NORMAL) and ((GetTickCount - LastTickCount) > 700) then // only if > 700ms
  begin
    Subtitles.LoadFromString(mmoSourceView.Text, NIL, Workspace.FPS.InputFPS, TUWSubtitleFormats(cboFormat.ItemIndex+1));
    VST.RootNodeCount := Subtitles.Count;
    WAVE.DoUpdate;
    LastTickCount := GetTickCount;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.cboFPSKeyPress(Sender: TObject; var Key: char);
begin
  if Key = ',' then
    Key := '.';

  if (Key = Chr(VK_RETURN)) and IsFloat(cboFPS.Text, FormatSettings) then
  begin
    AddFPSToCombo(SysUtils.StrToFloat(cboFPS.Text, FormatSettings), cboFPS);
    cboFPSSelect(Sender);
  end
  else if not CharInSet(Key, ['0'..'9', '.', Chr(VK_BACK)]) or
    (Key = '.') and (StringCount('.', cboFPS.Text) = 1) then
    Key := #0;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.cboInputFPSSelect(Sender: TObject);
var
  OldFPS, NewFPS: TFPSInfo;
begin
  if (Sender <> NIL) then
  begin
    OldFPS := Workspace.FPS.InputFPS;
    NewFPS := GetInputFPSInfo;

    UndoInstance.AddUndoFPS(OldFPS, NewFPS, True);

    if (VST.RootNodeCount > 0) then
      VSTDoLoop(VST, @ApplyChangeInputFPS, dlAll, False, True);

    Workspace.FPS.InputFPS := GetInputFPSInfo;
    Workspace.FPS.OutputFPS := Workspace.FPS.InputFPS;

    cboFPS.ItemIndex := cboInputFPS.ItemIndex;
    SetTimeFPStoTimeEditCtrls;

    DoAutoCheckErrors;
    UpdateValues(True);
  end
  else
  begin
    Workspace.FPS.InputFPS := GetInputFPSInfo;
    Workspace.FPS.OutputFPS := Workspace.FPS.InputFPS;
    cboFPS.ItemIndex := cboInputFPS.ItemIndex;
    // the time edits and the waveform keep their own FPS/timecode mode,
    // without this they stay with the previous one
    SetTimeFPStoTimeEditCtrls;
  end;

  // the SMPTE mode of the new rate, as in cboFPSSelect. Before, it was only
  // set by the output fps: a new project at 25 after starting at 23.976 kept
  // SMPTE ("23.976 FPS/SMPTE" under the video, and the timings saved as
  // SMPTE) and one at 23.976 after 25 didn't have it, until the file was
  // saved and opened again (tester list of 31/12)
  if (Workspace.WorkMode = wmFrames) then
    SetSMPTEMode(not IsInteger(GetFPS));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.cboFPSSelect(Sender: TObject);
var
  OldFPS, NewFPS: TFPSInfo;
begin
  OldFPS := Workspace.FPS.OutputFPS;
  NewFPS := GetFPSInfo;

  if (Sender <> NIL) then
  begin
    UndoInstance.AddUndoFPS(OldFPS, NewFPS, False);

    if (VST.RootNodeCount > 0) then
      VSTDoLoop(VST, @ApplyChangeFPS, dlAll, False, True);
  end;

  Workspace.FPS.OutputFPS := NewFPS;
  SetTimeFPStoTimeEditCtrls;

  if (Workspace.WorkMode = wmFrames) then
    SetSMPTEMode(not IsInteger(GetFPS));

  if (Sender <> NIL) then
  begin
    DoAutoCheckErrors;
    UpdateValues(True);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.cboFormatSelect(Sender: TObject);
begin
  Subtitles.Format := TUWSubtitleFormats(cboFormat.ItemIndex+1);
end;

// -----------------------------------------------------------------------------

// View > Subtitle properties: the same FPS, format and encoding of the
// toolbar combos, available with those toolbars hidden. The combos are the
// source, the items are made from them each time the submenus are opened.

function TfrmMain.ViewPropertiesCombo(const AIndex: Integer): TComboBox;
begin
  case AIndex of
    0: Result := cboInputFPS;
    1: Result := cboFPS;
    2: Result := cboFormat;
  else
    Result := cboEncoding;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.CreateViewPropertiesMenu;
var
  i: Integer;
  mi: TMenuItem;
begin
  mnuViewProperties := TMenuItem.Create(Self);
  mnuViewProperties.Tag := -1;
  mnuViewProperties.OnClick := @mnuViewPropertiesClick;
  mnuView.Insert(mnuViewToolbars.MenuIndex+1, mnuViewProperties);
  if not Assigned(mnuView.OnClick) then mnuView.OnClick := @mnuViewPropertiesClick;

  for i := 0 to 3 do
  begin
    mi := TMenuItem.Create(Self);
    mi.Tag := i;
    mi.OnClick := @mnuViewPropertiesClick;
    mnuViewProperties.Add(mi);
  end;

  mnuViewPropertiesClick(NIL);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.mnuViewPropertiesClick(Sender: TObject);

  procedure UpdateItem(const AItem: TMenuItem);
  var
    cbo: TComboBox;
    mi: TMenuItem;
    i: Integer;
    s: String;
  begin
    cbo := ViewPropertiesCombo(AItem.Tag);
    case AItem.Tag of
      0: s := lngvpInputFPS;
      1: s := lngvpOutputFPS;
      2: s := lngvpFormat;
    else
      s := lngvpEncoding;
    end;
    // only the name, the current value is the checked item of its submenu
    AItem.Caption := s;

    // the combos can get new items (a custom fps), all again
    if AItem.Count <> cbo.Items.Count then
    begin
      AItem.Clear;
      for i := 0 to cbo.Items.Count-1 do
      begin
        mi := TMenuItem.Create(Self);
        mi.Tag := i;
        mi.RadioItem := True;
        mi.GroupIndex := AItem.Tag+1;
        mi.OnClick := @mnuViewPropertyItemClick;
        AItem.Add(mi);
      end;
    end;

    for i := 0 to AItem.Count-1 do
    begin
      AItem[i].Caption := StringReplace(cbo.Items[i], '&', '&&', [rfReplaceAll]);
      AItem[i].Checked := (i = cbo.ItemIndex);
    end;
  end;

var
  i: Integer;
begin
  if mnuViewProperties = NIL then Exit;
  mnuViewProperties.Caption := lngvpProperties;
  for i := 0 to mnuViewProperties.Count-1 do
    UpdateItem(mnuViewProperties[i]);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.mnuViewPropertyItemClick(Sender: TObject);
var
  mi: TMenuItem;
  cbo: TComboBox;
begin
  mi  := TMenuItem(Sender);
  cbo := ViewPropertiesCombo(mi.Parent.Tag);
  if (mi.Tag < 0) or (mi.Tag >= cbo.Items.Count) or (mi.Tag = cbo.ItemIndex) then Exit;

  // as if it was selected in the combo, with its undo and updates
  cbo.ItemIndex := mi.Tag;
  case mi.Parent.Tag of
    0: cboInputFPSSelect(cboInputFPS);
    1: cboFPSSelect(cboFPS);
    2: cboFormatSelect(cboFormat);
  end;
  mnuViewPropertiesClick(NIL);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MRUItemClick(Sender: TObject);
var
  s : String;
begin
  s := StringReplace((Sender as TMenuItem).Caption, '&&', '&', [rfReplaceAll]);

  if IsProjectFileName(s) then
    LoadProject(s)
  else if (GetKeyState(VK_SHIFT) < 0) and (Subtitles.Count > 0) then // Shift+Click loads as translation
    ReadSubtitleData(s, False, smTranslation)
  else
    LoadSubtitle(s);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MRUOnChange(Sender: TObject);
begin
  MRU.UpdateMenu(mnuFileMRU);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.PlayRateClick(Sender: TObject);
begin
  with Sender as TMenuItem do
  begin
    AppOptions.DefChangePlayRate := StrToInt(Copy(Caption, 1, Length(Caption)-1));
    CheckMenuItemOnly(TMenuItem(Sender)); // the check mark on the current one
    actMediaChangePlayRate.Checked := True;
    vtlb15.Down := actMediaChangePlayRate.Checked;
    actMediaChangePlayRateExecute(NIL);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.LoopCountClick(Sender: TObject);
begin
  with Sender as TMenuItem do
  begin
    WAVEOptions.LoopCount := StrToInt(Caption);
    CheckMenuItemOnly(TMenuItem(Sender)); // the check mark on the current one
    MPVPlaySelectionOnly;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoAudioTrackSet(Sender: TObject);
begin
  with Sender as TMenuItem do
    MPV.Core.SetTrack(ttAudio, (Sender as TMenuItem).Tag);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoHunspellItemClick(Sender: TObject);
var
  Memo : TUWMemo;
begin
  // word suggest clicked
  Memo := GetMemoFocused;
  if Memo = NIL then Exit;

  if Memo.SelText = '' then GetMemoWordUnderCaret(Memo, True);

  Memo.SelText   := (Sender as TMenuItem).Caption;
  Memo.SelLength := Length(Memo.SelText);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoDictionaryItemClick(Sender: TObject);
var
  i: Integer;
begin
  // select dictionary
  if AppOptions.HunspellLanguage <> (Sender as TMenuItem).Caption then
  begin
    for i := 0 to popDictionaries.Items.Count-1 do popDictionaries.Items[i].Checked := False;

    (Sender as TMenuItem).Checked := True;
    AppOptions.HunspellLanguage := GetDictionaryNameFromCaption((Sender as TMenuItem).Caption);

    LoadHunspellDictionary(AppOptions.HunspellLanguage);
    UpdateStatusBar(True);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoAddDictionaryClick(Sender: TObject);
var
  AName: String;
begin
  // copied to the user folder and selected
  if AddDictionaryWithDialog(AName) then
  begin
    AppOptions.HunspellLanguage := AName;
    LoadHunspellDictionary(AName);
    FillWithDictionaries(popDictionaries, NIL);
    UpdateStatusBar(True);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoUnicodeSymbolClick(Sender: TObject);
begin
  with (Sender as TMenuItem), AppOptions do
  begin
    LastUnicodeChar := Caption;
    InsertMemoText(LastUnicodeChar);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoInsertUnicodeChar(const C: TUTF8Char);
begin
  with AppOptions do
  begin
    LastUnicodeChar := C;
    InsertMemoText(LastUnicodeChar);
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoSilentZoneClick(Sender: TObject);
begin
  with WAVE do
    if Length(SilentZones) > 0 then
    begin
      with SilentZones[(Sender as TMenuItem).Tag]^ do
        SetSelectionAndPos(Start, Stop);

      DoUpdate;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoMemoPopup(Sender: TObject);
var
  Memo     : TUWMemo;
  Suggests : TStrings;
  i        : Integer;
  mnu      : TMenuItem;
  s        : String;
begin
  // check word under caret
  Memo     := GetMemoFocused;
  Suggests := NIL;

  if Memo = NIL then Exit;
  mnuHunspellSeparator.Visible := False;

  for i := popMemo.Items.Count-1 downto 0 do
    if Copy(popMemo.Items[i].Name, 1, 3) = 'hs_' then
      popMemo.Items[i].Free;

  s := GetMemoWordUnderCaret(Memo);

  if HunspellInstance.Suggest(s, Suggests) then
  begin
    for i := 0 to Suggests.Count-1 do
    begin
      mnu         := TMenuItem.Create(popMemo);
      mnu.Name    := 'hs_' + IntToStr(i);
      mnu.Caption := Suggests[i];
      mnu.OnClick := @DoHunspellItemClick;
      popMemo.Items.Insert(i, mnu);
    end;
    mnuHunspellSeparator.Visible := True;
  end;

  if Suggests <> NIL then Suggests.Free;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoVSTPopup(Sender: TObject);
begin
  mnuNoteSeparator.Visible := (VST.SelectedCount = 1);
  mnuAddNote.Visible       := mnuNoteSeparator.Visible;
  mnuVSTVideo.Visible      := (VST.SelectedCount = 1) and MPV.Core.IsMediaLoaded;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoTranscriptionPopup(Sender: TObject);
begin
  mnuTranscriptionInsertTime.Enabled := (MPV.Core.GetMediaLenInMs > 0);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoWAVEPopup(Sender: TObject);
begin
  with WAVE do
    if IsTimeLineEnabled then
    begin
      actMediaDeleteEntry.Enabled := SelectedItem <> NIL;
      actMediaAddEntry.Enabled := Subtitles.IndexOf(WAVE.CursorPosMS) < 0;
      actMediaSplitEntryAtCursorPosition.Enabled := actMediaDeleteEntry.Enabled;
    end;
  actDeleteShotChangeUpdate(NIL);
  actInsertShotChangeUpdate(NIL);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoVideoPopup(Sender: TObject);
begin
  mnuVideoPopupAR.Assign(mnuVideoAspectRatio);
  mnuVideoPopupSA.Assign(mnuVideoSafeArea);
  mnuVideoPopupAS.Assign(mnuVideoAudioStream);
  mnuVideoPopupAC.Assign(mnuVideoAudioChannel);
  mnuVideoPopupAF.Assign(mnuVideoAudioFilters);
  mnuVideoPopupVF.Assign(mnuVideoVideoFilters);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoAutoBackupTimer(Sender: TObject);
begin
  if (VST.RootNodeCount > 0) then
  begin
    SaveSubtitleAutoBackup;
  end;
  // save the translation memory too (only if it has changes)
  TMX.Save;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.DoStatusTimer(Sender: TObject);
begin
  TimerStatus.Enabled := False;
  // a timed message over the timeline selection info: show the info again
  if FWAVESelInStatus then
    WAVESelectionChange(NIL)
  else
    // the media that wasn't found stays said (see ShowMediaNotFound)
    StatusBar.Panels[0].Text := MediaNotFoundText;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MemoClickLink(Sender: TObject; const ALink: String);
begin
  if Workspace.WorkMode = wmFrames then
    MPV.Core.SeekInMs(EntryToVideoMS(StringToTime(ALink, False, Workspace.FPS.OutputFPS.FPS)))
  else
    MPV.Core.SeekInMs(EntryToVideoMS(StringToTime(ALink)));
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MemoContextPopup(Sender: TObject; MousePos: TPoint; var Handled: Boolean);
begin
  Handled := True;
  with Workspace.Transcription.Memo, ClientToScreen(MousePos) do
    popTranscription.PopUp(X, Y);
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.MemoChange(Sender: TObject);
begin
  with Workspace.Transcription do
    if Assigned(Memo) then
    begin
      actUndo.Enabled := not Memo.Strings.UndoEmpty;
      actRedo.Enabled := not Memo.Strings.RedoEmpty;
    end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.cboActorChange(Sender: TObject);
begin
  if cboActor.Tag = 0 then SetActor;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.cboActorKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = VK_RETURN) and (cboActor.Text <> '') and (cboActor.Items.IndexOf(cboActor.Text) < 0) then
  begin
    cboActor.Items.Add(cboActor.Text);
    Key := 0;
  end;
end;

// -----------------------------------------------------------------------------

procedure TfrmMain.edtQuickActionClickAction(Sender: TObject; const AAction: TAction);
begin
  if AAction <> NIL then AAction.Execute;
end;

// -----------------------------------------------------------------------------

{$IFDEF WINDOWS}
procedure TfrmMain.DoPopupQuickActionList(Sender: TObject);
begin
  CheckColorTheme(TForm(Sender));
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{$IFDEF UNIX}
procedure TfrmMain.DoSaveDialogTypeChange(Sender: TObject);
begin
  if (Sender <> NIL) then
    with TSaveDialog(Sender) do
    begin
      DefaultExt := GetDefaultExtFromFilter(FilterIndex, Filter);
    end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{ TMX }

// -----------------------------------------------------------------------------

procedure TfrmMain.TMXOnFindFinished(Sender: TObject; const ACount: Integer);
begin
  if Assigned(frmTranslationMemory) then
    with frmTranslationMemory do
    begin
      VST.RootNodeCount := ACount;
      VST.Invalidate;
    end;
end;

// -----------------------------------------------------------------------------

{ TBX }

// -----------------------------------------------------------------------------

procedure TfrmMain.TBXOnFindFinished(Sender: TObject; const ACount: Integer);
begin
  if Assigned(frmTBX) then
    with frmTBX do
    begin
      VST.RootNodeCount := ACount;
      VST.Invalidate;
    end;
end;

// -----------------------------------------------------------------------------

{ SubtileAPI OnLoadDataFunc }

// -----------------------------------------------------------------------------

function SAPILoadDataFunc(const AData: Pointer; const ADataClass: ShortString): Integer;
begin
  Result := 0;
  if ADataClass = 'TStringList' then
    Result := formCustomSelectDlg.ExecuteDialog('', lngSelectSheetToUse, TStrings(AData), 0, True);
end;

// -----------------------------------------------------------------------------

{$I formMain_VST.inc}
{$I formMain_WAVE.inc}
{$I formMain_MPV.inc}
{$I formMain_Actions.inc}

// -----------------------------------------------------------------------------

end.

