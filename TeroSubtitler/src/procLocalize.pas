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
 *  Copyright (C) 2023 CM630.
 *}

unit procLocalize;

{$mode ObjFPC}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}

interface

uses
  Classes, SysUtils, LazFileUtils, Forms, Translations, LCLTranslator;

resourcestring

  //CommonControls
  lngbtnClose = 'Close';
  lngbtnCancel = 'Cancel';
  lngbtnSave = 'Save';
  lngbtnLoad = 'Open';
  lngbtnAdd = 'Add';
  lngbtnRemove = 'Remove';
  lngbtnUpdate = 'Update';
  lngbtnDownload = 'Download';

  //CommonStrings
  lngOpenFile = 'Open file';
  lngTMNoEntriesLoaded = 'No entries were loaded from the translation memory. Check that its languages match the selected ones.';
  lngTMEntriesAdded = '%d entries added to the translation memory.';
  lngSaveFile = 'Save file';
  lngSaveSubtitles = 'Save subtitles';
  lngSaveTranslation = 'Save translation';
  lngAllSupportedFiles = 'All supported files';
  lngProjectFile = 'Tero Subtitler Project';
  lngUnableToLoad = 'Error loading file, unrecognized format.';
  lngUnableToLoadURL = 'Unable to load the media from the URL.';
  lngYTDLPSays = 'yt-dlp says:';
  lngURLErrorMoreInfo = 'More information';
  lngDownloadingAudio = 'Downloading the audio...';
  lngChannelMix = 'All channels (mixed)';
  lngChannelLeft = 'Left channel';
  lngChannelRight = 'Right channel';
  lngChannelCenter = 'Center channel (dialogue)';
  lngSeparatingVoice = 'Separating the voice from the music (Demucs)...';
  lngDemucsNotFound = 'Demucs was not found. Install it with "pip install demucs" (it needs Python), then open this window again.';
  lngDemucsFailed = 'Demucs could not separate the voice, the whole audio is transcribed.';
  lngYTDLPCookiesHint = 'If the video needs a signed in session, choose your browser in Settings > Tools > "Browser cookies" and try again.';
  lngYTDLPNoCookies = 'None';
  lngYTDLPSystemBrowser = 'System default browser';
  lngYTDLPBrowserNotSupported = 'not supported';
  lngYTDLPSystemBrowserNotFound = 'Your default browser couldn''t be found, its cookies won''t be used. yt-dlp can take them from: %s.';
  lngYTDLPSystemBrowserNotSupported = 'Your default browser (%s) can''t be used for the cookies, they won''t be used. yt-dlp can take them from: %s.';
  lngYTDLPCookiesChooseHint = 'Choose one of them in Settings > Tools > "Browser cookies" and try again.';
  lngAudioSyncDetectingVoice = 'Looking for the voice in the audio...';
  lngAudioSyncMatching = 'Comparing the entries with the voice...';
  lngAudioSyncInSync = 'The entries are already in sync with the audio.';
  lngAudioSyncOffset = 'Offset: %s s';
  lngAudioSyncSameSpeed = 'Speed: the same as the media';
  lngAudioSyncSpeed = 'Speed: the subtitle is for %s fps and the media is %s fps';
  lngAudioSyncConfidence = 'Confidence: %s (%d%% of the time matches)';
  lngAudioSyncHigh = 'high';
  lngAudioSyncMedium = 'medium';
  lngAudioSyncLow = 'low';
  lngAudioSyncLowWarning = 'The entries and the voice match little, the result may be wrong: check it in the video after applying it (it can be undone).';
  lngAudioSyncNoVoice = 'No voice was found in the audio.';
  lngAudioSyncFailed = 'The audio of the media could not be read.';
  lngAudioSyncNoEntries = 'There are no entries with times to compare with the audio.';
  lngYTDLPCookiesSignIn = 'The cookies of %s were used but the site still asks for a signed in session. Sign in to the site in that browser and try again.';
  lngYTDLPCookiesFailed = 'yt-dlp couldn''t read the cookies of %s. Check that the browser is installed and that you have signed in to the site, or choose another browser in Settings > Tools > "Browser cookies".';
  lngYTDLPCookiesChromiumWindows = 'On Windows, %s encrypts its cookies and locks them while it''s open, so yt-dlp often can''t read them. Close the browser completely (also from the notification area) and try again, or use Firefox.';
  lngYTDLPCookiesSafari = 'To read the Safari cookies, Tero Subtitler needs Full Disk Access: System Settings > Privacy & Security > Full Disk Access, add Tero Subtitler and try again.';
  lngYTDLPNotInstalled = 'yt-dlp, needed to open media from websites, is not installed. Download it now?';
  lngFileNotFound = 'File cannot be found.';
  lngSaveSubtitleError = 'Error trying to save the file.';
  lngFileChanged = 'File has not been saved.';
  lngTranslationFileChanged = 'Translation file has not been saved.';
  lngProjectChanged = 'Project has not been saved.';
  lngAskToSave = '“%s”' + LineEnding + LineEnding + 'Do you wish to save it?';
  lngNoName = 'no name';
  lngWriteDenieded = 'Write denied. Please check folder permissions.';
  lngBackupSaved = 'Backup saved.';
  lngNoEntriesMarked = 'There are no marked entries.';
  lngNoEntriesForced = 'There are no forced entries.';
  lngForcedEntry = 'Forced subtitle';
  lngDeleteEntry = 'Delete entry';
  lngDeleteEntries = 'Delete entries';
  lngDivideEntry = 'Divide entry';
  lngDivideEntries = 'Divide entries';
  lngMarkEntry = 'Mark entry';
  lngMarkEntries = 'Mark entries';
  lngUnmarkEntry = 'Unmark entry';
  lngUnmarkEntries = 'Unmark entries';
  lngDeleteShotChange = 'Delete shot change';
  lngDeleteShotChanges = 'Delete shot changes';
  lngPromptForDeleteLines = 'The selected entries will be deleted.';
  lngShiftTimeMore = 'Shift %dms more';
  lngShiftTimeLess = 'Shift %dms less';
  lngTranscriptionModeExit = 'Exiting transcription mode will lose any unsaved changes.';
  lngSourceModeWarning = 'Switching to source mode will change the format to “Tero Subtitler”, otherwise unsaved translations will be lost.';
  lngSubtitleHasErrorsToFix = 'The current subtitle set contains errors that are recommended to be resolved, but it can be saved.';
  lngSubtitleSpecificationError = 'The current subtitles do not meet the specifications of the format to be saved.';
  lngSubtitleSpecificationErrorFPS = 'Current frame rate does not match.';
  lngSubtitleSpecificationErrorBR = 'There are entries which exceed the line break.';
  lngSpecWillChange = 'The %s specification does not allow some of the formatting used, so these entries will be exported with changes:';
  lngSpecEntries = 'Entries: %s';
  lngSpecMiddleToBottom = 'Middle vertical alignment: only top and bottom are allowed. They will be exported at the bottom.';
  lngSpecMiddleKept = 'Middle vertical alignment: only top and bottom are allowed. They will be exported in the middle anyway.';
  lngSpecHAlignCentered = 'Left or right alignment: only centered text is allowed. They will be exported centered.';
  lngSpecBold = 'Bold: not allowed. It will be removed.';
  lngAboutApp = 'About %s';
  lngMediaNotFound = 'Media not found: %s';
  lngMediaNotFoundLocate = 'Click here to locate it.';
  lngProjectFileNotFound = 'A file of the project cannot be found: %s';
  lngProjectLocateFile = 'It may have been moved, renamed or the project may come from another computer. Do you want to locate it?';
  lngProjectLocateTitle = 'Locate %s';
  lngRoundTimesOnLoadTitle = 'Round the timings to frames?';
  lngRoundTimesOnLoad = 'The file is in milliseconds, and some timings are not on a frame at %1:s FPS (entries: %0:d). Round them to the nearest frame? It can be undone.';
  lngFPSMismatchTitle = 'The frame rates of the subtitle and the video don''t match';
  lngFPSMismatch = 'The subtitle(s) are at %0:s FPS, and the video is %1:s FPS, so the timings will drift. Convert the timings to %1:s FPS? It can be undone.';
  lngFPSMismatchNoTimes = 'The subtitle is at %0:s FPS, and the video is %1:s FPS. It has no timings yet: use %1:s FPS for it?';
  lngFPSMismatchUse = 'Use %s';
  lngFPSMismatchConvert = 'Convert';
  lngFPSMismatchIgnore = 'Ignore';
  lngDontShowAgain = 'Don''t show this again';
  lngElapsedTime = 'Elapsed: %s'; // the time a process has been running (not a time of the video)
  lngVideoSubtitlesTitle = 'The video has subtitle tracks';
  lngVideoSubtitlesFound = 'The video has subtitle tracks that can be opened in Tero (%d). Open one in the stream extractor?';
  lngVideoSubtitlesOpen = 'Show tracks';
  lngVideoSubtitlesIgnore = 'Not now';
  lngSpecUnderline = 'Underline: not allowed. It will be removed.';
  lngSpecStrikeout = 'Strikethrough: not allowed. It will be removed (the text is kept).';
  lngSpecColor = 'Color: not allowed. It will be removed.';
  lngSpecPartialBold = 'Bold in part of the text: only bold in the whole entry is allowed. It will be removed (the text is kept).';
  lngSpecPartialColor = 'Color in part of the text (or several colors): only one color for the whole entry is allowed. It will be removed (the text is kept).';
  lngSpecLineLength = 'Lines longer than %d characters (the maximum per row in the format properties): they may be cut off when displayed.';
  lngSubtitleSpecificationEntries = 'Entries: %s (selected in the list).';
  lngTextFormatted = 'Export formatting?';
  lngNoInternetConnection = 'No Internet connection available';
  lngTranslationFailed = 'Subtitle entries left unchanged because translation failed: %d.';
  lngTranslateEngineOther = 'Other server (OpenAI compatible)';
  lngTranslateEngineOllama = 'Ollama (local)';
  lngAITranslationError = 'The server could not translate: %s';
  lngAITranslationNoModel = 'Write the model to use.';
  lngDeepLAPIKey = 'DeepL API key (the free ones end with ":fx"):';
  lngDeepLNoKey = 'Write your DeepL API key. You can get one, also free, at deepl.com.';
  lngairBefore = 'Before';
  lngairAfter = 'After';
  lngairSummary = 'Entries reviewed: %d. Changes suggested: %d (%d to apply).';
  lngairError = 'The server could not review the entries: %s';
  lngairNotReviewed = 'Entries not reviewed because the server did not answer: %d.';
  lngairNoErrors = 'The model found no errors in the entries reviewed.';
  lngFailedToDownload = 'No content downloaded, missing file or no Internet connection.';
  lngDownloadCanceled = 'Download canceled by user.';
  lngDownloadFailedFile = 'Could not download “%s”.';
  lngDownloadNotOnServer = 'The file is not on the server, it may have been moved or renamed. Try again later.';
  lngDownloadServerError = 'The server could not send the file (error %s). Try again later.';
  lngDownloadNoConnection = 'Check the Internet connection and try again.';
  lngDownloadFolderError = 'The folder “%s” could not be created.';
  lngDownloadDetails = 'Details: %s';
  lngCopyLink = 'Copy the link';
  lngDownloadCompleted = 'Model download completed.';
  lngLanguageDownloadCompleted = 'Language download completed.';
  lngAskDownloadTesseract = 'Tesseract was not found. Download it now?';
  lngTesseractRunError = 'Tesseract could not be run (%s). Check in Settings > Tools that the path is correct and that this version works on your system.';
  lngTesseractLangError = 'Tesseract could not load the language “%s”. Download it again from the languages window.';
  lngAskDownloadGPULibs = 'Download the libraries to use an NVIDIA graphics card (about 1.3 GB)?';
  lngGPULibsOptional = 'These libraries are needed with an NVIDIA card; without them, Faster-Whisper uses the processor.';
  lngExtractAppError = 'Unable to find “%s”. Check in settings if it is configured correctly.';
  lngAutoCropNoBars = 'No black bars were detected in the current frame.';
  lngAddDictionary = 'Add dictionary...';
  lngNoErrorsLogged = 'No errors have been logged.';
  lngscGetSceneDetect = 'PySceneDetect (install)...';
  lngAskDownloadSceneDetect = 'Install PySceneDetect (about 200 MB)?';
  lngSceneDetectOptional = 'It is optional: the built-in detector of Tero Subtitler and FFmpeg don''t need it.';
  lngSceneDetectInstallInfo = 'PySceneDetect is a Python program and Tero Subtitler installs it with pipx, which was not found. Install pipx (macOS: brew install pipx; Linux: sudo apt install pipx) and try again, or install PySceneDetect from a terminal with:'#10#10'pipx install "scenedetect[opencv]"'#10#10'More information at scenedetect.com.';
  lngAskResetSettings = 'Reset all settings to their default values?';
  lngResetSettingsInfo = 'Tero Subtitler will close and the next time it will start as the first time. The current settings are kept in tero.cfg.bak; shortcut presets, profiles, styles and recent files are not changed.';
  lngDiagnosticInfoCopied = 'The diagnostic information was copied to the clipboard. Paste it in your bug report, with the error log if there is one.';
  lngDictionaryFiles = 'Hunspell dictionaries';
  lngNoDictionaryFound = 'No dictionary was found in the file. A Hunspell dictionary is a .dic file with its .aff file next to it (or a LibreOffice .oxt extension).';
  lngAutoCropNoImage = 'The black bars could not be detected. Go to a frame with image (the first ones are usually black) and try again.';
  lngAutoCropApplied = 'Cropped to %dx%d';
  lngSceneDetectNoResults = '“%s” did not return any results. Check that it is installed correctly, with a video backend such as OpenCV, and that it can open this video.';
  lngExtracting = 'Extracting...';
  lngTranscribing = 'Transcribing...';
  lngTextSyncResult = 'Synchronized %d entries (%d of %d words found in the audio).';
  lngatProcess = 'Process';
  lngTextSyncNoWords = 'No words were recognized in the audio, the texts could not be synchronized.';
  lngCustomEngine = 'Custom command';
  lngCustomEngineCommand = 'Command (%s: WAV, %s: SRT, %s: language):';
  lngCustomEngineNoOutput = 'The command finished without writing a subtitle file. Maybe no speech was detected in the audio.';
  lngPlainTextEachLine = 'Line';
  lngPlainTextEachParagraph = 'Paragraph (separated by a blank line)';
  lngPlainTextAutomatic = 'Sentence (smart segmentation, using the conventions)';
  lngPlainTextEntries = '%d entries';
  lngPlainTextFiles = 'Text files';
  lngPlainTextAllFiles = 'All files';
  lngDetectDialogSegmentsWarning = 'Attempting to detect dialogue segments deletes all entries from the list.';
  lngEntry = 'Entry %d';
  lnglibMPVError = 'Unable to find the required libraries to run the embedded mpv player. Please download them.';
  lnglibMPVVersionError = 'Could not initialize libmpv. Check if the right library was installed.';
  lngSpellCheckFinished = 'Spell check finished.';
  lngDetect = 'Auto-detect';
  lngSpeakerN = 'Speaker %d';
  lngNotes = 'Notes';
  lngDeleteNote = 'Delete note';
  lngOpenVideoFromURL = 'Open media from';
  lngURL = 'URL';
  lngSupportedSites = 'Supported sites';
  lngWebVideoUnsupported = 'The media format is not supported for playback in the web browser.';
  lngNewShortCutPreset = 'Enter a name for your shortcuts preset';
  lngNewShortCutPresetName = 'Name';
  lngFolderNotEmpty = 'The folder is not empty.';
  lngContinueAnyway = 'Continue?';
  lngEntryStartedAt = 'Entry started at %s';
  lngEntryEndedAt = 'Entry ended in %s';
  lngNotLocated = 'Not located.';
  lngFailed = 'Failed.';
  lngSuccess = 'Success.';
  lngNewVersionFound = 'A new version was found.';
  lngSeeChangeList = 'Do you want to see the changelog?';
  lngNoNewVersion = 'You''re using the latest version.';
  lngErrorExecuting = 'Error executing “%s”.';
  lngFeatureNotAvailableFromURL = 'Function not available for online media.';
  lngMultipleTracksDetected = 'Multiple tracks detected';
  lngSelectTrackToUse = 'Select the track to use:';
  lngSelectFPSToUse = 'Select FPS to use:';
  lngFPSGuessed = 'The timings of this subtitle file match %s FPS. Use this video rate?';
  lngSelectEncodingToUse = 'Select encoding:';
  lngSelectSheetToUse = 'Select sheet to use:';
  lngWriteStatus = 'Writing %d/%d';
  lngShortCutInUse = 'Shortcut currently used in “%s”.';
  lngAdditionalParams = 'Additional params:';
  lngLine = 'Line:';
  lngFileSavedSuccessfully = 'File saved successfully.';
  lngOperationFailed = 'Job %d/%d fail with code %d.';
  lngOperationCancelled = 'Operation cancelled.';
  lngOperationCompleted = 'Operation completed.';
  lngVideoGenerationFailed = 'Video generation failed.';
  lngVideoErrorAOInitFailed = 'Initializing the audio output failed.';
  lngVideoErrorVOInitFailed = 'Initializing the video output failed.';
  lngVideoErrorNothingToPlay = 'There was no audio or video stream to play.';
  lngVideoHasNoAudio = 'This video has no audio track, there is no waveform to extract.';
  lngOpenContainingFolder = 'Open containing folder';
  lngAdditionalOption = 'Additional option';
  lngHHMMSSZZZ = 'Media [HH:MM:SS.ZZZ]';
  lngHHMMSSFF = 'SMPTE [HH:MM:SS:FF]';
  lngDropFrame = 'DF';

  //AppStrings
  lngasTextChars = 'Text (%s characters at %.2f CPS):';
  lngasText = 'Text';
  lngasTranslationChars = 'Translation (%s characters at %.2f CPS):';
  lngasTranslation = 'Translation';
  lngasLineSelected = '%d entries selected / %d';
  lngasTimelineSelection = 'Selection: %s - %s, duration %s (%d frames)';
  lngasBadValues = 'Bad values';
  lngasTimeTooLong = 'Duration too long';
  lngasTimeTooShort = 'Duration too short';
  lngasGapTooShort = 'Gap too short';
  lngasMaxCPS = 'Too many characters per second';
  lngasOverlappingWithPrev = 'Overlapping with previous entry';
  lngasOverlappingWithNext = 'Overlapping with following entry';
  lngasFixTags = 'Invalid or incomplete tags';
  lngasUnnecessarySpaces = 'Unnecessary spaces';
  lngasUnnecessaryDots = 'Unnecessary dots';
  lngasRepeatedChars = 'Repeated character';
  lngasProhibitedChars = 'Contains a prohibited character';
  lngasHearingImpaired = 'Hearing impaired';
  lngasBreakLongLines = 'Line(s) too long';
  lngasRepeatedEntry = 'Repeated entry';
  lngasEllipsesSingleSmartCharacter = 'Ellipses dots instead of Unicode character';
  lngasMaxLines = 'Maximum number of lines exceeded';
  lngasOCR = 'OCR error';
  lngasWaveformText = 'Click here to use timeline';
  lngasSpectrogramMissing = 'No spectrogram for this audio: extract the audio again to see it';
  lngasVideoLen = '%s (%s FPS)';
  lngasVideoLenSMPTE = '%s (%s FPS/SMPTE)';
  lngasReadingVideoFile = 'Reading media file...';
  lngasLoadingVideoFromURL = 'Loading media from URL (yt-dlp)... %s';
  lngasCheckingURL = 'Checking the URL with yt-dlp...';
  lngasCustom = 'Custom';

  //VideoOCRStrings
  lngVideoOCRTitle = 'Hardcoded subtitles (OCR)';
  lngVideoOCRBottomQuarter = 'Bottom quarter of the frame';
  lngVideoOCRBottomThird = 'Bottom third of the frame';
  lngVideoOCRBottomHalf = 'Bottom half of the frame';
  lngVideoOCRTopThird = 'Top third of the frame';
  lngVideoOCRWholeFrame = 'Whole frame';
  lngVideoOCRCustomArea = 'Custom';
  lngVideoOCREveryFrame = 'Every frame (exact times)';
  lngVideoOCREvery2Frames = 'Every 2 frames';
  lngVideoOCREvery4Frames = 'Every 4 frames (faster)';
  lngVideoOCRTextFound = 'Text found in this frame (in green).';
  lngVideoOCRNoTextFound = 'No text found in this frame. Choose a frame with a subtitle, or lower the brightness if the subtitle is not white.';
  lngVideoOCRNothingFound = 'No hardcoded subtitles were found. Check the search area and the brightness in the preview, on a frame with a subtitle.';
  lngVideoOCRReadError = 'The video could not be read (%s).';

  //Dolby Vision metadata
  lngDoViNotLoaded = 'Open a Dolby Vision XML to use this tool.';
  lngDoViInfo = '%d shots at %s FPS, from %s to %s (record timecode).';
  lngDoViBadTimecode = 'Invalid timecode or frame number.';
  lngDoViPosInShot = '%s is the frame %d of %d of “%s”.';
  lngDoViPosAtCut = '%s is the first frame of “%s” (a cut).';
  lngDoViPosOutside = '%s is not in any shot.';
  lngDoViApplied = '%d shots changed, %d removed.';
  lngDoViCheckMoved = '%s  “%s”: the shot change is at %s (%s frames)';
  lngDoViCheckNoShotChange = '%s  “%s”: no shot change near the cut';
  lngDoViCheckNoCut = '%s  shot change without a cut in the metadata (in “%s”)';
  lngDoViCheckOK = 'All the cuts match the shot changes of the video.';
  lngDoViCheckCount = '%d differences.';
  lngDoViNoShotChanges = 'There are no shot changes. Detect them first.';
  lngDoViSaveOnlyDoVi = 'Only a Dolby Vision XML opened in Tero Subtitler can be saved in this format.';
  lngDoViSaveProblems = 'The shots are not contiguous: %d gaps, %d overlaps, %d without frames and %d new entries (written as copies of the previous shot). The first one is the entry %d.';
  lngDoViSaveAnyway = 'Do you want to save it anyway?';
  lngDoViMoveCutNotAdjacent = 'Only a cut between two contiguous shots can be moved.';

  //AboutStrings
  lngabVersion = 'version %s'+ LineEnding + LineEnding + 'Compiled at %s on %s' + LineEnding + 'Compiler version: %s' + LineEnding + 'Target CPU: %s';
  lngabCommit = 'Commit: %s';
  lngabCopied = 'Copied!';

  //AdjustSubtitleStrings
  lngIndex = '#';
  lngOldTime = 'Old time';
  lngNewTime = 'New time';

  //AutomaticDurationsStrings
  lngNewDurationAll = 'New duration in all cases';
  lngNewDurationGreater = 'New duration is greater than original';
  lngNewDurationSmaller = 'New duration is smaller than original';

  //BatchConvertStrings
  lngbcFileName = 'File name';
  lngbcFileFormat = 'Format';
  lngbcFileState = 'Status';

  //CustomFormatStrings
  lngcfsTime = 'Time';
  lngcfsFrames = 'Frames';

  //FixSubtitlesStrings
  lngfsetUnnecessarySpaces = 'Remove unnecessary spaces';
  lngfsetUnnecessaryDots = 'Remove unnecessary dots';
  lngfsetFixTags = 'Fix invalid tags';
  lngfsetTimeTooShort = 'Fix durations too short';
  lngfsetTimeTooLong = 'Fix durations too long';
  lngfsetOverlapping = 'Fix overlapping display times';
  lngfsetBadValues = 'Fix bad timing values';
  lngfsetUnbreak = 'Remove line breaks if %d characters not exceeded';
  lngfsetBreakLongLines = 'Break overlong lines';
  lngfsetEmpty = 'Remove empty entries';
  lngfsetEllipsesSingleSmartCharacter = 'Convert ellipsis dots to Unicode character';
  lngfsetProhibitedChars = 'Remove entries with %s';
  lngfsetHearingImpaired = 'Remove text for hearing impaired';
  lngfsetRepeatedEntry = 'Remove repeated entries';
  lngfsetRepeatedChars = 'Remove repeated characters';
  lngfsetIncompleteHyphenText = 'Remove incomplete hyphenated line';
  lngfsetSpaceOfOpeningHyphen = 'Spacing of opening hyphen';
  lngfsetRemoveSpacesWithinBrackets = 'Remove spaces within brackets';
  lngfsetFixInterrobang = 'Fix interrobang: !? -> ?!';
  lngfsetOCR = 'Fix common OCR errors';
  lngfsetSnapToShotChanges = 'Snap times to shot changes';
  lngfsetSnapToShotChangesInCue = 'Snap In Cue to shot change';
  lngfsetSnapToShotChangesOutCue = 'Snap Out Cue to shot change';
  lngfsetSnapToShotChangesInCueAway = 'Snap In Cue away from shot change';
  lngfsetChaining = 'Chaining entries';
  lngfsetCleanupTags = 'Cleanup tags';
  lngfsetStraightToCurlyQuotes = 'Straight quotes to curly: "" -> “”';
  lngfsetCurlyToStraightQuotes = 'Curly quotes to straight: “” -> ""';
  lngfsetFixBrackets = 'Fix brackets: switched, mismatched or empty';
  lngfsIndex = '#';
  lngfsAction = 'Action';
  lngfsCurrent = 'Current';
  lngfsAfter = 'After';
  lngfsAddSpacing = 'Add spacing';
  lngfsRemoveSpacing = 'Remove spacing';
  lngfsTotalErrors = 'Total errors: %d (displayed: %d)';

  //FormatPropertiesStrings
  lngfoCenter = 'Center';
  lngfoLeft = 'Left';
  lngfoRight = 'Right';
  lngfoUndefined = 'Undefined';
  lngfoOpenSubtitling = 'Open subtitling';
  lngfoLevel1Teletext = 'Level-1 teletext';
  lngfoLevel2Teletext = 'Level-2 teletext';
  lngfoLatin = 'Latin';
  lngfoLatinCyrillic = 'Latin/Cyrillic';
  lngfoLatinArabic = 'Latin/Arabic';
  lngfoLatinGreek = 'Latin/Greek';
  lngfoLatinHebrew = 'Latin/Hebrew';

  //HeaderStrings
  lnghIndex = '#/Gap';
  lnghTimes = 'Times';
  lnghDuration = 'Duration';
  lnghStyleAndActor = 'Style/Actor';
  lnghText = 'Text';
  lnghTranslation = 'Translation';
  lnghCPS = 'CPS';
  lnghWPM = 'WPM';
  lnghCPL = 'CPL';

  //ModifySelectionStrings
  lngmsContains = 'Contains';
  lngmsStartsWith = 'Starts with';
  lngmsEndsWith = 'Ends with';

  //MultipleReplaceStrings
  lngmrFind = 'Find';
  lngmrReplaceWith = 'Replace with';
  lngmrRegExpr = 'R. Expression';

  //QualityCheckStrings
  lngqcIndex = '#';
  lngqcRule = 'Broken rule';
  lngqcCPS = 'CPS (characters-per-second)';
  lngqcWPM = 'WPM (words-per-minute)';
  lngqcCPL = 'CPL (characters-per-line)';
  lngqcMaximumLines = 'Maximum lines';
  lngqcMinimumDuration = 'Minimum duration';
  lngqcMaximumDuration = 'Maximum duration';
  lngqcGAP = 'Gap Minimum duration';
  lngqcBrackets = 'Brackets: switched, mismatched, empty or unbalanced';

  //RestoreBackupStrings
  lngrbDateTime = 'Date / Time';
  lngrbFilename = 'File name';

  //SettingsStrings
  lngssGeneral = 'General';
  lngssConventions = 'Conventions';
  lngssAppearance = 'Appearance';
  lngssShortcuts = 'Shortcuts';
  lngssMPV = 'Media player';
  lngssTools = 'Tools';
  lngssFileTypeAssociations = 'File types';
  lngssAutoMode = 'Automatic';
  lngssLightMode = 'Light mode';
  lngssDarkMode = 'Dark mode';
  lngssListMode = 'List';
  lngssBlockMode = 'Block';
  lngssIconSizeDefault = 'Default (16 px)';
  lngssIconSizePx = '%d px';

  //StylesStrings
  lngstNewStyle = 'New style';
  lngstInvalidStyleName = 'Each style needs a name, different from the others.';
  lngstSSAv4 = 'SSA v4 styles: only the columns of the file are saved.';
  lngssFrames = 'Frames';
  lngssMilliseconds = 'Milliseconds';
  lngssShortCutNone = 'None';
  lngssDefaultFont = '(Default)';

  //ShotChangesStrings
  lngscFrames = 'Frames';
  lngscSeconds = 'Seconds';
  lngscMilliseconds = 'Milliseconds';
  lngscHHMMSSZZZ = 'HH:MM:SS.ZZZ';
  lngscHHMMSSFF = 'HH:MM:SS:FF';
  lngscEDL = 'Edit Decision Lists';
  lngscShotChanges = 'Text files';
  lngscShotChangesFile = 'Text file';
  lngscRemoveAll = 'Remove all the shot changes?';
  lngscRemoveAllInfo = 'They will be removed from the list and from the timeline.';
  lngscXML = 'XML';
  lngscCSV = 'CSV';
  lngscBuiltin = 'Tero (built-in)';

  //ShortCutCategoryStrings
  lngscEdit = 'Edit';
  lngscEditor = 'Editor';
  lngscFile = 'File';
  lngscFind = 'Find';
  lngscHelp = 'Help';
  lngscSelect = 'Select';
  lngscEntries = 'Entries';
  lngscText = 'Text';
  lngscTimings = 'Timings';
  lngscTools = 'Tools';
  lngscMedia = 'Media';
  lngscVideoFilters = 'Video filters';
  lngscAudioFilters = 'Audio filters';
  lngscView = 'View';
  lngscWaveform = 'Timeline';

  //SpellCheckStrings
  lngspCurrentLine = '# %d';

  //Statistics
  lngstNumberOfEntries = 'Number of entries: %d';
  lngstNumberOfWords = 'Number of words: %d';
  lngstNumberOfCharacters = 'Number of characters: %d';
  lngstEntriesWithoutText = 'Entries without text: %d';
  lngstTotalDuration = 'Total duration: %s';
  lngstTotalCharactersPerSecond = 'Total characters per second: %.2f';
  lngstShortestLine = 'Shortest line: %d (#%d)';
  lngstLongestLine = 'Longest line: %d (#%d)';
  lngstShortestDuration = 'Shortest duration: %s (#%d)';
  lngstLongestDuration = 'Longest duration: %s (#%d)';
  lngstDurationAverage = 'Duration average: %s';
  lngstShortestCharactersPerSecond = 'Shortest characters per second: %.2f (#%d)';
  lngstLongestCharactersPerSecond = 'Longest characters per second: %.2f (#%d)';
  lngstCharactersPerSecondAverage = 'Characters per second average: %.2f';
  lngstShortestWordsPerMinute = 'Shortest words per minute: %.2f (#%d)';
  lngstLongestWordsPerMinute = 'Longest words per minute: %.2f (#%d)';
  lngstWordsPerMinuteAverage = 'Words per minute average: %.2f';
  lngstShortestGap = 'Shortest gap: %s (#%d)';
  lngstLongestGap = 'Longest gap: %s (#%d)';
  lngstGapAverage = 'Gap average: %s';

  //StatusBar
  lngsbSpellCheckerLanguage = 'Spell checker language';

  //StreamExtractor
  lngseID = 'ID';
  lngseKind = 'Type';
  lngseLanguage = 'Language';
  lngseCodec = 'Format';
  lngseOutput = 'Output';
  lngseAnalyzingFile = 'Analyzing file...';

  //EmbedSubtitles
  lngesTrack = 'Track';
  lngesTitle = 'Title';
  lngesDefault = 'Default';
  lngesForced = 'Forced';
  lngesVideoTrack = 'Existing track #%d';
  lngesTeroSubtitle = 'Subtitle open in Tero';
  lngesTeroTranslation = 'Translation open in Tero';
  lngesImageNotInMP4 = 'MP4 and MOV can only hold text subtitles. Image tracks (Blu-ray, DVD, DVB) need Matroska.';
  lngesImageTracksUnchecked = 'The image tracks were unchecked: MP4 and MOV can only hold text subtitles.';
  lngesVobSubFiles = 'The .sub file of %s was not found: VobSub needs the .idx and the .sub.';
  lngesCantReadFile = 'The subtitle file %s could not be read.';
  lngesSameFile = 'Choose another name: the new video can''t replace the one it is made from.';
  lngesFailed = 'The subtitles could not be added to the video.';

  //TimeExpanderStrings/CompareStrings
  lngteExpand = 'Expand';
  lngteReduce = 'Reduce';
  lngteText = 'Text';
  lngteIndex = 'Index';
  lngteInitialTime = 'Initial time';
  lngteFinalTime = 'Final time';

  //TranslationMemoryStrings
  lngOriginal = 'Original';
  lngTranslated = 'Translated';
  lngPercent = 'Percent';

  //VideoDubbingStrings
  lngvdVoice = 'Voice';
  lngvdGeneratingTTS = 'Generating text to speech...';
  lngvdGeneratingVideo = 'Generating video dubbing...';
  lngvdQuotaExceeded = 'We couldn''t process this request because you''ve exceeded your quota.';

  //VideoInfoStrings
  lngviFile = 'File: %s';
  lngviFolder = 'Folder: %s';
  lngviDuration = 'Duration: %s (%d frames)';
  lngviFPS = 'FPS: %s';
  lngviResolution = 'Resolution: %dx%d';
  lngviVideoTracks = 'Video tracks: %d';
  lngviAudioTracks = 'Audio tracks: %d';
  lngviSubtitleTracks = 'Subtitle tracks: %d';

  //ViewProperties
  lngvpProperties = 'Subtitle properties';
  lngvpInputFPS = 'Input FPS';
  lngvpOutputFPS = 'Output FPS';
  lngvpFormat = 'Format';
  lngvpEncoding = 'Encoding';

  //WizardStrings
  lngwizLanguage = 'Language';

  //TipStrings
  lngtTip1 = 'Tip: Use <%s/%s> to go to previous/next entry';
  lngtTip2 = 'Tip: Use <%s> for a web word reference';
  lngtTip3 = 'Tip: Use <%s> dock/undock media window';
  lngtTip4 = 'Tip: Use <%s> dock/undock waveform window';

function AppNameD: String;
function LocalizeCategory(const aCategory: String): String;
function GetGUILangIndex(const aLngList: TStrings; LangId: String): Integer;
function GetPOLanguage(const AFileName: String): String;
function GetPOLanguageNameFromID(const LangID: String): String;

procedure SetGUILanguage;

// -----------------------------------------------------------------------------

implementation

uses
  UWSystem.Globalization, ActnList, procTypes, procConfig, formMain, TypInfo,
  contnrs, LResources, procWorkspace
  {$IFDEF DARWIN}, CocoaAll{$ENDIF};

// -----------------------------------------------------------------------------

{ Original texts of the forms }

// A translation (.po) doesn't change what it doesn't have (an untranslated
// or new text): changing the language at runtime, those texts kept the ones
// of the previous language, a mixture of languages until restarting. The
// original texts (english) of the forms are saved the first time and set
// again before each translation, the resource strings are reset too.

type
  TOriginalTexts = class(TUpdateTranslator)
  private
    FForms: TFPList;            // the forms saved...
    FTables: TFPList;           // ...and their texts, TFPStringHashTable
    FTexts: TFPStringHashTable; // the current one: "instance.property" -> "class|name|text"
    FRestore: Boolean;
    procedure Walk(const AForm: TCustomForm);
  public
    constructor Create;
    destructor Destroy; override;
    procedure TranslateStringProperty(Sender: TObject; const Instance: TPersistent;
      PropInfo: PPropInfo; var Content: string); override;
    procedure Prune;
    procedure Save(const AForm: TCustomForm);
    procedure Restore(const AForm: TCustomForm);
  end;

var
  OriginalTexts: TOriginalTexts = NIL;

// -----------------------------------------------------------------------------

function InstanceID(const Instance: TPersistent): String;
begin
  // the class and the name too: the address alone can be of another object
  // created later (a component freed and a new one in its place)
  Result := Instance.ClassName + '|';
  if Instance is TComponent then
    Result := Result + TComponent(Instance).Name;
  Result := Result + '|';
end;

// -----------------------------------------------------------------------------

function IsPlaceholder(const Instance: TPersistent; const Content: String): Boolean;
begin
  // the name of the control (or of its owner, "mmoText" of its label) left by
  // the designer: a text set at runtime, not saved
  Result := False;
  if Instance is TComponent then
    with TComponent(Instance) do
      Result := (Content = Name) or (Assigned(Owner) and (Content = Owner.Name));
end;

// -----------------------------------------------------------------------------

constructor TOriginalTexts.Create;
begin
  inherited Create;
  FForms   := TFPList.Create;
  FTables  := TFPList.Create;
  FTexts   := NIL;
  FRestore := False;
end;

// -----------------------------------------------------------------------------

destructor TOriginalTexts.Destroy;
var
  i: Integer;
begin
  for i := 0 to FTables.Count-1 do
    TFPStringHashTable(FTables[i]).Free;
  FTables.Free;
  FForms.Free;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TOriginalTexts.TranslateStringProperty(Sender: TObject;
  const Instance: TPersistent; PropInfo: PPropInfo; var Content: string);
var
  Key, ID: String;
  Node: THTStringNode;
begin
  if FTexts = NIL then Exit;
  Key  := IntToHex(PtrUInt(Instance), 16) + '.' + PropInfo^.Name;
  ID   := InstanceID(Instance);
  Node := THTStringNode(FTexts.Find(Key));
  if FRestore then
  begin
    if (Node <> NIL) and Node.Data.StartsWith(ID) then
      Content := Copy(Node.Data, Length(ID)+1, MaxInt);
  end
  else if (Node = NIL) and (Content <> '') and not IsPlaceholder(Instance, Content) then
    FTexts.Add(Key, ID + Content);
end;

// -----------------------------------------------------------------------------

procedure TOriginalTexts.Walk(const AForm: TCustomForm);
var
  Old: TAbstractTranslator;
begin
  // UpdateTranslation uses the global translator
  Old := LRSTranslator;
  LRSTranslator := Self;
  try
    UpdateTranslation(AForm);
  finally
    LRSTranslator := Old;
  end;
end;

// -----------------------------------------------------------------------------

procedure TOriginalTexts.Prune;
var
  i, f: Integer;
  Found: Boolean;
begin
  // the forms closed (freed)
  for i := FForms.Count-1 downto 0 do
  begin
    Found := False;
    for f := 0 to Screen.CustomFormCount-1 do
      if Pointer(Screen.CustomForms[f]) = FForms[i] then
      begin
        Found := True;
        Break;
      end;
    if not Found then
    begin
      TFPStringHashTable(FTables[i]).Free;
      FTables.Delete(i);
      FForms.Delete(i);
    end;
  end;
end;

// -----------------------------------------------------------------------------

procedure TOriginalTexts.Save(const AForm: TCustomForm);
begin
  if FForms.IndexOf(AForm) >= 0 then Exit;
  FTexts := TFPStringHashTable.Create;
  FForms.Add(AForm);
  FTables.Add(FTexts);
  FRestore := False;
  try
    Walk(AForm);
  finally
    FTexts := NIL;
  end;
end;

// -----------------------------------------------------------------------------

procedure TOriginalTexts.Restore(const AForm: TCustomForm);
var
  i: Integer;
begin
  i := FForms.IndexOf(AForm);
  if i < 0 then Exit;
  FTexts   := TFPStringHashTable(FTables[i]);
  FRestore := True;
  try
    Walk(AForm);
  finally
    FTexts   := NIL;
    FRestore := False;
  end;
end;

// -----------------------------------------------------------------------------

{ Captions taken from an action }

// The menu items, buttons... with an action show its caption, but they aren't
// in the .po (their caption isn't saved in the .lfm). Translating the forms
// already open (SetDefaultLang, at startup too: the main form is created
// before), UpdateTranslation walks them anyway; TPOFile.Translate doesn't find
// their identifier and looks the text up by the english one, taking the
// translation of the first entry with that text, even of another window: the
// caption stops following its action (#540, Edit > Cut showed the translation
// of the "Cut" checkbox of Generate video). The ones that showed the caption
// of their action are saved before and get it again after.

function GetActionOf(const AComponent: TComponent): TCustomAction;
var
  Obj: TObject;
begin
  Result := NIL;
  if not IsPublishedProp(AComponent, 'Action') or
    not IsPublishedProp(AComponent, 'Caption') then Exit;
  Obj := GetObjectProp(AComponent, 'Action');
  if Obj is TCustomAction then
    Result := TCustomAction(Obj);
end;

// -----------------------------------------------------------------------------

procedure SaveActionCaptions(const AList: TFPList);
var
  f, i: Integer;
  C: TComponent;
  A: TCustomAction;
begin
  for f := 0 to Screen.CustomFormCount-1 do
    for i := 0 to Screen.CustomForms[f].ComponentCount-1 do
    begin
      C := Screen.CustomForms[f].Components[i];
      A := GetActionOf(C);
      if (A <> NIL) and (GetStrProp(C, 'Caption') = A.Caption) then
        AList.Add(C);
    end;
end;

// -----------------------------------------------------------------------------

procedure RestoreActionCaptions(const AList: TFPList);
var
  i: Integer;
  C: TComponent;
  A: TCustomAction;
begin
  for i := 0 to AList.Count-1 do
  begin
    C := TComponent(AList[i]);
    A := GetActionOf(C);
    if (A <> NIL) and (GetStrProp(C, 'Caption') <> A.Caption) then
      SetStrProp(C, 'Caption', A.Caption);
  end;
end;

// -----------------------------------------------------------------------------

//Returns the app name + a dot
function AppNameD: String;
begin
  Result := ExtractFileNameOnly(Application.Exename) + '.';
end;

// -----------------------------------------------------------------------------

function ResStringDefault(aResString: PString): String;
var
  resstr: PResourceStringRecord;
begin
  resstr := PResourceStringRecord(PPtrUInt(aResString)-1);
  Result := resstr^.DefaultValue;
end;

// -----------------------------------------------------------------------------

function LocalizeCategory(const aCategory: String): String;
begin
  Result := aCategory;

  if aCategory = ResStringDefault(@lngscEdit) then Exit(lngscEdit);
  if aCategory = ResStringDefault(@lngscEditor) then Exit(lngscEditor);
  if aCategory = ResStringDefault(@lngscFile) then Exit(lngscFile);
  if aCategory = ResStringDefault(@lngscFind) then Exit(lngscFind);
  if aCategory = ResStringDefault(@lngscHelp) then Exit(lngscHelp);
  if aCategory = ResStringDefault(@lngscSelect) then Exit(lngscSelect);
  if aCategory = ResStringDefault(@lngscEntries) then Exit(lngscEntries);
  if aCategory = ResStringDefault(@lngscText) then Exit(lngscText);
  if aCategory = ResStringDefault(@lngscTimings) then Exit(lngscTimings);
  if aCategory = ResStringDefault(@lngscTools) then Exit(lngscTools);
  if aCategory = ResStringDefault(@lngscMedia) then Exit(lngscMedia);
  if aCategory = ResStringDefault(@lngscVideoFilters) then Exit(lngscVideoFilters);
  if aCategory = ResStringDefault(@lngscAudioFilters) then Exit(lngscAudioFilters);
  if aCategory = ResStringDefault(@lngscView) then Exit(lngscView);
  if aCategory = ResStringDefault(@lngscWaveform) then Exit(lngscWaveform);
  // the categories of the actions in the .lfm are still 'Video' and
  // 'Waveform', the texts were renamed to Media and Timeline: they weren't
  // found and were shown in english (Settings > Shortcuts, #506)
  if aCategory = 'Video' then Exit(lngscMedia);
  if aCategory = 'Waveform' then Exit(lngscWaveform);
end;

// -----------------------------------------------------------------------------

function GetGUILangIndex(const aLngList: TStrings; LangId: String): Integer;
var
  langs: TStringArray;
  i: Integer;
begin
  Result := -1;
  for i := 0 to aLngList.Count-1 do
  begin
    langs := aLngList.Strings[i].Split([';']);
    if (Length(langs) > 0) and (LangId = langs[0]) then
      Exit(i);
  end;
end;

// -----------------------------------------------------------------------------

function GetPOLanguage(const AFileName: String): String;
var
  pofile: TPoFile;
  L: TStringList;
  i: Integer;
  sa: TStringArray;
begin
  Result := '';
  L := TStringList.Create;
  try
    pofile := TPoFile.Create(AFileName);
    try
      L.Text := pofile.Header.Translation;
    finally
      pofile.Free;
    end;

    for i := 0 to L.Count - 1 do
    begin
      sa := L[i].Split(':');
      if (Length(sa) = 2) then
        case sa[0] of
          'Language' : begin
                         Result := Trim(sa[1]);
                         Break;
                       end;
        end;
    end;
  finally
    L.Free;
  end;
end;

// -----------------------------------------------------------------------------

function GetPOLanguageNameFromID(const LangID: String): String;
begin
  Result := GetCultureDisplayName(LangID.Replace('_', '-'));
end;

// -----------------------------------------------------------------------------

{$IFDEF DARWIN}
//Sets AppleLanguages for the app, so the menu items created by macOS
//(Enter Full Screen, Minimize, Dock menu...) follow the GUI language.
//Takes effect on the next launch.
procedure SetMacAppleLanguages(const ALang: String);
var
  Code: String;
begin
  Code := LowerCase(StringReplace(ALang, '_', '-', [rfReplaceAll]));
  if Code = '' then
    Code := 'en'
  else if (Code = 'zh-cn') or (Code = 'zh-sg') or (Code = 'zh-hans') then
    Code := 'zh-Hans'
  else if (Code = 'zh-tw') or (Code = 'zh-hk') or (Code = 'zh-hant') then
    Code := 'zh-Hant'
  else if Code = 'pt-br' then
    Code := 'pt-BR'
  else if Pos('-', Code) > 0 then
    Code := Copy(Code, 1, Pos('-', Code)-1);

  NSUserDefaults.standardUserDefaults.setObject_forKey(
    NSArray.arrayWithObject(NSString.stringWithUTF8String(PChar(Code))),
    NSString.stringWithUTF8String('AppleLanguages'));
  NSUserDefaults.standardUserDefaults.synchronize;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

procedure SetGUILanguage;
var
  i: Integer;
  ActionCaptions: TFPList;
begin
  for i := 0 to frmMain.ActionList.ActionCount-1 do
    with TAction(frmMain.ActionList.Actions[i]) do
      Hint := '';

  // the original texts first (see TOriginalTexts): the forms open now, saved
  // the first time (the main form at startup, still in english)
  if OriginalTexts = NIL then
    OriginalTexts := TOriginalTexts.Create;
  OriginalTexts.Prune;
  for i := 0 to Screen.CustomFormCount-1 do
  begin
    OriginalTexts.Save(Screen.CustomForms[i]);
    OriginalTexts.Restore(Screen.CustomForms[i]);
  end;
  ResetResourceTables;

  ActionCaptions := TFPList.Create;
  try
    SaveActionCaptions(ActionCaptions);
    SetDefaultLang(AppOptions.GUILanguage, LanguageFolder);
    RestoreActionCaptions(ActionCaptions);
  finally
    ActionCaptions.Free;
  end;
  {$IFDEF DARWIN}
  SetMacAppleLanguages(AppOptions.GUILanguage);
  {$ENDIF}
  UpdateCommonActionString;
  {$IFDEF DARWIN}
  // the application menu of macOS says "About <app name>", as other apps
  // (tester list of 14/12)
  frmMain.actAbout.Caption := Format(lngAboutApp, [Application.Title]);
  {$ENDIF}

  for i := 0 to frmMain.ActionList.ActionCount-1 do
    with TAction(frmMain.ActionList.Actions[i]) do
      if Hint <> '' then
        Hint := Caption + LineEnding + LineEnding + Hint
      else
        Hint := Caption;

  // the text of the empty timeline is set by code, but the translation of
  // the form (or its original texts) sets again the one of the .lfm, and at
  // startup it was assigned before loading the language: in english (#506)
  frmMain.WAVE.EmptyText := lngasWaveformText;
  frmMain.WAVE.SpectrogramMissingText := lngasSpectrogramMissing;

  // the translation also sets again the caption of the main form from the
  // .lfm ("tero"): the window title is rebuilt here, after each change of
  // language, also the one of the wizard at the first start (Windows)
  RefreshAppTitle;
end;

// -----------------------------------------------------------------------------

initialization

// -----------------------------------------------------------------------------

finalization
  FreeAndNil(OriginalTexts);

// -----------------------------------------------------------------------------

end.
