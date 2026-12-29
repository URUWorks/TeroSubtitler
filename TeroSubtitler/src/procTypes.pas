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

unit procTypes;

{$mode ObjFPC}{$H+}
{$I channel.inc}

interface

uses
  Classes, SysUtils, Graphics, LCLType, UWSubtitleAPI, UWSubtitleAPI.Formats,
  BGRABitmap, procConventions, UWSubtitleAPI.TMX, UWSubtitleAPI.TBX, procMRU,
  WAVDisplayer, ATSynEdit, Forms, Types, UWSystem.TimeUtils;

const

  ProgramName       = 'Tero Subtitler';
  ProgramWebsite    = 'https://uruworks.net';
  ProgramHelpURL    = 'https://help.uruworks.net';
  ProgramUpdateURL  = 'https://raw.githubusercontent.com/URUWorks/TeroSubtitler/main/version.txt';
  ProgramReleaseURL = 'https://github.com/URUWorks/TeroSubtitler/releases';
  ProgramCommitURL  = 'https://github.com/URUWorks/TeroSubtitler/commit/';
  // the commit this build comes from: the workflows (nightly, release) set the
  // TERO_COMMIT environment variable for the compiler; empty in local builds
  BuildCommit       = {$I %TERO_COMMIT%};
  // Video > Safe area (MPVOptions.SafeArea)
  saNone    = 0;
  saEBU     = 1; // EBU R 95: action 93%, title 90%
  saClassic = 2; // action 90%, title 80%

  // the mark of the forced entries in the list (orange, seen in both themes)
  ForcedEntryColor  = TColor($0080FF);
  UWDonateURL       = 'https://www.paypal.me/URUWorks';
  RootCfg           = 'tero';

  // the release channel: nightly, beta and RC builds have their own user
  // folders (settings, profiles, caches...), Windows installation and macOS
  // app, so they never overwrite the stable ones (see channel.inc).
  // ChannelCanUpdate: Help > Check for updates, only in the stable and RC
  // builds. It compares with the stable version (version.txt), and a nightly
  // or beta is ahead of it: it said "you're using the latest version" or
  // offered an older stable release
  {$IF DEFINED(CHANNEL_NIGHTLY)}
  ChannelName       = 'Nightly';
  ChannelTitle      = ' Nightly';
  ChannelSuffix     = '-nightly';
  ChannelCanUpdate  = False;
  {$ELSEIF DEFINED(CHANNEL_BETA)}
  ChannelName       = 'Beta';
  ChannelTitle      = ' Beta';
  ChannelSuffix     = '-beta';
  ChannelCanUpdate  = False;
  {$ELSEIF DEFINED(CHANNEL_RC)}
  ChannelName       = 'RC';
  ChannelTitle      = ' RC';
  ChannelSuffix     = '-rc';
  ChannelCanUpdate  = True;
  {$ELSE}
  ChannelName       = '';
  ChannelTitle      = '';
  ChannelSuffix     = '';
  ChannelCanUpdate  = True;
  {$ENDIF}
  // the folder of the user files: ~/tero (macOS), %LOCALAPPDATA%\tero
  // (Windows), ~/.config/tero (Linux); "tero-nightly"... for the other channels
  UserDirName       = RootCfg + ChannelSuffix;
  // the name in the window title: "Tero Subtitler Nightly"...
  ProgramTitle      = ProgramName + ChannelTitle;

var

  DefTimeFormat: String     = 'hh:mm:ss.zzz';
  DefDurationFormat: String = 'mm:ss.zzz';

const

  // browsers yt-dlp can take the cookies from (--cookies-from-browser), for
  // videos that need a signed in session (age restricted, "not a bot"...)
  YTDLP_COOKIE_BROWSERS : array[0..{$IFDEF DARWIN}7{$ELSE}6{$ENDIF}] of String = (
    'firefox', 'chrome', 'chromium', 'edge', 'brave', 'opera', 'vivaldi'{$IFDEF DARWIN}, 'safari'{$ENDIF});
  // the "System default browser" option: the browser is found on each start
  // (procSystemBrowser), the settings keep this value
  YTDLP_COOKIES_SYSTEM = 'system';

  DefFramesFormat = 'hh:mm:ss:ff';
  DefFPS          = 23.976;
  //DefFPSList      : array[0..12] of Double = (23.976, 24.0, 25.0, 29.97, 30.0, 47.952, 48.0, 50.0, 59.94, 60.0, 75.0, 100.0, 120.0);
  DefFPSList : array[0..14] of TFPSInfo = (
    (FPS: 23.976; Mode: tcNDF),
    (FPS: 24.0;   Mode: tcNDF),
    (FPS: 25.0;   Mode: tcNDF),
    (FPS: 29.97;  Mode: tcNDF),
    (FPS: 29.97;  Mode: tcDF),
    (FPS: 30.0;   Mode: tcNDF),
    (FPS: 47.952; Mode: tcNDF),
    (FPS: 48.0;   Mode: tcNDF),
    (FPS: 50.0;   Mode: tcNDF),
    (FPS: 59.94;  Mode: tcNDF),
    (FPS: 59.94;  Mode: tcDF),
    (FPS: 60.0;   Mode: tcNDF),
    (FPS: 75.0;   Mode: tcNDF),
    (FPS: 100.0;  Mode: tcNDF),
    (FPS: 120.0;  Mode: tcNDF)
  );

  // (a video with another extension was opened as a subtitle when dropped)
  TVideoExts : array[0..34] of String =
  (
    '.avi', '.mp4', '.mpg', '.mpeg', '.mkv', '.webm', '.flv', '.ogv', '.ogg',
    '.mov', '.qt', '.wmv', '.rm', '.rmvb', '.asf', '.m4v', '.m4p', '.mpv',
    '.mpe', '.nsv', '.divx', '.vob', '.dat', '.mxf', '.ts', '.m2ts', '.mts',
    '.m2t', '.m2v', '.m1v', '.3gp', '.3g2', '.f4v', '.dv', '.y4m'
  );

  TVideoWebExts : array[0..2] of String =
  (
    '.mp4', '.ogg', '.webm'
  );

  TAudioExts : array[0..25] of String =
  (
    '.mp3', '.aac', '.flac', '.ac3', '.wma', '.ogg', '.mpa', '.m4a', '.m4b',
    '.ape', '.aiff', '.mka', '.opus', '.adts', '.wav', '.eac3', '.dts', '.aif',
    '.caf', '.wv', '.mp2', '.amr', '.m1a', '.m2a', '.oga', '.thd'
  );

  TWaveformAudioExts : array[0..1] of String =
  (
    '.wav', '.peak'
  );

  TShotChangeExts : array[0..2] of String =
  (
    '.edl', '.shotchanges', '.xml'
  );

  TImageExts : array[0..4] of String =
  (
    '.png', '.jpg', '.gif', '.tiff', '.bmp'
  );

  // TProjectExt (.tero1) and TProjectLegacyExt (.stp): see procProjectFile

  TBluRayExt = '.sup';

  TUnicodeChars : array[0..8] of TUTF8Char =
  (
    '♪', '♫', '©', '…', '‘', '’', '“', '”', '⹀' //, '♥'
  );

  tst_StartTag  = '{';
  tst_EndTag    = '}';
  tst_Bold      = 'b';
  tst_Italic    = 'i';
  tst_Underline = 'u';
  tst_Strikeout = 's';
  tst_Color     = 'c';

  UC_BOOKMARK = '🗭'; //WideChar(#$2691);

  TAG_CONTROL_NORMAL        = 0;
  TAG_CONTROL_UPDATE        = 1;
  TAG_CONTROL_INITIALTIME   = 2;
  TAG_CONTROL_FINALTIME     = 3;
  TAG_CONTROL_DURATION      = 4;
  TAG_CONTROL_PAUSE         = 5;
  TAG_CONTROL_TEXT          = 6;
  TAG_CONTROL_TRANSLATION   = 7;

  TAG_ACTION_ALWAYSENABLED  = 0;
  TAG_ACTION_BYVAL          = 1;
  TAG_ACTION_DISABLE        = 2;
  TAG_ACTION_VIDEO          = 4;
  TAG_ACTION_AUDIO          = 8;
  TAG_ACTION_TRANSCRIPTION  = 16;

  RegExprTime = '([0-1]?[0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9](:[0-9][0-9]?|.[0-9][0-9][0-9])';
  URL_WordReference = 'https://www.wordreference.com/redirect/translation.aspx?w=%s&dict=enen';

  {$IFDEF MSWINDOWS}
  URL_FFMPEG  = 'https://github.com/URUWorks/additional-files/raw/main/ffmpeg/ffmpeg_win64.zip';
  // UW_libmpv (github.com/URUWorks/UW_libmpv): Windows 10+, or the legacy one
  // for Windows 7/8.1 (see GetLibMPVURL in formWizard)
  {$IFDEF CPUAARCH64}
  URL_LIBMPV  = 'https://github.com/URUWorks/UW_libmpv/releases/latest/download/libmpv2_winarm64.zip';
  {$ELSE}
  URL_LIBMPV  = 'https://github.com/URUWorks/UW_libmpv/releases/latest/download/libmpv2_win64.zip';
  {$ENDIF}
  URL_LIBMPV_LEGACY = 'https://github.com/URUWorks/UW_libmpv/releases/latest/download/libmpv2_win64_legacy.zip';
  URL_YTDLP   = 'https://github.com/yt-dlp/yt-dlp/releases/latest/download/yt-dlp.exe';
  // PySceneDetect for Windows (scenedetect.exe with OpenCV and FFmpeg, ~190 MB): the
  // file of the latest release is looked up with the GitHub API (it has the
  // version in its name); the fixed one only if that fails
  URL_SCENEDETECT_API = 'https://api.github.com/repos/Breakthrough/PySceneDetect/releases/latest';
  URL_SCENEDETECT = 'https://github.com/Breakthrough/PySceneDetect/releases/download/v0.7.3/PySceneDetect-0.7.3-win64.zip';
  // Deno: the JavaScript runtime yt-dlp needs for YouTube (since yt-dlp 2025.11)
  {$IFDEF CPUAARCH64}
  URL_DENO    = 'https://github.com/denoland/deno/releases/latest/download/deno-aarch64-pc-windows-msvc.zip';
  {$ELSE}
  URL_DENO    = 'https://github.com/denoland/deno/releases/latest/download/deno-x86_64-pc-windows-msvc.zip';
  {$ENDIF}
  // UW_WhisperCPP (github.com/URUWorks/UW_WhisperCPP): Windows 7 SP1+ x64 (CPU + Vulkan) or Windows 10/11 ARM64 (CPU)
  {$IFDEF CPUAARCH64}
  URL_WHISPER = 'https://github.com/URUWorks/UW_WhisperCPP/releases/latest/download/whisper_winarm64.zip';
  {$ELSE}
  URL_WHISPER = 'https://github.com/URUWorks/UW_WhisperCPP/releases/latest/download/whisper_win64.zip';
  {$ENDIF}
  // UW_Tesseract (github.com/URUWorks/UW_Tesseract): Windows 7 SP1+ x64 or Windows 10/11 ARM64
  {$IFDEF CPUAARCH64}
  URL_TESSERACT = 'https://github.com/URUWorks/UW_Tesseract/releases/latest/download/tesseract_winarm64.zip';
  {$ELSE}
  URL_TESSERACT = 'https://github.com/URUWorks/UW_Tesseract/releases/latest/download/tesseract_win64.zip';
  {$ENDIF}
  // UW_FasterWhisper (github.com/URUWorks/UW_FasterWhisper), the GPU libraries are optional (NVIDIA, CUDA 12 + cuDNN 9)
  URL_FASTERWHISPER     = 'https://github.com/URUWorks/UW_FasterWhisper/releases/latest/download/fasterwhisper_win64.zip';
  URL_FASTERWHISPERCUDA = 'https://github.com/URUWorks/UW_FasterWhisper/releases/latest/download/fasterwhisper_cuda_win64.zip';

  FFMPEG_EXE           = 'ffmpeg.exe';
  // the voice filter is an option now, the same in every platform (see
  // procAudioExtract). The default of before, to replace it in the settings
  FFMPEG_Params        = '-i "%input" -vn -ac 1 -ar 44100 -map 0:a:%trackid -acodec pcm_s16le -y "%output"';
  FFMPEG_ParamsOld     = '-i "%input" -vn -ac 1 -ar 44100 -map 0:a:%trackid -acodec pcm_s16le -af "highpass=f=300,asendcmd=0.0 afftdn sn start,asendcmd=1.5 afftdn sn stop,afftdn=nf=-20,dialoguenhance,lowpass=f=3000" -y "%output"';
  FFMPEG_SCParams      = '-hide_banner -i "%input" -vf "select=''gt(scene,%value)'',showinfo" -f null -';
  FFMPEG_VideoEncoding = '-i "%input" -vf "%extrasubtitles=''%subtitle'':force_style=''%style''" -s %widthx%height %videosettings %audiosettings -y -hide_banner "%output"';
  FFMPEG_Thumbnail     = '-ss %timestr -i "%input" -frames:v 1 -update 1 -vf scale=trunc(120*dar/2)*2:120,setsar=1 -pix_fmt bgr24 -y -hide_banner "%output"';
  FFMPEG_Info          = '-hide_banner -i "%input"';
  FFMPEG_ExtractStream = '-hide_banner -i "%input" -map 0:%trackid -c copy -y "%output"';
  FFMPEG_Karaoke       = '-hide_banner -i "%input" -af pan=''stereo|c0=c0|c1=-1*c1'' -ac 1 -y "%output"';

  FFPROBE_EXE          = 'ffprobe.exe';
  FFPROBE_Params       = '-v quiet -print_format json -show_format -show_streams "%input"';

  YTDLP_EXE = 'yt-dlp.exe';
  DENO_EXE  = 'deno.exe';

  WHISPER_EXE      = 'whisper-cli.exe'; // main.exe is only a deprecation stub since whisper.cpp 1.7.4
  WHISPER_Params   = '-m "%model" -l %lang -osrt -of "%output" -f "%input"';
  WHISPER_ffParams = '-i "%input" -ar 16000 -ac 1 -map 0:a:%trackid -c:a pcm_s16le -y "%output"';

  FASTERWHISPER_EXE    = 'whisper-faster.exe';
  FASTERWHISPER_Params = '"%input" --output_dir "%output" --model %model --model_dir "%binpath" --output_format srt --beep_off';

  SCENEDETECT_EXE      = 'scenedetect.exe';
  // detect-content explicit: PySceneDetect 0.5 has no default detector and the
  // default one changed later. %value is its threshold (see SceneDetectThreshold)
  SCENEDETECT_SCParams     = '-i "%input" detect-content -t %value list-scenes -f "%output" -q';
  SCENEDETECT_SCParams_Old = '-i "%input" list-scenes -f "%output" -q';

  TESSERACT_EXE    = 'tesseract.exe';
  TESSERACT_Params = '"%input" - -l %lang -c debug_file=/dev/null';
  {$ENDIF}
  {$IFDEF LINUX}
  URL_FFMPEG = '';
  URL_LIBMPV = '';
  URL_LIBMPV_LEGACY = '';
  {$IFDEF CPUAARCH64}
  URL_YTDLP  = 'https://github.com/yt-dlp/yt-dlp/releases/latest/download/yt-dlp_linux_aarch64';
  URL_DENO   = 'https://github.com/denoland/deno/releases/latest/download/deno-aarch64-unknown-linux-gnu.zip';
  {$ELSE}
  URL_YTDLP  = 'https://github.com/yt-dlp/yt-dlp/releases/latest/download/yt-dlp_linux';
  URL_DENO   = 'https://github.com/denoland/deno/releases/latest/download/deno-x86_64-unknown-linux-gnu.zip';
  {$ENDIF}
  // UW_WhisperCPP: glibc 2.17+, x86_64 (CPU + Vulkan) or aarch64 (CPU)
  {$IFDEF CPUAARCH64}
  URL_WHISPER = 'https://github.com/URUWorks/UW_WhisperCPP/releases/latest/download/whisper_linux_arm64.zip';
  {$ELSE}
  URL_WHISPER = 'https://github.com/URUWorks/UW_WhisperCPP/releases/latest/download/whisper_linux.zip';
  {$ENDIF}
  // UW_Tesseract: glibc 2.17+, x86_64 or aarch64
  {$IFDEF CPUAARCH64}
  URL_TESSERACT = 'https://github.com/URUWorks/UW_Tesseract/releases/latest/download/tesseract_linux_arm64.zip';
  {$ELSE}
  URL_TESSERACT = 'https://github.com/URUWorks/UW_Tesseract/releases/latest/download/tesseract_linux.zip';
  {$ENDIF}
  URL_FASTERWHISPER     = 'https://github.com/URUWorks/UW_FasterWhisper/releases/latest/download/fasterwhisper_linux.zip';
  // our faster-whisper (CTranslate2 4.x) uses CUDA 12 + cuDNN 9 from the system
  // when they are installed, the old CUDA 11 libs don't work with it
  //URL_FASTERWHISPERCUDA = '';

  FFMPEG_EXE           = 'ffmpeg';
  FFMPEG_Params        = '-i %input -vn -ac 1 -ar 44100 -map 0:a:%trackid -acodec pcm_s16le -y %output';
  FFMPEG_ParamsOld     = '';
  //FFMPEG_Params        = '-i %input -vn -ac 1 -ar 44100 -map 0:a:%trackid -acodec pcm_s16le -af "highpass=f=300,asendcmd=0.0 afftdn sn start,asendcmd=1.5 afftdn sn stop,afftdn=nf=-20,dialoguenhance,lowpass=f=3000" -y %output';
  FFMPEG_SCParams      = '-hide_banner -i %input -vf select=''gt(scene,%value)'',showinfo -f null -';
  FFMPEG_VideoEncoding = '-i %input -vf %extrasubtitles=''%subtitle'':force_style=''%style'' -s %widthx%height %videosettings %audiosettings -y -hide_banner %output';
  FFMPEG_Thumbnail     = '-ss %timestr -i %input -frames:v 1 -update 1 -vf scale=trunc(120*dar/2)*2:120,setsar=1 -pix_fmt bgr24 -y -hide_banner %output';
  FFMPEG_Info          = '-hide_banner -i %input';
  FFMPEG_ExtractStream = '-hide_banner -i %input -map 0:%trackid -c copy -y %output';
  FFMPEG_Karaoke       = '-hide_banner -i %input -af pan=''stereo|c0=c0|c1=-1*c1'' -ac 1 -y %output';

  FFPROBE_EXE          = 'ffprobe';
  FFPROBE_Params       = '-v quiet -print_format json -show_format -show_streams %input';

  {$IFDEF CPUAARCH64}
  YTDLP_EXE = 'yt-dlp_linux_aarch64';
  {$ELSE}
  YTDLP_EXE = 'yt-dlp_linux';
  {$ENDIF}
  DENO_EXE  = 'deno';

  WHISPER_EXE      = 'whisper-cli'; // old settings with main are fixed by ResolveWhisperCPP
  WHISPER_Params   = '-m %model -l %lang -pp -osrt -of %output -f %input';
  WHISPER_ffParams = '-i %input -ar 16000 -ac 1 -map 0:a:%trackid -c:a pcm_s16le -y %output';

  FASTERWHISPER_EXE    = 'whisper-faster';
  FASTERWHISPER_Params = '%input --output_dir %output --model %model --model_dir %binpath --output_format srt --beep_off';

  SCENEDETECT_EXE      = 'scenedetect';
  // detect-content explicit: PySceneDetect 0.5 has no default detector and the
  // default one changed later. %value is its threshold (see SceneDetectThreshold)
  SCENEDETECT_SCParams     = '-i %input detect-content -t %value list-scenes -f %output -q';
  SCENEDETECT_SCParams_Old = '-i %input list-scenes -f %output -q';

  TESSERACT_EXE    = 'tesseract';
  TESSERACT_Params = '%input - -l %lang -c debug_file=/dev/null';
  {$ENDIF}
  {$IFDEF DARWIN}
  URL_FFMPEG = 'https://github.com/URUWorks/additional-files/raw/main/ffmpeg/ffmpeg_macos64.zip';
  // UW_libmpv: universal for macOS 10.15+, or the legacy one for 10.11-10.14
  URL_LIBMPV = 'https://github.com/URUWorks/UW_libmpv/releases/latest/download/libmpv_macos.zip';
  URL_LIBMPV_LEGACY = 'https://github.com/URUWorks/UW_libmpv/releases/latest/download/libmpv_macos_legacy.zip';
  URL_YTDLP  = 'https://github.com/yt-dlp/yt-dlp/releases/latest/download/yt-dlp_macos'; // standalone, can self update
  // Deno for yt-dlp (YouTube), %cpu = aarch64 or x86_64
  URL_DENO   = 'https://github.com/denoland/deno/releases/latest/download/deno-%cpu-apple-darwin.zip';
  // UW_WhisperCPP: %cpu = arm64 (macOS 11+, Metal) or x86_64 (macOS 10.11+, CPU)
  URL_WHISPER = 'https://github.com/URUWorks/UW_WhisperCPP/releases/latest/download/whisper_macos_%cpu.zip';
  // UW_Tesseract: %cpu = arm64 (macOS 11+) or x86_64 (macOS 10.11+)
  URL_TESSERACT = 'https://github.com/URUWorks/UW_Tesseract/releases/latest/download/tesseract_macos_%cpu.zip';
  URL_FASTERWHISPER     = 'https://github.com/URUWorks/UW_FasterWhisper/releases/latest/download/fasterwhisper_macos_%cpu.zip';
  //URL_FASTERWHISPERCUDA = '';

  FFMPEG_EXE           = 'ffmpeg';
  FFMPEG_Params        = '-i %input -vn -ac 1 -ar 44100 -map 0:a:%trackid -acodec pcm_s16le -y %output';
  FFMPEG_ParamsOld     = '';
  //FFMPEG_Params        = '-i %input -vn -ac 1 -ar 44100 -map 0:a:%trackid -acodec pcm_s16le -af "highpass=f=300,asendcmd=0.0 afftdn sn start,asendcmd=1.5 afftdn sn stop,afftdn=nf=-20,dialoguenhance,lowpass=f=3000" -y %output';
  FFMPEG_SCParams      = '-hide_banner -i %input -vf select=''gt(scene,%value)'',showinfo -f null -';
  FFMPEG_VideoEncoding = '-i %input -vf %extrasubtitles=''%subtitle'':force_style=''%style'' -s %widthx%height %videosettings %audiosettings -y -hide_banner %output';
  FFMPEG_Thumbnail     = '-ss %timestr -i %input -frames:v 1 -update 1 -vf scale=trunc(120*dar/2)*2:120,setsar=1 -pix_fmt bgr24 -y -hide_banner %output';
  FFMPEG_Info          = '-hide_banner -i %input';
  FFMPEG_ExtractStream = '-hide_banner -i %input -map 0:%trackid -c copy -y %output';
  FFMPEG_Karaoke       = '-hide_banner -i %input -af pan=''stereo|c0=c0|c1=-1*c1'' -ac 1 -y %output';

  FFPROBE_EXE          = 'ffprobe';
  FFPROBE_Params       = '-v quiet -print_format json -show_format -show_streams %input';

  YTDLP_EXE = 'yt-dlp_macos';
  DENO_EXE  = 'deno';

  WHISPER_EXE      = 'whisper-cli'; // old settings with main are fixed by ResolveWhisperCPP
  WHISPER_Params   = '-m %model -l %lang -pp -osrt -of %output -f %input';
  WHISPER_ffParams = '-i %input -ar 16000 -ac 1 -map 0:a:%trackid -c:a pcm_s16le -y %output';

  FASTERWHISPER_EXE    = 'whisper-faster';
  FASTERWHISPER_Params = '%input --output_dir %output --model %model --model_dir %binpath --output_format srt --beep_off';

  SCENEDETECT_EXE      = 'scenedetect';
  // detect-content explicit: PySceneDetect 0.5 has no default detector and the
  // default one changed later. %value is its threshold (see SceneDetectThreshold)
  SCENEDETECT_SCParams     = '-i %input detect-content -t %value list-scenes -f %output -q';
  SCENEDETECT_SCParams_Old = '-i %input list-scenes -f %output -q';

  TESSERACT_EXE    = 'tesseract';
  TESSERACT_Params = '%input - -l %lang -c debug_file=/dev/null';
  {$ENDIF}

type

  { Workspace }

  TWorkMode = (wmTime, wmFrames);
  TViewMode = (vmList, vmSource, vmTranscription);
  TMediaPlayMode = (mpmAll, mpmSelection, mpmFromSelection, mpmBeforeSelection, mpmAfterSelection);
  TFindSource = (fsText, fsTranslation, fsTextAndTranslation);

  TTranscription = record
    Memo: TATSynEdit;
  end;

  TWorkspace = record
    ViewMode       : TViewMode;
    WorkMode       : TWorkMode;
    TranslatorMode : Boolean;
    SMPTE          : Boolean;
    FPS            : record        // used for conversions
                       DefFPS    : TFPSInfo;
                       InputFPS  : TFPSInfo;
                       OutputFPS : TFPSInfo;
                     end;
    DefEncoding    : Integer;
    DefFormat      : TUWSubtitleFormats;
    MediaPlayMode  : TMediaPlayMode;
    VideoOffset    : Integer;
    Transcription  : TTranscription;
    Layout         : Byte;
    HintWindow     : THintWindow;
    HintText       : String;
  end;

  { VST Proc }

  TVSTDoLoopProc      = procedure(const Item: PUWSubtitleItem; const Index: Integer);
  TVSTDoLoopProcCB    = procedure(const CurrentItem, TotalCount: Integer; var Cancel: Boolean);
  TVSTDoLoopSelection = (dlAll, dlSelected, dlCurrentToLast, dlMarked, dlRange);
  TVSTSetPausesMode   = (spmFirst, spmSecond, spmBoth, spmCPS);

  { VST Options }

  TVSTDrawMode = (dmList, dmBlock);  // dmList = classic list, dmBlock = new style

  TVSTOptions = record
    BackgroundBlock  : TBGRABitmap;  // VSTBeforeCellPaint_Block
    RepaintBckgBlock : Boolean;      // VSTResize
    DrawMode         : TVSTDrawMode;
    DrawErrors       : Boolean;      // VSTBeforeCellPaint
    DrawTags         : Boolean;
  end;

  { TMPVOptions }

  TMPVOptions = record
    SubtitleHandleByMPV    : Boolean; // mpv handles the subtitle
    KeepVideoOpen          : Boolean;
    TextColor              : String;
    TextBorderColor        : String;
    TextShadowColor        : String;
    UseTextShadowColor     : Boolean;
    TextBackgroundColor    : String;
    UseTextBackgroundColor : Boolean;
    TextPosition           : String;
    TextSize               : Integer;
    TextFont               : String;  // font of the subtitles in the preview, '' = mpv default
    TextShadowOffset       : Integer;
    AutoStartPlaying       : Boolean;
    PreviewFrameOnDrag     : Boolean; // seek the video while dragging an entry in the timeline
    AutoExtractWaveform    : Boolean; // extract the waveform when a video without one is loaded
    ShotChangePreview      : Boolean; // the frame of the shot change under the mouse, in the timeline
    SafeArea               : Integer; // Video > Safe area: saNone, saEBU, saClassic
    SubtitleToShow         : TSubtitleMode;
    SeekTime               : Integer;
    FrameStep              : Byte;
    EndTime                : Integer;
    AdditionalOptions      : array of String;
    UnDockData             : record  // procUnDockVideoControls
                               FileName        : String;
                               CurrentPosition : Integer;
                               Paused          : Boolean;
                               WAVELoaded      : Boolean;
                             end;
    Volume                 : record
                               Percent : Byte;
                               Mute    : Boolean;
                            end;
  end;

  { TWAVEOptions }

  TWAVEOptions = record
    LoopCount           : Byte;
    Thumbnails          : TThumbnails;
    ThumbnailTimes      : TIntegerDynArray; // scene change of each thumbnail
  end;

  { TTools }

  // CustomEngine: any command the user sets (FunASR, SenseVoice...), it gets
  // the wave and writes an srt (#476)
  TWhisperEngine = (WhisperCPP, FasterWhisper, CustomEngine);

  TTools = record
    FFmpeg                       : String;
    FFmpeg_ParamsForAudioExtract : String;
    FFmpeg_ParamsForShotChanges  : String;
    FFmpeg_ParamsForWhisper      : String;
    AudioChannel                 : Integer; // TAudioChannel of the waveform and Audio to text (#408)
    WaveformVoiceFilter          : Boolean; // the voice filter when extracting the waveform
    Demucs                       : String;  // demucs executable, '' = looked for (see FindDemucs)
    DemucsVoice                  : Boolean; // Audio to text: separate the voice first
    TranslateEngine              : Integer; // Translate window: 0 Google, 1 OpenAI, 2 Ollama, 3 other (OpenAI compatible) #328, 4 DeepL
    AITranslateURL               : String;
    AITranslateModel             : String;
    AITranslateKey               : String;
    DeepLKey                     : String; // Translate window, DeepL engine

    PySceneDetect        : String;
    PySceneDetect_Params : String;

    WhisperCPP            : String;
    WhisperCPP_Params     : String;
    WhisperCPP_Additional : String;

    FasterWhisper            : String;
    FasterWhisper_Params     : String;
    FasterWhisper_Additional : String;

    // the command line of the custom engine: the app (in quotes if it has
    // spaces) and its params, with %input, %output and %lang
    CustomEngine : String;

    YTDLP : String;
    YTDLP_Cookies : String; // browser for --cookies-from-browser, '' = none
    Tesseract : String;

    WhisperEngine : TWhisperEngine;

    API_KEY_TTS : String;
  end;

  { TAdjustSubtitles }

  TAdjustItem = record
    SubtitleIndex  : Integer;
    NewInitialTime : Cardinal;
  end;

  TAdjustSubtitles = array of TAdjustItem;

  { TTextEffect }

  TTextEffect = (fxFlash, fxTypewriter);

  { SubtitleInfo }

  TSubtitleInfo = record
    Text,
    Translation  : record
                     FileName : String;
                     Format   : TUWSubtitleFormats;
                     Changed  : Boolean;
                   end;

    LastSubtitle : record
                     Selected    : Integer;  // GetSubtitleTextAtTime
                     InitialTime : Cardinal; // actMediaStartSubtitle
                     Color       : TColor;   // ApplyFontColor
                     ShowIndex   : Integer;  // GetSubtitleTextAtTime
    end;
  end;

  { AppOptions }

  TAppOptions = record
    CommonErrors           : TSubtitleErrorTypeSet;
    Conventions            : TProfileItem;
    ShiftTimeMS            : Cardinal;
    DefChangePlayRate      : Byte;
    DialogSegmentThreshold : Cardinal;
    AutoBackupSeconds      : Cardinal;
    AutoLengthChar         : Cardinal;
    AutoLengthWord         : Cardinal;
    AutoLengthLine         : Cardinal;
    ExpandMs               : Cardinal;
    ExpandChar             : Cardinal;
    ExpandLen              : Cardinal;
    ShowWelcomeAtStartup   : Boolean;
    UseOwnFileDialog       : Boolean;
    AutoCheckErrors        : Boolean;
    AskForDeleteLines      : Boolean;
    AskForInputFPS         : Boolean;
    WarnFPSMismatch        : Boolean; // the fps written in the subtitle and the video's differ (see CheckFPSMismatchOnLoad)
    OfferVideoSubtitles    : Boolean; // a video with subtitle tracks opened without subtitle (see OfferVideoSubtitles)
    AskForInputEncoding    : Boolean;
    CheckErrorsBeforeSave  : Boolean;
    HIRoundBrackets        : Boolean; // (...) marks hearing impaired text
    QuoteStyle             : Integer; // QuoteStyles index, 0 = straight
    SmartQuotesTyping      : Boolean; // " and ' typed as QuoteStyle
    AllowMultipleInstances : Boolean; // [Windows] False: a second start goes to the running Tero
    ProjectThumbnails      : Boolean; // the thumbnails of the timeline saved in the .tero1
    ToolBarIconSize        : Integer; // 0 = 16x16 as always, else the size at 100% (see procIcons)
    TextToFind             : String;
    LastUnicodeChar        : TUTF8Char;
    WebSearchURL           : String;
    GUILanguage            : String;
    HunspellLanguage       : String;
    TMFileName             : String; // last translation memory, reopened at startup
    TMSrcLang              : String;
    TMDstLang              : String;
    ShortCutPreset         : String;
    UnicodeChars           : array of TUTF8Char;
  end;

var
  Subtitles     : TUWSubtitles;  // SubtitleAPI power!
  SubtitleInfo  : TSubtitleInfo;
  Workspace     : TWorkspace;
  VSTOptions    : TVSTOptions;
  MPVOptions    : TMPVOptions;
  WAVEOptions   : TWAVEOptions;
  Tools         : TTools;
  AppOptions    : TAppOptions;
  MRU           : TMRU;
  TMX           : TUWTMX;
  TBX           : TUWTBX;
  LastTickCount : Cardinal;     // Source memo change

implementation

end.

