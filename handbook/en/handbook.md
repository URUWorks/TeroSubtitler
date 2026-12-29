---
language: English
ui.home: Home
ui.handbook: Handbook
ui.title: Tero Subtitler Handbook
ui.search: Search the handbook
ui.searchShort: Search
ui.onPage: On this page
ui.chapter: Chapter
ui.prev: Previous
ui.next: Next
ui.pager: Previous and next chapter
ui.eyebrow: User manual · version 1.0.2
ui.start: Start reading
ui.latest: Get the latest version
ui.heroAlt: Tero Subtitler main window with a subtitle list, video preview and waveform timeline
ui.gs: Getting started
ui.step: Step
ui.card1: Install Tero and let the wizard download the helper programs.
ui.card2: Learn the subtitle list, the editor, the video and the timeline.
ui.card3: Open, save, import and export subtitles in 45+ formats.
ui.browse: Browse the handbook
ui.foot: Written for the current development version of Tero Subtitler (main branch). Screenshots taken on Linux; Windows and macOS have the same menus and options.
ui.noResults: No results for
ui.openChapters: Open chapters
ui.chapters: Chapters
ui.language: Language
ui.guide: Guide
ui.guides: Step-by-step guides
ui.guidesIntro: Short recipes for the most common jobs, with real screenshots.
ui.zoom: Enlarge screenshot
group.getting-started: Getting started
group.working-with-subtitles: Working with subtitles
group.video-and-audio: Video and audio
group.translation-and-quality: Translation and quality
group.tools-and-reference: Tools and reference
group.guides: Guides
lead: Tero Subtitler is a free, open-source subtitle editor for Windows, macOS and Linux. This manual covers version 1.0.2.x (the current main branch) and walks you through every menu, window and tool, from your first launch to delivering a finished subtitle file.
---

# Introduction {#introduction}

Tero Subtitler ("Tero" for short) lets you create, time, translate, transcribe, check and convert subtitles. It plays your video with an embedded player, draws the audio waveform under it, and keeps every entry in a list you can edit directly.

What you can do with Tero:

- **Create and edit** subtitles in dozens of formats (SubRip, WebVTT, ASS, TTML, EBU STL, iTunes Timed Text, Netflix Timed Text, DCinema, Spreadsheet and many more).
- **Time** them against the video and the waveform, frame by frame, in milliseconds or SMPTE timecode.
- **Translate** with a side-by-side Translator mode, a translation memory, terminology lists and Google auto-translate.
- **Transcribe** audio automatically with Whisper.cpp or Faster-Whisper, or type it yourself in Transcription mode.
- **Check quality** with industry profiles (Netflix, Amazon, Disney, BBC and others), a spell checker and an automatic fixer.
- **Export** to Blu-ray SUP, image sequences, custom text formats, audio (text to speech), dubbed video and video with burned-in subtitles.

**How to read this manual.** Chapters follow the order of a typical job: install, open a file, edit, time, check, save. Menu paths are written like **Edit › Timings › Shift times...**. Keyboard shortcuts are shown for Windows and Linux; on macOS most common commands use **Cmd** where you see **Ctrl**. Every shortcut can be changed (see [chapter 13](#keyboard-shortcuts)).

The screenshots in this manual were taken on Linux with the default light theme, and show every time in SMPTE mode (HH:MM:SS:FF, here at 25 fps). Windows and macOS look slightly different but have the same menus and options.

# Installation and first launch {#installation}

Download Tero from the [GitHub releases page](https://github.com/URUWorks/TeroSubtitler/releases), install it, and let the **Getting started wizard** fetch the helper programs it needs.

## Installing {#installing}

| Platform | What to download | Notes |
|---|---|---|
| Windows | The installer (`.exe`) or the portable `.zip` (x64 or ARM64) | The installer can download the optional tools for you. |
| macOS | The `.pkg` installer or the `.zip` with the app | Move Tero to Applications. A separate legacy build exists for older macOS versions. |
| Linux | The `.tar.gz` archive | Extract it anywhere and run `tero`. Install `libmpv` from your distribution if the wizard reports it missing. |

## Helper programs {#helper-programs}

Tero does the editing itself and relies on free external programs for media work. Only **libmpv** is essential.

| Component | Needed for | Required? |
|---|---|---|
| libmpv | Playing video and audio inside Tero | Yes |
| FFmpeg | Extracting the waveform, generating video, extracting tracks | Recommended |
| yt-dlp | Opening media from a URL (YouTube and other sites) | Optional |
| Whisper.cpp | Automatic transcription (Audio to text) | Optional |
| Faster-Whisper | Faster automatic transcription, with NVIDIA GPU support | Optional |
| PySceneDetect | Another shot-change detector (Tero has its own built in) | Optional |
| Tesseract | OCR when importing Blu-ray SUP image subtitles | Optional |

## The Getting started wizard {#the-getting-started-wizard}

The wizard opens the first time you run Tero. You can reopen it at any time from **Help › Setup wizard...**.

1. **Welcome.** Click **Next**.
2. **Language and components.** Choose the interface language. Tero then checks each helper program: *Success* means it was found, *Not located* means it was not. Click **Download** next to any component you want and Tero installs it for you.
3. **Layout and timecode mode.** Choose how times are shown, either **Media \[HH:MM:SS.ZZZ\]** (milliseconds) or **SMPTE \[HH:MM:SS:FF\]** (frames), and a workspace layout: **Classic**, **Inverted** or **Vertical**. Both can be changed later.

![The wizard checks each helper program and offers to download the missing ones.](../images/wizard_components.png)

![Choose the timecode mode and the workspace layout.](../images/wizard_layout.png)

## The Welcome screen {#the-welcome-screen}

After the wizard, and on every start, Tero shows the Welcome screen. From here you can start a **New subtitle project**, start a **New manual transcription** (opens Transcription mode, see [chapter 10](#translation)), **Open file...**, run **Batch convert...**, reopen one of your **Recent files**, or **Exit**. Untick **Show on startup** to go straight to the main window next time.

![The Welcome screen.](../images/welcome.png)

## Where Tero keeps its settings {#where-tero-keeps-its-settings}

On Windows and Linux, settings are stored in `tero.cfg` next to the Tero program, together with the `Shortcuts`, `Dictionaries`, `Languages` and `OCR` folders. On macOS they are stored in a `tero` folder in your home folder. Deleting `tero.cfg` resets Tero to its defaults and the wizard runs again.

# The main window {#main-window}

The main window has five areas: toolbars at the top, the subtitle list, the entry editor below it, the media preview on the right and the timeline (waveform) along the bottom. Every area can be shown, hidden or moved.

![The main window in the Classic layout: subtitle list (top left), entry editor (bottom left), media preview (right) and timeline with waveform (bottom). Icons under entries #4, #5 and #6 flag rule breaks.](../images/main.png)

## Toolbars {#toolbars}

The main toolbar holds file buttons (New, Open, Open media, Save), Undo/Redo, Cut/Copy/Paste, entry buttons (insert, delete), the **input and output FPS** boxes, and the **Quick Action** box. Type any command name in Quick Action (for example "shift") and pick it from the list to run it without opening a menu. Show or hide each group from **View › Toolbars**. The format and encoding drop-downs (hidden by default) set the format and encoding used when you save.

## The subtitle list {#the-subtitle-list}

Each row is one subtitle entry. The columns are:

| Column | Shows |
|---|---|
| #/Gap | Entry number and, below it, the gap to the previous entry |
| Times | Initial time and final time |
| Duration | How long the entry stays on screen |
| Style/Actor | ASS style or actor name |
| Text | The subtitle text, with italics and other tags drawn as formatting |
| Translation | The translated text (Translator mode only) |
| CPS / WPM / CPL | Characters per second, words per minute and characters per line |

Choose the visible columns in **View › Columns**. When **Show errors in list** is on (Settings › General), small icons under the number flag problems such as a gap that is too short (the gap turns red), too many characters per second, a line that is too long or hearing-impaired text. The rules come from the active convention profile ([chapter 11](#quality-control)).

Click a row to select it. Use Ctrl+click or Shift+click to select several. Right-click for a context menu with the most common commands.

## The entry editor {#the-entry-editor}

The editor shows the selected entry. From top to bottom on the left are the **actor** box and four time boxes: **initial time**, **final time**, **duration** and **gap** to the previous entry. Use the small arrows or the mouse wheel to nudge a value.

The toolbar above the text box has previous/next entry, **Bold**, **Italic**, **Underline**, **Strikeout**, **Color**, **Clear formatting**, horizontal alignment (left, center, right, none) and vertical position (bottom, middle, top). More editor toolbars (lines, words, entry) can be turned on in **View › Toolbars › Editor**.

The label above the text box counts characters per line and CPS, for example *Text (25/19=44 characters at 16.07 CPS)*. The coloured bar under the text box fills up as you approach the CPS limit.

## Media preview and timeline {#media-preview-and-timeline}

The media preview plays the video with your subtitles drawn on top. Under it are the position, the total length and FPS, and the playback controls. The timeline shows the audio waveform with your entries as blocks you can drag ([chapter 7](#media-and-timeline)).

Press **<kbd>F10</kbd>** to undock the media window and **<kbd>F11</kbd>** to undock the timeline, for example to put the video on a second monitor. **<kbd>Ctrl+Q</kbd>** hides or shows the media preview.

## View modes and layouts {#view-modes-and-layouts}

The **View** menu switches between the ways of working with your subtitles:

- **List mode** (default): the subtitle list and the entry editor.
- **Source mode**: edit the whole file as plain text in Tero's own format.
- **Transcription mode**: a free-writing text editor for typing a transcript while the video plays ([chapter 10](#translation)).
- **Translator mode** (<kbd>Ctrl+T</kbd>): adds a Translation column and a second text box ([chapter 10](#translation)).

**View › Windows › Layouts** switches between the **Classic**, **Inverted** (media on the left) and **Vertical** (media on top) layouts.

![The View menu.](../images/menu_view.png)

## Status bar {#status-bar}

The status bar shows tips and messages on the left, the spell-check language (click it to change the dictionary) and the selected entry out of the total, for example *2 / 8*.

# Files and formats {#files-and-formats}

Open a subtitle with **File › Load subtitle...** (<kbd>Ctrl+O</kbd>) or by dropping it on the window. Tero detects the format, encoding and frame rate, and opens the video with the same name if it finds one in the same folder.

![The File menu.](../images/menu_file.png)

## Opening files {#opening-files}

- **Load subtitle...** opens any supported subtitle file. If the times of a frame-based file match a frame rate, Tero offers to use it. Turn on **Prompt for FPS** or **Prompt for Encoding before loading a file** in Settings › General if you want to choose them every time.
- **Load translation...** opens a second file into the Translation column (it switches on Translator mode).
- **Load project...** opens a *Subtitle Translation Project* (`.stp`), which remembers the original file, the translation file and the video together.
- **Recent files** lists the files you opened lately.
- **Restore backup...** reopens an automatic backup. Tero saves one every few minutes (5 by default, set in Settings › General, 0 turns it off).

## Saving files {#saving-files}

- **Save subtitle** (<kbd>Ctrl+S</kbd>) writes back to the same file and format. **Save subtitle as...** lets you pick a new name, format and encoding. The extension is added for you.
- **Save translation** (<kbd>Ctrl+Shift+S</kbd>) and **Save translation as...** save the Translation column as its own file.
- **Save project...** saves an `.stp` project.
- Before saving, Tero checks the subtitles against the format. If entries break the rules (for example a frame rate the format does not allow, or too many lines), it warns you; you can still save.
- Formats that cannot store notes keep them in a small hidden file next to the subtitle, so your notes come back when you reopen it.

## Supported formats {#supported-formats}

Tero reads and writes more than 45 formats, among them:

| Family | Formats |
|---|---|
| Common text | SubRip (.srt), WebVTT, MicroDVD, SubViewer, MPlayer, JACOSub, LRC karaoke, SAMI (.smi) |
| Styled | Advanced SubStation Alpha (.ass), Advanced Subtitles |
| XML / broadcast | Timed Text (TTML / DFXP), EBU-TT-D, IMSC 1.1 Text, Netflix Timed Text, iTunes Timed Text (.itt), DCinema Interop and SMPTE, EBU STL, PAC (Screen Electronics), Cavena 890, Cheetah CAP, Avid Caption, Spruce STL |
| Closed captions | Scenarist SCC (CEA-608), MacCaption MCC (CEA-608 and CEA-708) |
| DVD and authoring | Adobe Encore, DVD Studio Pro, DVD Subtitle, Sonic Scenarist, Inscriber CG, SoftNI |
| Data | Spreadsheet (.xlsx, .ods), CSV, TSV, Tero Subtitler's own format |
| Mastering | Dolby Vision metadata XML (shot timing only, see [chapter 12](#more-tools)) |

The format and encoding used for new files are set in Settings › General. **Edit › Format properties...** holds format-specific options, such as the language code for TTML and ITT, the header fields of EBU STL, or the font and reel number for DCinema.

## Import {#import}

**File › Import** brings outside material into the current project:

- **Subtitles...** merges the entries of another file into the current list, in time order.
- **Transcription...** loads a text transcript into Transcription mode.
- **Plain text...** turns a text without times into entries. Choose to create one entry per **line**, per **paragraph** or per **sentence** (smart segmentation using the active convention). Tick **Synchronize with the audio after importing** and Tero times the entries from the video's speech using Whisper.
- **Blu-ray SUP...** reads image-based Blu-ray subtitles and converts them to text with Tesseract OCR. Pick the OCR language in the dialog; Tero can download missing language data.

![Import plain text previews the entries before creating them.](../images/dlg_importplaintext.png)

## Export {#export}

**File › Export** creates other kinds of output:

- **Text only...** writes just the text, optionally with formatting.
- **Marked subtitles...** saves only the entries you marked (Edit › Entries › Mark entry).
- **Transcription...** saves the text written in Transcription mode.
- **Custom text format...** and **Custom image format...** use a template script to produce any text layout or a set of images with an index file. Ready-made templates (for example DoStudio and Sonic Scenarist HDMV) live in the `CustomFormat` folder.
- **Blu-ray SUP / BDN / VobSub...** renders the subtitles as images at the resolution and font you choose. In the save dialog, pick the type: a Blu-ray SUP stream, BDN XML (an XML with one PNG per entry, for Blu-ray authoring tools) or VobSub (`.idx` and `.sub`, for DVD and MKV).
- **Video with hardcoded subtitles...** burns the subtitles into a new video with FFmpeg. You choose the font, size, colour, box, resolution, video and audio codecs, and can cut, crop, rotate or deinterlace.
- **Video with subtitle tracks...** adds the subtitles to a copy of the video as tracks that can be turned on and off (soft subtitles), without re-encoding the video or the audio. See [how to add subtitle tracks to a video](#add-subtitle-tracks-to-video).

## Compare, Statistics and Batch convert {#compare-statistics-and-batch-convert}

- **File › Compare...** shows two subtitle files side by side and highlights the differences.
- **File › Statistics...** reports counts and averages: number of entries, words and characters, shortest and longest lines, durations, CPS, WPM and gaps, each with the entry number.
- **Tools › Batch convert...** (<kbd>Ctrl+M</kbd>) converts many files at once to another format, encoding or frame rate ([chapter 12](#more-tools)).

# Editing subtitles {#editing}

Most editing happens in the entry editor: select a row, type in the text box, and the list updates as you type. The **Edit**, **Find** and **Select** menus hold everything else.

![The Edit menu.](../images/menu_edit.png)

## Adding and removing entries {#adding-and-removing-entries}

| Task | How |
|---|---|
| Insert an entry after the current one | **<kbd>Ins</kbd>**, or Edit › Insert entry after |
| Insert an entry before the current one | **<kbd>Shift+Ins</kbd>** |
| Delete the selected entries | **<kbd>Shift+Del</kbd>** (Tero asks first unless you turn the prompt off) |
| Add an entry while the video plays | **<kbd>Alt+Enter</kbd>**, or the timeline ([chapter 7](#media-and-timeline)) |
| Undo / Redo | **<kbd>Ctrl+Z</kbd>** / **<kbd>Ctrl+Shift+Z</kbd>**, as many levels as you need |

**Edit › Paste special** pastes only texts, only translations, texts as translations, or only times from the clipboard into the selected entries.

## Working with text {#working-with-text}

**Edit › Text** gathers the text commands:

- **Convert case...** (<kbd>Ctrl+Shift+C</kbd>): sentence case, lowercase, UPPERCASE, Title Case, iNVERSE, or **Smart** (turns all-caps text into normal case and keeps the names you list).
- **Autobreak** (<kbd>Ctrl+E</kbd>) splits a long line into two or more balanced lines. **Unbreak entry** (<kbd>Ctrl+Shift+U</kbd>) joins them into one line.
- **Add quotation marks** (<kbd>Alt+Q</kbd>), **Remove leading hyphens**, **Swap text** (swaps text and translation, <kbd>Ctrl+Shift+W</kbd>) and **Clear text**.
- **Lines** and **Words** move a line or a word to the previous or next entry, or between the lines of the same entry. They are handy when a sentence is split in the wrong place.
- **Right-to-left** reverses text and fixes punctuation for Arabic, Hebrew and other RTL languages.
- **Effects** creates a flash or typewriter effect by splitting the entry into steps.
- **Read text from file...** replaces the texts with those of another file, keeping your times.

**Edit › Insert Unicode character › Character Map...** inserts any symbol. **Remove Unicode control characters** cleans invisible characters that some programs leave behind.

## Formatting {#formatting}

Select text and press **<kbd>Ctrl+B</kbd>**, **<kbd>Ctrl+I</kbd>** or **<kbd>Ctrl+U</kbd>** for bold, italic or underline, or use **Edit › Format** for strikeout, colour and clearing tags. Alignment buttons in the editor set the horizontal alignment and the vertical position (top, middle, bottom). Tero writes each as the right tag for the format you save to.

For ASS files, the **Style/Actor** column and the actor box let you assign a style or actor to each entry. **View › Display Actor on Preview** shows the actor's name on the video.

## Entries {#entries}

**Edit › Entries** works on whole entries:

- **Combine entries** (<kbd>Ctrl+K</kbd>) joins all selected entries into one. **Merge with next** and **Merge with previous** join two neighbours.
- **Divide entry** (<kbd>Ctrl+Shift+V</kbd>) splits every selected entry that is longer than the characters-per-line limit into several entries, and shares its time between them.
- **Distribute entries evenly** spreads the selected entries across their total time. It's also in the right-click menu of the list and of the timeline.
- **Sort** (<kbd>Ctrl+Y</kbd>) reorders entries by initial time.
- **Mark entry** / **Unmark entry** flags entries you want to come back to. Jump between marked entries with <kbd>Ctrl+F12</kbd> / <kbd>Ctrl+Shift+F12</kbd>.
- **Jump to next/previous without text** and **Jump to next/previous note** move through empty entries and entries with notes.

To add a note to an entry, right-click it in the list and choose **Notes...**. The same window edits the note, and **Delete note** removes it (or leave the text empty). Entries with a note show a small red mark in the list, and hovering the entry shows the note under a line, apart from its validation errors. Notes are saved with the file, or in a small hidden file for formats that cannot store them.

## Find and replace {#find-and-replace}

- **Find...** (<kbd>Ctrl+F</kbd>), **Find next** (<kbd>F3</kbd>), **Find previous** (<kbd>Shift+F3</kbd>).
- **Replace...** (<kbd>Ctrl+R</kbd>) searches the text, the translation or both, in all entries or from the selected one. Options: case-sensitive, whole word, preserve case on replace, and regular expressions.
- **Multiple replace...** (<kbd>Ctrl+Alt+M</kbd>) runs a list of find/replace pairs in one go. Each pair can be a regular expression.
- **Go to entry...** (<kbd>Ctrl+G</kbd>) and **Go to time...** (<kbd>F6</kbd>) jump to an entry number or a time in the video.

![Find and replace.](../images/dlg_findreplace.png)

## Selecting {#selecting}

The **Select** menu has **Select all** (<kbd>Ctrl+A</kbd>), **Invert selection** (<kbd>Ctrl+Shift+I</kbd>), **Select current to beginning** or **to end**, and **Modify selection...** (<kbd>Alt+A</kbd>). Modify selection picks entries whose text contains, starts with or ends with something, and adds them to, replaces or subtracts them from the current selection.

# Timing and synchronization {#timing}

You can time entries one by one in the editor or on the timeline, or fix a whole file at once with the tools in **Edit › Timings**. Most tools have a **Scope** option: all entries, selected entries, or from the selected entry to the end.

## Time formats and frame rates {#time-formats-and-frame-rates}

- **Time code mode** (Settings › General) shows times as **Media \[HH:MM:SS.ZZZ\]** (milliseconds) or **SMPTE \[HH:MM:SS:FF\]** (frames). SMPTE also supports drop-frame (DF) for 29.97 and 59.94 fps.
- **<kbd>F2</kbd>** switches the time boxes to time mode and **<kbd>Ctrl+F2</kbd>** to frame mode.
- The two FPS boxes on the toolbar are the **input FPS** (the frame rate the file was made for) and the **output FPS**. Setting a different output FPS converts every time, for example from 25 to 23.976 fps.

## Timing tools {#timing-tools}

| Tool | What it does |
|---|---|
| Adjust subtitle... (<kbd>Alt+L</kbd>) | Re-syncs a whole file from two points. Tell Tero the correct time of the first and last spoken lines (Simple), or of several entries (Advanced), and it stretches and shifts everything in between. Use it when a subtitle drifts. |
| Sync with audio... | Finds by itself how early or late all the entries are, by comparing them with the voice of the video (nothing is transcribed), and also a subtitle made for another frame rate (25, 24 or 23.976 fps). It shows the offset, the speed and how sure it is before you apply it. Also in the **Media** menu. |
| Shift times... (<kbd>Ctrl+Shift+D</kbd>) | Moves entries earlier (−) or later (+) by an offset. Absolute shifts by exactly that amount; Relative takes the current video position as the reference. |
| Set delay... (<kbd>Ctrl+D</kbd>) | Adds or removes a fixed delay. |
| Automatic duration... (<kbd>Ctrl+Shift+R</kbd>) | Sets each duration from its text: milliseconds per character, per word and per line. Choose whether to apply it always, only when longer or only when shorter than the current duration. |
| Duration limits... (<kbd>Ctrl+L</kbd>) | Forces a minimum and/or maximum duration. |
| Set gapping... | Sets the gap between consecutive entries, shortening the first, the second, both, or the one with fewer CPS. |
| Time expander/reducer... (<kbd>Ctrl+Shift+Y</kbd>) | Lengthens or shortens durations, optionally only for entries longer than N characters or N ms. |
| Round times... (<kbd>Alt+Shift+R</kbd>) | Rounds times to whole frames or to a number of milliseconds. |
| Read timings from file... (<kbd>Ctrl+Shift+T</kbd>) | Takes the times from another subtitle file and keeps your texts. |

Smaller commands sit in the same menu: **Edit initial time** / **Edit final time** focus the time boxes; **End Cue › Add one frame** (<kbd>Alt+Z</kbd>) and **Subtract one frame** (<kbd>Alt+X</kbd>) nudge the final time; **Extend length** stretches an entry to the previous or next one, applies the automatic duration, or sets the default gap.

## Timing while you watch {#timing-while-you-watch}

With a video loaded, you can time entries live:

- **Set initial time** (<kbd>Alt+C</kbd>) and **Set final time** (<kbd>Alt+V</kbd>) copy the current video position into the selected entry.
- **Start entry** (<kbd>Num 0</kbd>) and **End entry** (<kbd>Num .</kbd>) create entries as you go: press once when a line starts and once when it ends.
- **Move entry** (<kbd>Alt+M</kbd>) moves the selected entry to the current position without changing its duration.

## Video offset {#video-offset}

If the video has extra footage at the start (for example a countdown or bars), use **Media › Video offset...** to tell Tero the difference. Tero then shows and plays the subtitles at the right place without changing their times.

# Media player and timeline {#media-and-timeline}

Tero plays video and audio with the built-in mpv player and draws the audio waveform on the timeline, so you can see where each line is spoken and drag your entries into place.

![The Media menu.](../images/menu_media.png)

## Opening media {#opening-media}

- **Media › Open media...** (<kbd>Ctrl+P</kbd>) opens a video or audio file. Tero also opens it automatically when it has the same name as your subtitle.
- **Open media from URL...** plays a video from YouTube and many other sites through yt-dlp. Some tools (waveform, shot changes, audio to text) are not available for online media.
- **Information...** shows the file name, duration, frame rate, resolution and number of tracks. **Close media** (<kbd>Ctrl+Shift+P</kbd>) unloads it.

## Playback {#playback}

| Action | Shortcut |
|---|---|
| Play / Pause | <kbd>Ctrl+Space</kbd> |
| Play the selected entry | <kbd>Alt+Space</kbd> |
| Stop | <kbd>Ctrl+Backspace</kbd> |
| Rewind / Forward (5 seconds by default) | <kbd>Alt+Left</kbd> / <kbd>Alt+Right</kbd> |
| Previous / next frame | <kbd>Num 4</kbd> / <kbd>Num 6</kbd> |
| Back / forward 1 second | <kbd>Num 7</kbd> / <kbd>Num 9</kbd> |
| Back / forward 1 minute | <kbd>Num 1</kbd> / <kbd>Num 3</kbd> |
| Volume up / down | <kbd>Ctrl+Up</kbd> / <kbd>Ctrl+Down</kbd> |
| Bigger / smaller subtitles on the video | <kbd>Ctrl+Num +</kbd> / <kbd>Ctrl+Num −</kbd> |

The buttons under the video also let you change the **playback speed** and turn on **Update list on preview**, which follows the playing entry in the list. **Play selection** on the timeline can loop a fragment several times (set the loop count from its drop-down arrow).

## Picture and sound options {#picture-and-sound-options}

- **Aspect ratio**: Default, 4:3, 1.66:1, 16:9, 1.75:1, 1.85:1, 2.35:1, 2.39:1, **Auto-crop** (removes black bars detected in the current frame) and **Pan-and-scan**.
- **Audio stream**: choose the audio track when the video has several.
- **Audio channel**: Both channels, Left channel only or Right channel only. With one of the sides, it is heard in both speakers: useful when a stereo track has a different language (or the dialogue and the music) on each side. It is also in the menu of the video.
- **Audio filters**: Dialogue enhance, Speech normalizer and Surround, useful to hear quiet dialogue.
- **Video filters**: Blur, Deinterlace, Edge enhance, Emboss, Horizontal/Vertical flip, Negative, Sharpen and Vintage.
- **Save screenshot** saves the current frame as a PNG.
- **Web Preview...** creates a small web page with the video and your subtitles and opens it in your browser, so you can check them in a real web player.

## The timeline {#the-timeline}

The timeline shows the audio waveform, a time ruler, your entries as blue blocks and, when turned on, shot changes as vertical lines. If **Extract the waveform automatically when loading a video** is on (Settings › Media player), it appears as soon as you open a video. Otherwise use **Media › Extract waveform...** and pick the audio track. FFmpeg is needed for this. Next to the track you can choose the **channel**: all of them mixed (the default), left, right or center. In a 5.1 film the center channel usually carries the dialogue, so its waveform shows the speech without the music. **Voice filter** cleans the audio before drawing it (noise reduction and only the band of the voice), so the dialogue stands out; it takes several times longer. The extractor remembers both choices, also for the automatic extraction.

Toggle the timeline with **View › Timeline**. Its toolbar has play-selection, entry, zoom and shot-change buttons.

**Mouse actions on the timeline**

| To | Do this |
|---|---|
| Scroll left/right | Mouse wheel |
| Zoom in/out | Shift+wheel, or the zoom buttons |
| Make the waveform taller/shorter | Ctrl+wheel |
| Move the video to a point | Double-click on the waveform, or click the time ruler |
| Select a range | Drag across empty space |
| Create an entry from the range | Right-click › Add entry, or <kbd>Alt+Enter</kbd> |
| Change an entry's start or end | Drag its left or right edge |
| Move an entry | Drag its middle (all selected entries move together) |
| Extend the selected entry to a point | Shift+click |
| Add or remove an entry from the selection | Ctrl+click (Cmd+click on macOS) |
| Avoid snapping to shot changes and entries | Hold Ctrl while dragging |
| Allow overlapping the neighbour | Hold Alt while dragging |

When **Show the frame when dragging an entry edge in the timeline** is on, the video shows the exact frame under the edge as you drag.

The right-click menu also has **Play selection**, **Play from / before / after selection**, **Delete entry**, **Split entry at cursor position**, **Zoom to selection**, the shot-change commands ([chapter 8](#shot-changes)), **Center waveform** and **Detect silent zones** (lists the quiet parts so you can jump to them).

## Detect dialog segments {#detect-dialog-segments}

**Media › Detect dialog segments...** creates empty entries wherever the audio has speech, using the loudness threshold set in Settings › General. It replaces all existing entries, so use it on a new project. You can then type or transcribe the text.

# Shot changes {#shot-changes}

Shot changes are the cuts in the video. Professional guidelines ask subtitles to start and end a few frames away from a cut, and Tero can detect the cuts, show them on the timeline and snap your entries to them.

![The Shot changes window.](../images/dlg_shotchanges.png)

## Detecting, importing and exporting {#detecting-importing-and-exporting}

Open **Media › Shot changes...** with a video loaded.

1. **Detect.** Choose the **App to detect**: **Tero (built-in)**, **FFmpeg**, or **PySceneDetect** (if installed and set in Settings › Tools). Set the **Detection sensitivity** (lower finds more cuts) and click **Detect**. The times appear in the list, as HH:MM:SS:FF in SMPTE mode or in milliseconds in Media mode.

    - **Tero (built-in)** is the default and needs no extra program. It finds hard cuts to the exact frame, and also dissolves and fades, while ignoring flashes and camera movement.
    - With the built-in detector you can change the **Detection sensitivity** after detecting: the list updates at once, without analysing the video again.
    - If **Auto-crop** is on in the player (Media › Aspect ratio), only the picture inside the black bars is analysed.

2. **Import...** loads cuts from another program. Pick the **Time code for import** that matches the file: frames, seconds, milliseconds, HH:MM:SS.ZZZ, HH:MM:SS:FF, an EDL (Edit Decision List) or XML.

3. **Export...** saves the list for another program, in the **Time code for export** you choose.

4. **Offset** adds or subtracts a fixed time from every cut, for when the source started at a different timecode.

5. Click **Apply** to load the cuts into the timeline. Tero remembers them and reloads them the next time you open the same video.

## Working with shot changes {#working-with-shot-changes}

Turn the lines on or off with **View › Shot changes**. From the timeline's right-click menu or toolbar you can **Insert shot change** at the cursor (not available where there is already one in that frame), **Delete shot change**, and **Jump to previous / next shot change**. **Undo** and **Redo** also work with them. Hover the mouse over the line of a shot change to see its first frame in a small window (it can be turned off in **Settings › Media player**). **Show thumbnails** (in **View** and in the timeline's right-click menu) adds a small picture of each shot on the timeline, and **Regenerate thumbnails** redraws them. While the preview over the line is on, the thumbnails are hidden when a project is opened or the preview is turned on; they can still be shown with **Show thumbnails**.

**Show spectrogram** (in **View** and in the timeline's right-click menu) draws the spectrogram of the audio under the waveform: time from left to right, low frequencies at the bottom and high ones (up to 11 kHz) at the top, the louder the brighter. It makes it easier to see where speech starts and ends over music or noise. The waveform stays on top, translucent. The spectrogram is made when the audio is extracted and saved with the waveform (also in projects); a waveform extracted with an older version has none: extract the audio again to see it.

While you drag entries on the timeline, their edges snap to nearby shot changes (hold Ctrl to avoid it). To fix many entries at once, run **Tools › Fix subtitles...** with the options **Snap times to shot changes**, **Snap In Cue to shot change**, **Snap Out Cue to shot change**, **Snap In Cue away from shot change** and **Chaining entries**. How close counts as "near" and how many frames to keep from a cut are set in the convention profile (Settings › Conventions): *Shot change snap / threshold*, *Snap in cues after SC*, *Snap out cues before SC* and *Chaining*.

# Audio to text (automatic transcription) {#audio-to-text}

**Media › Audio to text...** listens to the video's audio and writes timed subtitles for you, using OpenAI's Whisper speech recognition. It runs on your own computer: nothing is uploaded.

![The Audio to text window.](../images/dlg_audiototext.png)

## Before you start {#before-you-start}

1. Load the video (or audio file).
2. Make sure an engine is installed. Download **Whisper.cpp** or **Faster-Whisper** from the Getting started wizard, or set their paths in Settings › Tools.
3. Download a model: click **...** next to **Model**, choose one and click **Download**.

| Engine | Best for |
|---|---|
| Whisper.cpp | Any computer. Runs on the processor; good speed with the smaller or quantized (q5, q8) models. |
| Faster-Whisper | Faster results and NVIDIA graphics cards. The first time, Tero offers to download the NVIDIA libraries (about 1.3 GB); without them it uses the processor. |

Models go from **tiny** (about 75 MB, fastest, least accurate) through **base**, **small** and **medium** to **large-v3** and **large-v3-turbo** (best accuracy, 1.5 to 3 GB). Models ending in **.en** are English-only and a little more accurate for English. Start with *small* or *large-v3-turbo* and move up if the result has too many mistakes.

## Options {#options}

- **Track**: the audio track to transcribe, and next to it the **channel**: all of them mixed, left, right or center. With a 5.1 track, the center channel usually has only the dialogue and gives fewer mistakes with music or effects.
- **Language**: the spoken language, or **Auto-detect**.
- **Add subtitles while transcribing**: entries appear in the list as they are recognised. **Load subtitles after transcription**: the list is filled at the end.
- **Translate to English**: Whisper translates the speech into English instead of transcribing it.
- **Mixed languages (detect each part)**: for audio that switches language. Available with Faster-Whisper when the language is Auto-detect.
- **Maximum line length** and **Maximum line count**: split the result to fit your limits.
- **Synchronize the current texts (only timings)**: keep the texts you already have and only take the times from the audio. Use it to time a script you already have.
- **Smart segmentation (using the conventions)**: rebuild the entries following the CPS, CPL and duration rules of the active convention profile, instead of Whisper's own segments.
- **Include sounds (\[Music\], \[Applause\]...)**: keep sound descriptions in the output.
- **Separate the voice from the music first (Demucs, slower)**: before transcribing, [Demucs](https://github.com/adefossez/demucs) takes the voice out of the music and effects, so noisy scenes are transcribed with fewer mistakes. Demucs is not included with Tero: install Python and then run `pip install demucs`. The first time, it downloads its model (about 80 MB). It is slow without an NVIDIA graphics card (or Apple Silicon). Tero looks for it in the PATH and in `~/.local/bin`. If it fails, the whole audio is transcribed as before.
- **Identify the speakers in Actor (number, 0 = automatic)**: Tero works out who is speaking and writes *Speaker 1*, *Speaker 2* and so on in the Actor of each entry. Enter the number of speakers if you know it, or leave 0 to detect it automatically. It works with Faster-Whisper only, together with **Load subtitles after transcription** or **Smart segmentation**, and not with *Synchronize the current texts*. The speakers are added to the actor list in the editor, so you can pick them for other entries.

Click **Generate**. A progress bar shows the work; long files take a while, especially with large models on the processor. When it finishes, review the text and timing; automatic transcription is a first draft, not a finished subtitle.

**Tip.** To time a transcript you already have without Audio to text, use **File › Import › Plain text...** with *Synchronize with the audio after importing* ([chapter 4](#files-and-formats)).

# Translation and transcription {#translation}

Tero has a dedicated mode for each: **Translator mode** puts the original and the translation side by side, and **Transcription mode** gives you a plain text editor for typing what you hear.

## Translator mode {#translator-mode}

Press **<kbd>Ctrl+T</kbd>** (View › Translator mode). The list gains a **Translation** column and the editor shows two text boxes: the original text on the left and your translation on the right, each with its own character and CPS count. Times are shared by both.

![Translator mode adds the Translation column and a second text box.](../images/translator_mode.png)

A typical workflow:

1. Open the original subtitle with **File › Load subtitle...**.
2. Switch on Translator mode and type the translation entry by entry. To start from an existing translation file, use **File › Load translation...**.
3. Save the translation as its own file with **File › Save translation as...**, or save both together with **File › Save project...** (`.stp`).

The find, replace, spell check, fix and quality tools let you choose the **Source**: Text, Translation or both.

## Auto translate {#auto-translate}

**Tools › Auto translate...** (<kbd>Ctrl+Shift+G</kbd>) translates the entries automatically. Choose the **Engine**, the **source** and **translation** languages, the **Input** (text or translation) and **Output** column, and the scope (all, selected, or from the selected entry). Always review machine translation.

| Engine | What it needs |
|---|---|
| Google Translate | An Internet connection. One entry at a time, without context. |
| OpenAI | An API key from OpenAI and a model, e.g. *gpt-4o-mini*. |
| Ollama (local) | [Ollama](https://ollama.com) running on your computer and a model downloaded in it, e.g. `ollama pull llama3.1`. No key and no Internet: nothing leaves your computer. |
| Other server (OpenAI compatible) | The address of any server with the OpenAI API (LM Studio, llama.cpp, OpenRouter...), its model and, if it asks for one, its key. |

With a language model the entries are sent in groups of 20, so it translates with the context of the dialogue. It is asked to keep the tags, the line breaks and the characters per line of the active convention profile. The server, model and key are kept in Tero's settings file on your computer.

![Auto translate.](../images/dlg_translate.png)

## Translation memory {#translation-memory}

A translation memory (TM) stores pairs of original and translated sentences in a standard `.tmx` file, so you can reuse earlier work.

1. **Tools › Translation memory › Settings...**: create or open a `.tmx` file and set its source and translation languages.
2. **Show...** (<kbd>F9</kbd>) opens the TM window. As you move through the entries, it lists similar sentences from the memory with a match percentage.
3. Press **<kbd>Ctrl+1</kbd>**, **<kbd>Ctrl+2</kbd>** or **<kbd>Ctrl+3</kbd>** to use the first, second or third suggestion, or click **Use**. Press **<kbd>Ctrl+Enter</kbd>** to validate the current translation and add it to the memory.
4. **Add translated lines to memory** adds every translated entry at once. **List...** shows the whole memory; **Save a copy...** exports it; **Open translation memories folder** shows where the files are.

## Terminology {#terminology}

**Tools › Terminology** works like the TM but for single terms (a glossary in `.tbx` format). Set the file and languages in **Settings...**, add terms with **Add...**, and open **Show...** to see the terms found in the current entry with their approved translations.

## Transcription mode {#transcription-mode}

Choose **View › Transcription mode**, or **New manual transcription** on the Welcome screen. The list is replaced by a free text editor, while the video and timeline stay available.

- Play the video and type what you hear.
- Press **<kbd>Ctrl+J</kbd>** to insert the current video time, for example *(00:01:23:10)* in SMPTE mode, or *(00:01:23.400)* in Media mode. Click a time in the text to jump the video to it.
- Save your work with **File › Export › Transcription...** and reopen it with **File › Import › Transcription...**.
- When the transcript is ready, use **File › Import › Plain text...** with *Synchronize with the audio* to turn it into timed subtitles.

Leaving Transcription mode with unsaved text asks for confirmation, because the text would be lost.

# Quality control {#quality-control}

Tero checks your subtitles against a **convention profile**: a set of rules for reading speed, line length, durations and gaps. Pick the profile that matches your client, then use Fix subtitles, Quality check and Spell check before delivering.

## Convention profiles {#convention-profiles}

Choose the active profile in **Settings › Conventions › Profile**. Tero includes profiles for Netflix (several languages, adults and children), Amazon Prime Video, Disney, BBC, Channel 4, ARD/ORF/SRF/ZDF, DCMP, TED and TikTok/YouTube Shorts. Click **...** next to the list to create your own or change one.

| Rule | Example (Netflix English, adults) |
|---|---|
| Characters per second (CPS) | 20 |
| Words per minute (WPM) | 240 |
| Characters per line (CPL) | 42 |
| Maximum line count | 2 |
| Minimum / maximum duration | 833 ms / 7000 ms |
| Minimum gap | 2 frames |
| Shot change snap, in/out cue distance, chaining | in frames (see [chapter 8](#shot-changes)) |
| Repeatable and prohibited characters | e.g. @, http, www, # |

The list marks every entry that breaks a rule (Settings › General › **Show errors in list**), and the CPS bar in the editor warns you as you type.

## Fix subtitles {#fix-subtitles}

**Tools › Fix subtitles...** (<kbd>Ctrl+Shift+F</kbd>) finds common problems and shows, for each one, the entry, the action, the current text or time and the result after fixing. The left panel lists every check with the number of problems found. Untick the checks or individual rows you do not want, then click **Apply**.

![Fix subtitles: checks on the left, proposed changes on the right.](../images/dlg_fixsubtitles.png)

Checks include: unnecessary spaces and dots, invalid tags, durations too short or too long, overlapping times, bad timing values, short lines that can be joined, overlong lines to break, empty entries, ellipsis to the single … character, prohibited characters, hearing-impaired text, repeated entries and characters, incomplete hyphenated lines, hyphen spacing, spaces inside brackets, interrobang order, common OCR errors, snapping to shot changes, chaining, tag cleanup, straight and curly quotes, and switched or mismatched brackets. Choose the **Convention**, the **Source** (text or translation) and the **OCR Script** language at the bottom.

## Quality check {#quality-check}

**Tools › Quality check...** (<kbd>F8</kbd>) lists every entry that breaks a rule of the profile: CPS, WPM, CPL, maximum lines, minimum and maximum duration, minimum gap, and bracket problems. Double-click a row to go to the entry. Unlike Fix subtitles, it changes nothing, so use it as a final report.

![Quality check.](../images/dlg_qualitycheck.png)

## Spell check {#spell-check}

**Tools › Spell check...** (<kbd>F7</kbd>) goes through the text word by word. For each unknown word it offers **Suggestions**; choose **Change** or **Change all** to fix it, **Skip** or **Skip all** to leave it, or **Add** to put it in your dictionary.

![Spell check.](../images/dlg_spellcheck.png)

Select the language in the **Dictionary** box, or click the language in the status bar. Tero ships with Hunspell dictionaries for English (US, UK), Spanish, Portuguese (Brazil and Portugal), Italian, Bulgarian, Korean, Russian and others; to add another language, copy its Hunspell `.aff` and `.dic` files into the `Dictionaries` folder. Press **<kbd>F4</kbd>** (Web reference) to look up the word under the cursor on the website set in Settings › General.

## Review with AI {#review-with-ai}

**Tools › Review with AI...** asks a language model to fix the spelling, the grammar and the punctuation of the entries. It uses the same engines as [Auto translate](#auto-translate) (OpenAI, Ollama or another OpenAI compatible server), with the same server, model and key. Choose the **Language** of the subtitles (or Auto-detect), what to **Review** (the text or, in translator mode, the translation) and the scope, and click **Review**. The entries go in groups of 20, so the model sees the context of the dialogue, and it is asked to fix only errors: not to rephrase, shorten or change the style, and to keep the tags and line breaks.

Nothing changes until you click **Apply**. Each suggested change is listed with the text **Before** and **After**, the words that change marked in color. Untick the ones you don't want (right-click to tick or untick them all), and select a row to see both texts in full below the list: the text after can be edited, and what you write is what is applied. All the changes applied are undone at once with Undo.

# More tools {#more-tools}

The **Tools** and **Media** menus also hold tools for batch work, media files, voice and Dolby Vision metadata.

![The Tools menu.](../images/menu_tools.png)

## Batch convert {#batch-convert}

**Tools › Batch convert...** (<kbd>Ctrl+M</kbd>) converts many subtitle files in one go. Add files with **Add...** or a whole folder with **Scan...**, then choose the output **Folder**, **Format**, **Encoding**, and the **Input FPS** and **Target FPS** if you also want to change the frame rate. Click **Apply**; the Status column shows the result for each file.

![Batch convert.](../images/dlg_batchconvert.png)

## Stream extractor {#stream-extractor}

**Tools › Stream extractor...** lists the tracks inside a video file (ID, type, language, format) and saves the subtitle or audio tracks you select to an output folder. Use it to pull the embedded subtitles out of an MKV or MP4. Requires FFmpeg.

## Text to speech and dubbing {#text-to-speech-and-dubbing}

Both tools use the ElevenLabs voice service. Enter your **ElevenLabs API key** in Settings › Tools first; usage counts against your ElevenLabs quota.

- **Tools › Text to speech...** turns each entry into an audio file in the folder you choose. Pick the **Voice**, adjust **Stability**, **Similarity boost**, **Style exaggeration** and **Speaker boost**, and click **Preview** to listen first.
- **Media › Dubbing...** creates a dubbed version of the video: it generates a voice for every entry and mixes it with the video, optionally over **Background music** at the volume you set. Use one **Global voice** for everything, or untick it to pick a voice for each entry. **Subtitle track** also adds your subtitles as a track in the new video.

## Video tools {#video-tools}

- **Media › Generate blank video...** makes a placeholder video of any resolution, FPS and duration, with a solid colour, an image, SMPTE colour bars, a burned-in timecode and a 1 kHz test tone. Useful when you have to time subtitles without the final picture.
- **File › Export › Video with hardcoded subtitles...** burns the subtitles into the picture ([chapter 4](#files-and-formats)).
- **File › Export › Video with subtitle tracks...** puts the subtitles inside an MKV, MP4 or MOV as tracks, without re-encoding ([guide](#add-subtitle-tracks-to-video)).

## Dolby Vision metadata {#dolby-vision-metadata}

When a film is re-edited or conformed, its Dolby Vision metadata (the `DolbyLabsMDF` XML file delivered with the graded ProRes) has to follow the new cut. Tero opens that XML, shows each shot on the timeline over the video, and lets you trim, extend or move the shots frame by frame.

1. **Open the XML** with **File › Load subtitle...**; Tero recognises it on its own. Each shot becomes an entry named *Shot 1*, *Shot 2* and so on, with *\[N dynamic frames\]* when it has per-frame metadata (dissolves and fades) and *\[source\]* when it has a source in point. The frame rate is taken from the XML, so Tero does not ask for it.
2. **Load the video** (the new ProRes) as usual. By default the first frame of the video is the first shot of the XML.
3. **Open Media › Dolby Vision metadata...** The window can stay open while you play the video and work on the timeline.
4. **Save** with **File › Save subtitle** (<kbd>Ctrl+S</kbd>). The file stays a Dolby Vision XML.

![The Dolby Vision metadata window, showing where a frame falls and a cut that is one frame away from the shot change of the video.](../images/dlg_dolbyvision.png)

**Deleting or inserting frames.** Choose **Delete frames** or **Insert frames**. In **At**, type a record timecode (for example `01:21:51:21`) or a frame number, or click **Video position** to use the frame you are seeing. Tero tells you where that frame falls, for example *the frame 61 of 136 of "Shot 2"*. Enter the **Number of frames** and click **Apply**. The shot that holds those frames gets shorter or longer, and all the following shots move with it. Frames inserted exactly at a cut go to the start of the shot that begins there; tick **At a cut, add the inserted frames to the end of the previous shot** to add them to the earlier shot instead.

**Checking the cuts.** Detect the shot changes of the video first (**Media › Shot changes...**, see [chapter 8](#shot-changes)). Then set **Search up to (frames)** and click **Check**. Tero lists each cut of the XML that is a few frames away from a shot change (with the difference in frames), each cut with no shot change nearby, and each shot change with no cut. Double-click a line to go to that frame, and click **Move the cut to the shot change** to fix it.

**First frame of the video.** If the video does not start at the first shot, type the record timecode of its first frame and click **Set**. This only changes how the entries line up with the video; the timecodes in the XML do not change. It also clears the undo history.

**What is saved.** Tero writes the XML exactly as it was read and changes only the timing: the record in point and duration of each shot, the source in point when the head of a shot changed, and the per-frame metadata, so every frame keeps its own values (an inserted frame copies the one before it). A shot whose frames were all deleted is removed. If the shots have gaps or overlaps when you save, Tero warns you and selects the first problem.

Everything can be undone, and you can also edit the shots the usual way: drag a cut on the timeline, shift times or split a shot. To remove a frame from the middle of a shot, use the window, not the timeline. The list may show rule warnings (short gaps, CPS) because the shots are not subtitles; you can ignore them. Only a Dolby Vision XML opened in Tero can be saved in this format.

## Help menu {#help-menu}

- **Check for updates...** tells you if a newer Tero is available and offers to show the changelog.
- **Setup wizard...** reopens the Getting started wizard, for example to download a component you skipped.
- **Help** (<kbd>F1</kbd>) opens the online help, and **About...** shows the version and build details.

# Keyboard shortcuts {#keyboard-shortcuts}

Every command can have a shortcut. The table lists the defaults of the built-in **Tero** preset on Windows and Linux. macOS has its own preset that uses Cmd for the common commands (<kbd>Cmd+N</kbd>, <kbd>Cmd+O</kbd>, <kbd>Cmd+S</kbd>, <kbd>Cmd+Z</kbd> and so on); see Settings › Shortcuts for the full list. Keys marked *Num* are on the numeric keypad.

| Area | Command | Shortcut |
|---|---|---|
| File | New project / Load subtitle / Save subtitle | <kbd>Ctrl+N</kbd> / <kbd>Ctrl+O</kbd> / <kbd>Ctrl+S</kbd> |
| File | Save subtitle as... / Save translation | <kbd>Alt+Shift+O</kbd> / <kbd>Ctrl+Shift+S</kbd> |
| File | Close subtitles | <kbd>Ctrl+W</kbd> |
| Edit | Undo / Redo | <kbd>Ctrl+Z</kbd> / <kbd>Ctrl+Shift+Z</kbd> |
| Edit | Insert entry after / before | <kbd>Ins</kbd> / <kbd>Shift+Ins</kbd> |
| Edit | Delete entries | <kbd>Shift+Del</kbd> |
| Edit | Combine entries / Divide entry | <kbd>Ctrl+K</kbd> / <kbd>Ctrl+Shift+V</kbd> |
| Edit | Settings... | <kbd>Alt+S</kbd> |
| Text | Bold / Italic / Underline | <kbd>Ctrl+B</kbd> / <kbd>Ctrl+I</kbd> / <kbd>Ctrl+U</kbd> |
| Text | Autobreak / Unbreak | <kbd>Ctrl+E</kbd> / <kbd>Ctrl+Shift+U</kbd> |
| Text | Convert case... | <kbd>Ctrl+Shift+C</kbd> |
| Text | Swap text and translation | <kbd>Ctrl+Shift+W</kbd> |
| Entries | Previous / next entry | <kbd>Num 2</kbd> / <kbd>Num 8</kbd> |
| Entries | Mark / Unmark entry | <kbd>Ctrl+Shift+M</kbd> / <kbd>Ctrl+Shift+A</kbd> |
| Find | Find / Find next / Find previous | <kbd>Ctrl+F</kbd> / <kbd>F3</kbd> / <kbd>Shift+F3</kbd> |
| Find | Replace / Multiple replace | <kbd>Ctrl+R</kbd> / <kbd>Ctrl+Alt+M</kbd> |
| Find | Go to entry / Go to time | <kbd>Ctrl+G</kbd> / <kbd>F6</kbd> |
| Timings | Shift times / Set delay | <kbd>Ctrl+Shift+D</kbd> / <kbd>Ctrl+D</kbd> |
| Timings | Adjust subtitle / Duration limits | <kbd>Alt+L</kbd> / <kbd>Ctrl+L</kbd> |
| Timings | End cue +1 frame / −1 frame | <kbd>Alt+Z</kbd> / <kbd>Alt+X</kbd> |
| Tools | Fix subtitles / Quality check / Spell check | <kbd>Ctrl+Shift+F</kbd> / <kbd>F8</kbd> / <kbd>F7</kbd> |
| Tools | Auto translate / Batch convert | <kbd>Ctrl+Shift+G</kbd> / <kbd>Ctrl+M</kbd> |
| Tools | Translation memory / use suggestion 1–3 / validate | <kbd>F9</kbd> / <kbd>Ctrl+1–3</kbd> / <kbd>Ctrl+Enter</kbd> |
| View | Translator mode / Media preview | <kbd>Ctrl+T</kbd> / <kbd>Ctrl+Q</kbd> |
| View | Undock media / Undock timeline | <kbd>F10</kbd> / <kbd>F11</kbd> |
| View | Time mode / Frame mode | <kbd>F2</kbd> / <kbd>Ctrl+F2</kbd> |
| Media | Open media / Close media | <kbd>Ctrl+P</kbd> / <kbd>Ctrl+Shift+P</kbd> |
| Media | Play-Pause / Play selection / Stop | <kbd>Ctrl+Space</kbd> / <kbd>Alt+Space</kbd> / <kbd>Ctrl+Backspace</kbd> |
| Media | Rewind / Forward | <kbd>Alt+Left</kbd> / <kbd>Alt+Right</kbd> |
| Media | Previous / next frame | <kbd>Num 4</kbd> / <kbd>Num 6</kbd> |
| Media | Set initial time / Set final time / Move entry | <kbd>Alt+C</kbd> / <kbd>Alt+V</kbd> / <kbd>Alt+M</kbd> |
| Media | Start entry / End entry / Add entry | <kbd>Num 0</kbd> / <kbd>Num .</kbd> / <kbd>Alt+Enter</kbd> |
| Transcription | Insert current time | <kbd>Ctrl+J</kbd> |
| Help | Help | <kbd>F1</kbd> |

## Changing shortcuts {#changing-shortcuts}

Open **Settings › Shortcuts**.

1. Choose a **Category** (File, Edit, Timings, Media...). The list shows each command with its current shortcut in brackets.
2. Select a command and press the new key combination in the **Shortcut** box. If the keys are already used, Tero tells you by which command.
3. To keep your own set, click **Save as...** and give the preset a name. Switch presets from the **Preset** list and click **Apply**.

Presets are stored as `.key` files in the `Shortcuts` folder (on macOS, in the `tero` folder in your home folder), so you can copy them to another computer.

# Settings {#preferences}

Open **Edit › Settings...** (<kbd>Alt+S</kbd>). Pick a page on the left; changes apply as soon as you make them.

## General {#general}

![Settings: General](../images/set_general.png)

| Option | What it does |
|---|---|
| Language | Interface language. |
| Web reference | Website used by <kbd>F4</kbd> to look up a word (`%s` is replaced by the word). |
| Time code mode | Media (milliseconds) or SMPTE (frames). |
| Default input frame rate / file encoding / file format | Used for new files and when they cannot be detected. |
| Shift time (ms) | Step used by the quick shift commands. |
| Dialogue segments detection threshold (rms) | Loudness above which Detect dialog segments counts audio as speech. |
| Auto-backup every (minutes) | Backup interval; 0 turns it off. |
| Quotation marks / Replace " and ' while typing | Style of smart quotes, and whether to convert straight quotes as you type. |
| Show splash window, Use Tero file dialog | Startup splash and Tero's own open/save dialog instead of the system one. |
| Prompt when deleting subtitles / for FPS / for Encoding / when saving with errors | Which confirmations Tero asks for. |
| Interpret tags in list, Show errors in list | Draw italics etc. in the list, and show error icons. |
| Show gap in timeline, Show CPS bar, Write BOM on save | Display and saving details. |
| Round brackets ( ) mark hearing impaired text | Treat text in round brackets as hearing-impaired, in addition to square brackets. |

## Conventions {#conventions}

![Settings: Conventions](../images/set_conventions.png)

The active **Profile** and its rules: new subtitle duration, minimum duration (and per word), maximum duration, minimum gap (ms or frames), maximum lines, CPS, WPM, CPL (for multi-line and one-line entries), characters excluded from the CPS count, shot-change snapping and chaining in frames, repeatable and prohibited characters, and whether to add "..." when an entry is split. See [chapter 11](#quality-control).

## Appearance {#appearance}

![Settings: Appearance](../images/set_appearance.png)

Theme (automatic, light or dark), **List mode** (List or Block layout), list and text box font sizes, the colours, border, shadow, background and size of the subtitles drawn on the video, and the waveform and entry colours on the timeline.

## Shortcuts {#shortcuts}

![Settings: Shortcuts](../images/set_shortcuts.png)

Presets and individual shortcuts. See [chapter 13](#keyboard-shortcuts).

## Media player {#media-player}

![Settings: Media player](../images/set_mediaplayer.png)

| Option | What it does |
|---|---|
| Autoplay on media load | Start playing as soon as a video opens. |
| mpv handles subtitles for preview | Let mpv render the subtitles (with full ASS styling) instead of Tero's overlay. |
| Use hardware video decoding | Use the graphics card to decode video. Turn it off if the picture is black or broken. |
| Show the frame when dragging an entry edge in the timeline | Live frame preview while you drag. |
| Extract the waveform automatically when loading a video | No need to run Extract waveform by hand. |
| Seek time (ms) | Jump size of Rewind and Forward. |
| Frame step | Frames moved by Previous/Next frame. |
| Additional mpv options | Extra `option=value` lines passed to mpv, for advanced users. |

## Tools {#tools}

![Settings: Tools](../images/set_tools.png)

Paths to **FFmpeg**, **PySceneDetect**, **Whisper.cpp**, **Faster-Whisper**, **yt-dlp** (each with a **Download** or **Update** button; on Linux FFmpeg comes from your distribution) and **Tesseract**, plus your **ElevenLabs API key**. Click a tool's name to open its website, and **...** to browse for the program. Leave a path empty if you do not use that tool.

# Troubleshooting and FAQ {#troubleshooting}

Most problems come from a missing helper program or a wrong frame rate or encoding. Check these first.

| Problem | What to try |
|---|---|
| "Unable to find the required libraries to run the embedded mpv player" | libmpv is missing. Run **Help › Setup wizard...** and download it (on Linux, install `libmpv` with your package manager). |
| The video is black or stutters | In Settings › Media player, turn **Use hardware video decoding** off (or on), then reopen the video. Update your graphics drivers. |
| No waveform | Make sure FFmpeg is set in Settings › Tools, then use **Media › Extract waveform...**. Videos without an audio track have no waveform. |
| Open media from URL stopped working | Sites change often. Click **Update** next to YT-DLP in Settings › Tools. |
| PySceneDetect is not offered | Install it, then set its path in Settings › Tools (or restart Tero so it is found automatically). |
| Audio to text does nothing or is very slow | Check the engine path and that a model is downloaded. Try a smaller or quantized model, or Faster-Whisper with an NVIDIA card. |
| Accented or non-Latin letters look wrong | The encoding was guessed wrongly. Turn on **Prompt for Encoding before loading a file** and reopen, or choose the right encoding in Save as. Save as UTF-8 when the format allows it. |
| Subtitles drift further out of sync over time | The frame rate is wrong. Try **Edit › Timings › Sync with audio...**, set the correct input/output FPS on the toolbar, or use **Edit › Timings › Adjust subtitle...**. |
| Subtitles are early or late by the same amount everywhere | Use **Sync with audio...** to find the offset, **Shift times...** or **Set delay...**, or **Video offset...** if the video has extra footage at the start. |
| "Tesseract could not be run" during SUP import | Check the Tesseract path in Settings › Tools and download the OCR language again. |
| Tero closed before I saved | Use **File › Restore backup...**. |
| Tero shows "Access violation" or closes unexpectedly | Tero writes the details to `TeroSubtitler-crash.log`, in your temporary folder (`%TEMP%` on Windows, `/tmp` on Linux) or in `~/Library/Logs` on macOS. Attach that file when you report the problem on [GitHub Issues](https://github.com/URUWorks/TeroSubtitler/issues). |
| A shortcut does nothing | It may be used by another command or by the system. Check it in Settings › Shortcuts. |
| I want to start over with default settings | Close Tero and delete `tero.cfg` (see [chapter 2](#installation)). |

## Getting help {#getting-help}

- Report bugs and request features on [GitHub Issues](https://github.com/URUWorks/TeroSubtitler/issues).
- Talk to other users on the project's [Discord](https://discord.gg/EqzXEa8pHK).
- See what changed in each version in **Help › Check for updates...** or in `changelog.txt`.

# How to synchronize subtitles with the video {#sync-subtitles}

Use **Adjust subtitle** when the subtitles start in the right place but drift further out of sync as the video goes on, or when both the start and the end are wrong. Tero re-times the whole file from two points you give it.

## Before you start {#before-you-start}

- Open the subtitle with **File › Load subtitle...** and the video with **Media › Open media...**.
- Check what kind of problem you have. If every line is early or late by the **same amount**, follow [How to fix subtitle delay](#fix-subtitle-delay) instead. If the drift is about 4%, the frame rate is probably wrong: see [How to convert 23.976 to 25 FPS](#convert-fps).

## Steps {#steps}

1. Choose **Edit › Timings › Adjust subtitle...** (<kbd>Alt+L</kbd>) and leave **Simple** selected.
2. Play the video to the moment the **first** line is actually spoken and pause it. Click the blue button next to **First spoken line** to take the current video position. Typing a time in the box moves the video there, so you can check it.
3. Go to the moment the **last** line is spoken and do the same with **Last spoken line**.
4. Click **Apply**. Tero stretches and shifts every entry between the two points.
5. Play a few lines from the middle of the video to check the result.

![Adjust subtitle: set the real times of the first and last spoken lines, or use Advanced to add more points.](../images/g_adjust.png)

## When two points are not enough {#when-two-points-are-not-enough}

If the subtitle drifts unevenly (for example, a version with a different cut or ad breaks), choose **Advanced**. Pick an entry with **Subtitle #**, set the time it should have (the blue button takes the video position) and click **+** to add it to the list. Repeat for several entries spread across the video, then click **Apply**.

## Tips {#tips}

- Everything can be undone with <kbd>Ctrl+Z</kbd>.
- To fix a single line, select it and use **Set initial time** (<kbd>Alt+C</kbd>) and **Set final time** (<kbd>Alt+V</kbd>) while the video plays, or drag its edges on the timeline ([chapter 7](#media-and-timeline)).
- To make subtitles start and end on the cuts of the video, see [chapter 8](#shot-changes).

# How to convert SRT to ASS {#convert-srt-to-ass}

Converting a subtitle to another format only takes a different choice in the save dialog. This guide uses SRT to ASS, but the same steps work for any of the 45+ formats Tero supports.

## Steps {#steps}

1. Open the `.srt` file with **File › Load subtitle...** (<kbd>Ctrl+O</kbd>).
2. Choose **File › Save subtitle as...**.
3. In the file type list at the bottom right, choose **Advanced SubStation Alpha (\*.ass)**.
4. Type a name and click **Save**. Tero adds the `.ass` extension for you.

![The file type list of the save dialog decides the format.](../images/g_saveas.png)

If Tero warns that the subtitles break some rules (for example, a line that is too fast to read), you can still save: the warning comes from the quality checks ([chapter 11](#quality-control)), not from the conversion.

## What changes in the file {#what-changes-in-the-file}

- Bold, italic and underline become ASS tags (`{\i1}...{\i0}`), and line breaks become `\N`.
- Tero writes a standard **Default** style, so the file plays correctly in any player.
- The **Style/Actor** column lets you give entries a style or actor name before saving.

Converting the other way (ASS to SRT) works the same, but SRT cannot keep styles or positions.

## Converting many files {#converting-many-files}

Use **Tools › Batch convert...** (<kbd>Ctrl+M</kbd>): add the files or a whole folder, choose the output **Format** and **Folder**, and click **Apply** ([chapter 12](#more-tools)).

# How to fix subtitle delay {#fix-subtitle-delay}

When every subtitle appears too early or too late by the same amount, move them all at once with **Shift times**.

## Find out the delay {#find-out-the-delay}

1. Open the subtitle and the video.
2. Select the first entry and note its initial time.
3. Play the video and pause it where that line is actually spoken. The difference between the two times is the delay. Lines that appear too **early** need a **+** shift; lines that appear too **late** need a **−** shift.

## Shift every entry {#shift-every-entry}

1. Choose **Edit › Timings › Shift times...** (<kbd>Ctrl+Shift+D</kbd>).
2. In **Offset**, choose **+** (later) or **−** (earlier) and type the delay, for example `00:00:01:12` (one second and 12 frames, 1.5 s at 25 fps; in Media mode you would type `00:00:01.500`).
3. Choose **Absolute**. When a video is loaded Tero selects **Relative** by default, which works from the video position instead.
4. Under **Scope**, choose **All entries** (or **From selected entry** if only the second half of the file is off).
5. Click **Apply** and play a few lines to check.

![Shift times with an absolute offset applied to all entries.](../images/g_shift.png)

**Set delay...** (<kbd>Ctrl+D</kbd>) does the same with fewer options:

![Set delay: a direction, an amount and the scope.](../images/g_delay.png)

## Other ways {#other-ways}

- Select all entries (<kbd>Ctrl+A</kbd>) and drag them on the timeline: all selected entries move together.
- If the video has extra footage at the start (a countdown, bars or a logo), use **Media › Video offset...** instead. Tero then plays the subtitles at the right place without changing their times.
- If the delay grows over time, the problem is a drift: see [How to synchronize subtitles with the video](#sync-subtitles).

# How to convert 23.976 to 25 FPS {#convert-fps}

Films are shot at 23.976 (or 24) frames per second, but many TV versions in Europe run at 25 fps. The usual 25 fps version is simply played about 4% faster (so a 100-minute film lasts about 96 minutes), and the subtitles must be shortened to match.

## Steps {#steps}

1. Open the subtitle. If Tero asks for the frame rate, choose the one the subtitle was made for, **23.976**.
2. On the toolbar, check that the first box (**input FPS**) says **23.976**.
3. Open the second box (**output FPS**) and choose **25**. Tero recalculates every time at once.
4. Open the 25 fps video and check a few lines near the start and the end.
5. Save the subtitle.

![The input FPS (left) and output FPS (right) boxes on the toolbar.](../images/g_fps.png)

Every entry keeps its frame numbers, so the conversion is exact. Undo it with <kbd>Ctrl+Z</kbd> if you picked the wrong value.

## Good to know {#good-to-know}

- The same steps work in the other direction (25 to 23.976) and for any other pair, such as 24 to 25 or 29.97 to 25.
- If the 25 fps video has the **same running time** as the original (it was converted by repeating frames, not sped up), the subtitles don't need converting: leave the FPS boxes as they are.
- To convert many files at once, use **Tools › Batch convert...** and set **Input FPS** and **Target FPS** (see [How to convert many subtitle files at once](#batch-convert-subtitles)).

# How to generate subtitles with Whisper {#generate-subtitles-whisper}

**Audio to text** listens to the video and writes timed subtitles for you, using OpenAI's Whisper speech recognition. It runs on your own computer, so nothing is uploaded.

## Before you start {#before-you-start}

- Install an engine: **Whisper.cpp** (any computer) or **Faster-Whisper** (faster, and uses NVIDIA graphics cards). Download them from **Help › Setup wizard...** or set their paths in Settings › Tools.
- Open the video with **Media › Open media...**.

## Steps {#steps}

1. Choose **Media › Audio to text...**.
2. Choose the **Engine**, then click **...** next to **Model**, pick a model and click **Download**. *small* or *large-v3-turbo* are good starting points; larger models are more accurate but slower.
3. Choose the spoken **Language**, or leave **Auto-detect**.
4. Choose **Load subtitles after transcription** and tick **Smart segmentation (using the conventions)**, so the entries follow the reading-speed and line-length rules of your convention profile.
5. Click **Generate** and wait. Long videos take a while, especially with large models on the processor.

![Choose and download a Whisper model.](../images/g_models.png)

![The Audio to text window.](../images/dlg_audiototext.png)

## After transcribing {#after-transcribing}

- Read the whole text against the video: automatic transcription is a first draft.
- Run **Tools › Quality check...** (<kbd>F8</kbd>) and **Tools › Spell check...** (<kbd>F7</kbd>) before you deliver ([chapter 11](#quality-control)).
- With Faster-Whisper, **Identify the speakers in Actor** writes *Speaker 1*, *Speaker 2*... in the Actor of each entry ([chapter 9](#audio-to-text)).
- If you already have the script, tick **Synchronize the current texts (only timings)** to keep your text and take only the times from the audio.

# How to edit Blu-ray subtitles {#edit-bluray-subtitles}

Blu-ray subtitles (`.sup` files) are pictures, not text. Tero reads the pictures with Tesseract OCR, turns them into editable text, and can render them back to a new `.sup` when you are done.

## Before you start {#before-you-start}

Make sure **Tesseract** is installed: download it from **Help › Setup wizard...** or set its path in Settings › Tools.

## Turn the SUP into text {#turn-the-sup-into-text}

1. Choose **File › Import › Blu-ray SUP...** and open the `.sup` file. Tero shows each picture with its times.
2. Choose the **Language** of the subtitles. Click **...** to download another language.
3. Click **OCR**. The recognised text appears next to each picture. Click a row to compare the picture with its text.
4. Click **Import** to load the entries into the subtitle list.

![Import Blu-ray SUP after OCR: the picture of the selected entry above, the recognised text below.](../images/g_importsup.png)

## Clean up the text {#clean-up-the-text}

OCR can confuse similar letters (l and I, 0 and O) or mark a line as italic when it is not, as in entry #8 above. Read the text against the pictures, then run **Tools › Fix subtitles...** with the **OCR Script** set to your language: it corrects the most common OCR mistakes. Finish with a spell check (<kbd>F7</kbd>).

## Save the result {#save-the-result}

- To deliver a text subtitle, use **File › Save subtitle as...** and choose the format, for example SubRip.
- To make a new Blu-ray subtitle, choose **File › Export › Blu-ray SUP / BDN / VobSub...**, pick the **Font**, **Size**, **Safe area** and **Video resolution**, and click **Save...**. The preview shows how the text will look.

![Export Blu-ray SUP: font, size, safe area and resolution, with a preview.](../images/g_exportsup.png)

# How to create subtitles from audio {#create-subtitles-from-audio}

This guide shows how to make subtitles by hand, using the audio waveform to place each line. To let Tero write the text for you, see [How to generate subtitles with Whisper](#generate-subtitles-whisper).

## Before you start {#before-you-start}

1. Choose **File › New project** (<kbd>Ctrl+N</kbd>) and open the video or audio file with **Media › Open media...**.
2. Make sure the waveform is visible on the timeline. If it isn't, use **Media › Extract waveform...** (FFmpeg is needed).

## Option 1: let Tero find the speech {#option-1-let-tero-find-the-speech}

Choose **Media › Detect dialog segments...**. Tero creates an empty entry wherever the audio has speech. It replaces all existing entries, so use it on a new project. Then select each entry, press <kbd>Alt+Space</kbd> to hear it, and type what is said.

![After Detect dialog segments: one entry for each piece of speech on the waveform.](../images/g_segments.png)

## Option 2: draw each line on the waveform {#option-2-draw-each-line-on-the-waveform}

1. Drag across the waveform over a piece of speech to select it. Use Shift+wheel to zoom in.
2. Right-click the selection and choose **Add entry**, or press <kbd>Alt+Enter</kbd>.
3. Type the text in the editor. Drag the edges of the entry on the timeline to adjust it.

![Right-click a selection on the timeline to add an entry.](../images/g_timeline_menu.png)

## Option 3: time as you listen {#option-3-time-as-you-listen}

Play the video and press **<kbd>Num 0</kbd>** when a line starts and **<kbd>Num .</kbd>** when it ends. Tero creates an entry each time; type the text afterwards.

## Tips {#tips}

- In Settings › General, **Dialogue segments detection threshold** decides how loud the audio must be to count as speech.
- If you prefer to type a full transcript first, use **View › Transcription mode**, then turn it into timed entries with **File › Import › Plain text...** and *Synchronize with the audio after importing* ([chapter 10](#translation)).

# How to translate subtitles {#translate-subtitles}

**Translator mode** shows the original and the translation side by side, with the same times, so you only have to type the translation.

## Steps {#steps}

1. Open the original subtitle with **File › Load subtitle...**.
2. Press <kbd>Ctrl+T</kbd> (**View › Translator mode**). A **Translation** column and a second text box appear.
3. Select each entry and type its translation in the right-hand text box. The CPS and characters-per-line counters work for the translation too.
4. Save the translation as its own file with **File › Save translation as...**, or save both together with **File › Save project...** (`.stp`).

![Translator mode: original on the left, translation on the right.](../images/translator_mode.png)

## Get a head start {#get-a-head-start}

- **Tools › Auto translate...** (<kbd>Ctrl+Shift+G</kbd>) fills the Translation column with Google Translate. Always review the result.
- A **translation memory** suggests sentences you translated before (**Tools › Translation memory**, <kbd>F9</kbd>), and **Terminology** shows the approved translation of key terms ([chapter 10](#translation)).

![Auto translate fills the Translation column.](../images/dlg_translate.png)

## Before delivering {#before-delivering}

Run the spell check, Fix subtitles and Quality check with **Source** set to **Translation**, so they check the translated text.

# How to burn subtitles into a video {#burn-subtitles-into-video}

Burned-in (hardcoded) subtitles are drawn into the picture, so they show on any player and can't be turned off. Tero does this with FFmpeg.

## Steps {#steps}

1. Open the subtitle and the video, and check the subtitles one last time.
2. Choose **File › Export › Video with hardcoded subtitles...**.
3. Choose the container **Format** (for example MP4).
4. On **Subtitles**, choose the **Font**, **Size**, **Color** and, if you want a background behind the text, **Box** and its color.
5. On **Video** and **Audio**, choose the resolution and codecs. On **Others** you can cut, crop, rotate or deinterlace.
6. Click **Generate** and choose where to save the new video.

![Generate video: font, size, colour and box of the burned-in subtitles.](../images/g_hardsub.png)

## Tips {#tips}

- FFmpeg must be set in Settings › Tools.
- Encoding can take a long time for long or high-resolution videos.
- To check the look first, use **Media › Web Preview...**, which plays the video with your subtitles in your browser.

# How to add subtitle tracks to a video {#add-subtitle-tracks-to-video}

Subtitle tracks (soft subtitles) travel inside the video file, and the viewer turns them on and off in the player. Tero copies the video and the audio as they are, so it takes seconds and the picture is not touched.

## Steps {#steps}

1. Open the subtitle and the video.
2. Choose **File › Export › Video with subtitle tracks...**. The list shows the subtitle tracks the video already has, and the subtitle open in Tero (and the translation, in translation mode).
3. To add other files, click **Add file...**. Any format Tero opens can be added, and also Blu-ray (`.sup`) and VobSub (`.idx` + `.sub`) images. A name like `movie.spa.forced.srt` fills in the language and the forced flag.
4. Select each track and set its **Language**, its **Title** (for example *SDH* or *Signs*), and whether it is the **Default track** or **Forced**. Uncheck the tracks you don't want in the new video.
5. In **Save as**, choose Matroska (`.mkv`), MP4 or MOV, click **Save...** and choose the name of the new video.

## Tips {#tips}

- Matroska keeps the ASS styles, the fonts attached to the video and the image subtitles. MP4 and MOV only hold text (`mov_text`): styles are lost and image tracks are unchecked.
- A forced track is shown even when the viewer turns subtitles off. Use it for signs and for dialogue in another language.
- The video offset (**Media › Video offset...**) is applied to the subtitle open in Tero, so its times match the video.
- FFmpeg must be set in Settings › Tools.

# How to check subtitles against Netflix guidelines {#check-netflix-guidelines}

Tero includes the timed-text rules of Netflix, Amazon, Disney, the BBC and others. Pick the right profile and Tero flags every line that breaks a rule, fixes the common problems and gives you a final report.

## Steps {#steps}

1. Choose **Edit › Settings... › Conventions** and pick the **Profile** that matches your client and language, for example a Netflix profile.
2. In **Settings › General**, make sure **Show errors in list** is on. Icons under the entry numbers now flag broken rules.
3. Run **Tools › Fix subtitles...** (<kbd>Ctrl+Shift+F</kbd>). Review the proposed changes, untick the ones you don't want and click **Apply**.
4. Run **Tools › Spell check...** (<kbd>F7</kbd>).
5. Run **Tools › Quality check...** (<kbd>F8</kbd>) as a final report: it lists every remaining problem without changing anything. Double-click a row to go to the entry.

![Choose the convention profile in Settings › Conventions.](../images/set_conventions.png)

![Fix subtitles: checks on the left, proposed changes on the right.](../images/dlg_fixsubtitles.png)

![Quality check: the final report.](../images/dlg_qualitycheck.png)

## Shot changes {#shot-changes}

Netflix asks subtitles to start and end a few frames away from a cut. Detect the cuts with **Media › Shot changes...**, then use the *Snap* options in Fix subtitles ([chapter 8](#shot-changes)).

# How to snap subtitles to shot changes {#snap-to-shot-changes}

Professional guidelines ask subtitles to start and end a couple of frames away from a cut, so a line doesn't flash on just before or after the picture changes. Tero finds the cuts in the video and moves the nearby entry edges onto them for you.

## Before you start {#before-you-start}

- Open the subtitle and its video.
- Choose the convention profile of your client in **Edit › Settings... › Conventions**. The profile decides how close to a cut counts as "near" (*Shot change snap / threshold*) and how many frames to keep from the cut (*Snap in cues after SC*, *Snap out cues before SC*).

## Find the cuts {#find-the-cuts}

1. Choose **Media › Shot changes...**.
2. Leave **App to detect** on **Tero (built-in)** and click **Detect**. The times of the cuts appear in the list. If a cut is missing or a camera move was taken for a cut, change the **Detection sensitivity**: with the built-in detector the list updates at once.
3. Click **Apply**. The cuts appear as vertical lines on the timeline, and Tero remembers them the next time you open this video.

![A cut on the timeline: entry 2 ends just before it and entry 3 starts just after it.](../images/g_sc_timeline.png)

## Snap all the entries at once {#snap-all-the-entries-at-once}

1. Run **Tools › Fix subtitles...** (<kbd>Ctrl+Shift+F</kbd>).
2. Tick **Snap times to shot changes**. Untick the checks you don't want to run now, because Fix subtitles applies everything that is ticked.
3. Read the list on the right. *Snap In Cue to shot change* moves a start onto the cut, *Snap Out Cue to shot change* moves an end to a few frames before it, and *Snap In Cue away from shot change* pushes a start that is close to a cut, but not close enough to snap, to a safe distance from it.
4. Click **Apply**.

![Fix subtitles with Snap times to shot changes: the starts move onto the cut and the ends to two frames before it.](../images/g_fix_snap.png)

## Fix one entry by hand {#fix-one-entry-by-hand}

Drag the edge of an entry on the timeline: it snaps to a nearby cut by itself. Hold Ctrl while you drag to place it freely. From the timeline's right-click menu you can also jump to the previous or next shot change, insert one at the cursor or delete one that is wrong.

## Tips {#tips}

- **Chaining entries** in Fix subtitles closes small gaps between entries so they don't blink on and off.
- Everything can be undone with <kbd>Ctrl+Z</kbd>.
- [Chapter 8](#shot-changes) explains the shot change tools in detail, including importing cuts from an EDL or XML.

# How to convert many subtitle files at once {#batch-convert-subtitles}

Batch convert turns a whole folder of subtitles into another format in one go, for example a season of SRT files into WebVTT for a web player.

## Steps {#steps}

1. Choose **Tools › Batch convert...** (<kbd>Ctrl+M</kbd>). You can also start it from the Welcome screen.
2. Click **Scan...** and choose the folder with the files. Tero adds every subtitle file it recognises in that folder (not in its subfolders). Use **Add...** to pick single files instead.
3. Remove what you don't want: select the rows and click **Remove**. **Select all** and **Invert** help with long lists.
4. Under **Output**, choose the **Folder** for the new files, the **Format** and the **Encoding**. UTF-8 is the right choice for almost every modern player.
5. Click **Apply**. A tick in the **Status** column marks each file that was converted.

![Five SRT files converted to WebVTT: each one has a tick in the Status column.](../images/g_batch.png)

## Good to know {#good-to-know}

- The new files keep their names and get the extension of the new format, for example *episode\_01.srt* becomes *episode\_01.vtt*.
- Use an empty folder for the output. If the folder already has files, Tero asks before going on, and files with the same name are replaced.
- The original files are never changed.
- To change the frame rate too, set **Input FPS** (the rate the files were made for) and **Target FPS**. As in [How to convert 23.976 to 25 FPS](#convert-fps), the frame numbers are kept, so 23.976 to 25 makes every time about 4% shorter. Leave both boxes equal to keep the times as they are.

# How to create subtitles from a transcript {#subtitles-from-transcript}

If you already have the text (a script, a transcript or a translation without times), you don't need to type it again or time it line by line. Tero splits the text into entries and then finds the time of each entry in the audio.

## Before you start {#before-you-start}

- Save the text as a plain text file (`.txt`).
- Open the video with **Media › Open media...**. Synchronizing needs the audio, and Audio to text needs Whisper and a model (see [How to generate subtitles with Whisper](#generate-subtitles-whisper)).

## Turn the text into entries {#turn-the-text-into-entries}

1. Choose **File › Import › Plain text...** and open the file.
2. In **Create one entry for each**, choose **Line** if the text already has one subtitle per line, **Paragraph** for one entry per block of text, or **Sentence** to let Tero split it following the line length and reading speed rules of your convention profile.
3. Tick **Replace the current entries** to start from an empty list, or leave it off to add the entries to the ones you have.
4. Leave **Synchronize with the audio after importing** ticked and check the **Preview**.
5. Click **Import**.

![Import plain text: one entry per sentence, synchronized with the audio after importing.](../images/g_importtext.png)

## Give them their times {#give-them-their-times}

When the entries are imported, the **Audio to text** window opens with **Synchronize the current texts (only timings)** already ticked.

1. Choose the **Language** of the audio and a **Model**.
2. Click **Generate**. Whisper listens to the audio and writes down each word with its time. Tero matches those words with the words of your entries, and each entry takes the times of its own words. Your text is not changed.
3. The status bar says how many entries were synchronized and how many words were found in the audio.

![Audio to text with Synchronize the current texts: only the times change, the text stays yours.](../images/g_synctext.png)

## Check the result {#check-the-result}

- Play the video and check the lines Whisper could not hear well, for example over music or when people talk at the same time.
- Run **Tools › Fix subtitles...** to fix short durations and gaps, and snap the entries to the cuts (see [How to snap subtitles to shot changes](#snap-to-shot-changes)).
- You can synchronize any list of entries this way, not only imported text: open **Media › Audio to text...** and tick **Synchronize the current texts (only timings)**.

# How to fix overlapping and too-fast subtitles {#fix-overlapping-fast-subtitles}

Two problems come up in almost every file: entries that overlap the next one, and entries that stay on screen too briefly for the amount of text (too many characters per second, or CPS). Tero marks both and fixes most of them in one pass.

## Find the problems {#find-the-problems}

Turn on **Show errors in list** in **Edit › Settings... › General**. Icons under the entry number mark each rule an entry breaks, and the times of overlapping entries turn red. Rest the mouse on the icons to read the problems.

![Entry 5 starts before entry 4 ends: its icons say the duration is too short, it has too many CPS, it overlaps the previous entry and a line is too long.](../images/g_errors.png)

The rules (maximum CPS, minimum duration, minimum gap and so on) come from the convention profile chosen in **Settings › Conventions**.

## Fix the overlaps {#fix-the-overlaps}

1. Run **Tools › Fix subtitles...** (<kbd>Ctrl+Shift+F</kbd>).
2. Keep **Fix overlapping display times** ticked. Tero moves the start of the later entry to just after the end of the previous one, leaving the minimum gap of your profile. If that would leave the entry with no time on screen, it ends the previous entry earlier instead.
3. **Fix durations too short** extends an entry to the minimum duration when there is room before the next one. If the next one is in the way, the end goes up to it (with the minimum gap) and the start moves back as far as the previous entry lets it.
4. Untick the checks you don't want. For example, **Remove text for hearing impaired** deletes sound descriptions such as *\[DOOR CREAKS\]*.
5. Click **Apply**.

![Fix subtitles moves the start of entry 5 to just after entry 4, and breaks its long line.](../images/g_fix_overlap.png)

## Slow down fast entries {#slow-down-fast-entries}

Fix subtitles does not lengthen an entry just because it has too many CPS, so give fast entries more time in one of these ways:

- **Edit › Timings › Automatic duration...** (<kbd>Ctrl+Shift+R</kbd>) works out a duration from the text: so many milliseconds per character, per word and per line. Choose **New duration is greater than original** in **Apply if** so it only lengthens entries, choose the **Scope** and click **Apply**.
- **Edit › Timings › Extend length › Extend final time to next** stretches the selected entries up to the next one.
- If there is no room to lengthen an entry, shorten its text, or join it with the next entry.

![Automatic duration, set to lengthen entries only.](../images/g_autodur.png)

A longer entry can now overlap the next one, so run **Fix subtitles** once more, then **Tools › Quality check...** (<kbd>F8</kbd>) for a final report.

# How to identify speakers automatically {#identify-speakers}

When Tero transcribes a video, it can also work out who is speaking and write *Speaker 1*, *Speaker 2* and so on in the Actor of each entry. That is a good start for dialogue lists, dubbing scripts and subtitles that name each speaker.

## Before you start {#before-you-start}

- Speaker identification needs the **Faster-Whisper** engine; Whisper.cpp cannot do it. Install it with **Help › Setup wizard...** or set its path in **Settings › Tools**.
- Open the video.

## Steps {#steps}

1. Choose **Media › Audio to text...**.
2. Set **Engine** to **Faster-Whisper** and choose the **Language** and **Model**.
3. Choose **Load subtitles after transcription** (or **Smart segmentation**). The option is not available when entries are added while transcribing, or when only the timings are synchronized.
4. Tick **Identify the speakers in Actor** and enter the number of speakers if you know it. Leave 0 to let Tero find out.
5. Click **Generate**.

![Audio to text with Faster-Whisper and two speakers.](../images/g_speakers.png)

## See and rename the speakers {#see-and-rename-the-speakers}

1. Turn on **View › Columns › Style/Actor** to see the speaker of each entry in the list.
2. To give a speaker a real name, select their entries (Ctrl+click), type the name in the **Actor** box on the left of the editor toolbar and press Enter. The name goes to every selected entry and is added to the list of the box.
3. Click the person button beside the box to edit the list of actors.

![The Style/Actor column shows who speaks in each entry. The Actor box is at the bottom left.](../images/g_actors.png)

## Good to know {#good-to-know}

- Speaker identification is a first draft: check it, especially when people talk over each other.
- To keep the speakers, save in a format that stores the actor, such as Advanced SubStation Alpha (`.ass`). SubRip (`.srt`) has no place for it.

# How to spell check subtitles {#spell-check-subtitles}

Tero checks spelling with Hunspell dictionaries and can also make many fixed replacements in one go, which is handy for names and the typical mistakes of a translator or an OCR.

## Choose the language {#choose-the-language}

Click the language in the status bar (bottom right) and pick the dictionary. Tero includes dictionaries for English, Spanish, Portuguese, Italian and other languages. To add one, copy its Hunspell `.aff` and `.dic` files into the `Dictionaries` folder.

## Fix one word while you edit {#fix-one-word-while-you-edit}

Right-click a word in the text box. If it is misspelled, the suggestions appear at the top of the menu: click one to replace the word. **Web reference...** (<kbd>F4</kbd>) looks the word up on the website set in Settings › General.

![Right-click a misspelled word to see the suggestions.](../images/g_spell_menu.png)

## Check the whole file {#check-the-whole-file}

1. Choose **Tools › Spell check...** (<kbd>F7</kbd>). If you are in Translator mode, choose the **Source**: the text or the translation.
2. Tero stops at each unknown word and shows it in **Not found** with its **Suggestions**.
3. Click **Change** or **Change all** to use the selected suggestion, **Skip** or **Skip all** to leave the word, or **Add** to accept it for the rest of the session (useful for names).

![Spell check.](../images/dlg_spellcheck.png)

## Fix the same mistakes everywhere {#fix-the-same-mistakes-everywhere}

1. Choose **Find › Multiple replace...** (<kbd>Ctrl+Alt+M</kbd>).
2. Type a word in **Find**, its replacement in **Replace with** and click **+**. Repeat for every pair. Tick **Regular expression** for patterns, for example `\s{2,}` to turn double spaces into one.
3. Click **Apply**. Tero makes every replacement in all the entries.

![Multiple replace: a list of words and patterns to replace in one go.](../images/g_multireplace.png)

## Tips {#tips}

- Plain replacements in Multiple replace ignore upper and lower case. The list is cleared when you close the window.
- For a single replacement with more control (whole word, case, scope, text or translation), use **Find › Replace...** (<kbd>Ctrl+R</kbd>).
- Everything can be undone with <kbd>Ctrl+Z</kbd>.

# How to check Dolby Vision metadata against your video {#dolby-vision-metadata}

When a graded film is re-edited, its Dolby Vision metadata (the `DolbyLabsMDF` XML file) must follow the new cut, or the colour of a shot will change a few frames too early or too late. Tero shows the shots of the XML over the video, finds cuts that are out of place and fixes them frame by frame.

## Steps {#steps}

1. Open the XML with **File › Load subtitle...**. Each shot becomes an entry (*Shot 1*, *Shot 2*...), and the frame rate is taken from the XML.
2. Open the new video (for example the ProRes of the new cut) with **Media › Open media...**.
3. Detect the cuts of the video with **Media › Shot changes...**, **Detect** and **Apply** (see [How to snap subtitles to shot changes](#snap-to-shot-changes)).
4. Open **Media › Dolby Vision metadata...**. Set **Search up to (frames)** and click **Check**.
5. Tero lists each cut of the XML that is a few frames away from a cut of the video, with the difference in frames, plus cuts with no shot change nearby and shot changes with no cut. Double-click a line to go to that frame and compare.
6. Select a line and click **Move the cut to the shot change** to fix it, or delete or insert frames where the edit changed.
7. Save with **File › Save subtitle** (<kbd>Ctrl+S</kbd>). The file stays a Dolby Vision XML, and only the timing changes.

![The Dolby Vision metadata window: a cut of the XML one frame away from the cut of the video.](../images/dlg_dolbyvision.png)

## Good to know {#good-to-know}

- If the video doesn't start at the first shot, type the timecode of its first frame in the window and click **Set**.
- The list may show warnings such as short gaps or CPS, because the shots are not subtitles. You can ignore them.
- [Chapter 12](#more-tools) describes every option of the window.

# How to recover your work after a crash {#recover-after-crash}

Tero saves a copy of your subtitles every few minutes. If it closes unexpectedly, or you close a file without saving, you can get your work back from those copies.

## Restore a backup {#restore-a-backup}

1. Open Tero and choose **File › Restore backup...**.
2. The list shows each copy with its **Date / Time** and the **File name** of the subtitle. Select the newest copy of your file.
3. Click **Restore**. The entries load into the list.
4. Choose **File › Save subtitle as...** and save it under its name and format, because the copy is stored in Tero's own format.

![Restore backup lists the automatic copies, newest first.](../images/g_restore.png)

## How often Tero saves {#how-often-tero-saves}

- By default every 5 minutes, while the list has entries. Change it in **Edit › Settings... › General › Auto-backup every (minutes)**; 0 turns it off.
- The copies hold the subtitle text and times, not the Translation column, so save your translation often with **File › Save translation** (<kbd>Ctrl+Shift+S</kbd>).
- They are kept in the `Backup` folder next to the Tero program on Windows and Linux, and in `~/tero/Backup` on macOS. You can delete old copies from there.

## Report the crash {#report-the-crash}

Tero writes the details of a crash to `TeroSubtitler-crash.log`, in your temporary folder (`%TEMP%` on Windows, `/tmp` on Linux) or in `~/Library/Logs` on macOS. Attach that file, and say what you were doing, when you report the problem on [GitHub Issues](https://github.com/URUWorks/TeroSubtitler/issues).
