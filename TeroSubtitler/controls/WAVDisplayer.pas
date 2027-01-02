{*
 *  URUWorks Waveform Displayer Control
 *
 *  Copyright (C) 2021-2026 URUWorks, uruworks@gmail.com.
 *
 *  Based on the great work of:
 * -----------------------------------------------------------------------------
 *  VisualSubSync
 * -----------------------------------------------------------------------------
 *  Copyright (C) 2003 Christophe Paris
 * -----------------------------------------------------------------------------
 *  This Program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2, or (at your option)
 *  any later version.
 *
 *  This Program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with GNU Make; see the file COPYING.  If not, write to
 *  the Free Software Foundation, 675 Mass Ave, Cambridge, MA 02139, USA.
 *  http://www.gnu.org/copyleft/gpl.html
 * -----------------------------------------------------------------------------
 *}

unit WAVDisplayer;

{$mode ObjFPC}{$H+}
{.$IFNDEF WINDOWS}
  {$DEFINE USEBGRABITMAP}
{.$ENDIF}

interface

uses
  Classes, Types, SysUtils, Controls, Graphics, Math, LazarusPackageIntf,
  LResources, ExtCtrls, UWSystem.TimeUtils,
  WAVDisplayer.WaveFile, WAVDisplayer.ScrollBar, WAVDisplayer.Spectrogram,
  UWSubtitleAPI, UWSubtitleAPI.Tags
  {$IFDEF USEBGRABITMAP}
  , BGRABitmap, BGRABitmapTypes
  {$ELSE}
  , laz.VTGraphics
  {$ENDIF};

type

  TThumbnails = array of TBitmap;

  PPeak = ^TPeak;
  TPeak = record
    Max : SmallInt;
    Min : Smallint;
  end;

  TPeakCreationEventType = (pcetStart, pcetProgress, pcetStop);
  TPeakCreationEvent     = procedure (Sender: TObject; const EventType: TPeakCreationEventType; const Param: Integer) of object;

  TMinBlankInfoPart = (mbipStart, mbipStop, mbipInvalid);
  TMinBlankInfo = class(TObject)
  private
    Range : PUWSubtitleItem;
    Part  : TMinBlankInfoPart;
  public
    constructor Create;
    function Exists : Boolean;
    function SetInfo(NewRange : PUWSubtitleItem; NewPart : TMinBlankInfoPart) : Boolean;
    function GetStart(MinBlankTime : Integer) : Integer;
    function GetStop(MinBlankTime : Integer) : Integer;
    function GetSnappingPoint(MinBlankTime : Integer) : Integer;
  end;

  PZoneRange = ^TZoneRange;
  TZoneRange = record
    Start,
    Stop     : Integer;
    RmsSum   : Double;
    RmsCount : Integer;
  end;
  TZonesList = array of PZoneRange;

  TCustomColors = record
    Waveform,
    Background,
    GridLine,
    Text,
    Cursor,
    PlayCursor,
    Item,
    ItemSelected,
    SceneChange: {$IFDEF USEBGRABITMAP}TBGRAPixel{$ELSE}TColor{$ENDIF};
  end;

  TCustomDrawSubtitleEvent   = procedure(Sender: TObject; ACanvas: TCanvas; const Index: Integer; const SubtitleItem: TUWSubtitleItem; const Rect: TRect) of object;
  TSubtitleItemChangedEvent  = procedure(Sender: TObject; const Index: Integer; const OldInitialTime, OldFinalTime: Integer; const NeedSort: Boolean) of object;
  TSelectedSubtitleItemEvent = procedure(Sender: TObject; const Index: Integer; const SubtitleItem: TUWSubtitleItem; const IsDynamic: Boolean) of object;
  TTimeLineClickEvent        = procedure(Sender: TObject; const Time: Integer) of object;
  TSubtitleItemIndexEvent    = procedure(Sender: TObject; const Index: Integer) of object;
  // the mouse is over the line of a scene change (AIndex >= 0) or left it
  // (AIndex = -1). X is the x of the line, in the control
  TSceneChangeHoverEvent     = procedure(Sender: TObject; const AIndex, ATimeMS, X: Integer) of object;

  // entries moved together (several selected entries dragged at once)
  TMovedSubtitleItem = record
    Index          : Integer; // index after sorting the list
    OldInitialTime : Integer;
    OldFinalTime   : Integer;
    // a not selected entry that gave way to the group (Alt/Option + drag):
    // only in the undo, it's not selected afterwards
    Neighbour      : Boolean;
  end;
  TMovedSubtitleItems = array of TMovedSubtitleItem;
  TSubtitleItemsMovedEvent = procedure(Sender: TObject; const Items: TMovedSubtitleItems) of object;

  TGroupDragItem = record
    Item        : PUWSubtitleItem;
    InitialTime : Integer;
    FinalTime   : Integer;
  end;

  // Alt/Option + drag of a group: a not selected entry next to a selected
  // one gets shorter to give way to it (APrev: it's before it, its end moves)
  TGroupNeighbour = record
    Item   : PUWSubtitleItem;
    SelIT  : Integer; // the times of the selected entry at the start
    SelFT  : Integer;
    OldIT  : Integer;
    OldFT  : Integer;
    IsPrev : Boolean;
  end;
  //TSubtitleItemDblClickEvent = procedure(Sender: TObject; const SubtitleItem: TUWSubtitleItem) of object;

  TUpdateViewFlag  = (uvfCursor, uvfSelection, uvfSubtitle, uvfPosition, uvfPageSize, uvfPlayCursor);
  TUpdateViewFlags = set of TUpdateViewFlag;

  TDynamicEditMode = (demNone, demInitial, demFinal, demWhole);

  TUWWaveformDisplayer = class(TCustomControl)
  private
    FPeakTab         : array of TPeak;
    FPeakTabSize     : Cardinal;
    FSamplesPerPeak  : Cardinal;
    FPeakDataLoaded  : Boolean;
    FSavePeakToFile  : Boolean;
    FWaveFormat      : TWaveFormatEx;

    FSilentZones     : TZonesList;

    // spectrogram of the audio (see WAVDisplayer.Spectrogram), drawn under
    // the wave when FShowSpectrogram
    FSpectrogram        : TSpectrogramData;
    FSpecTop            : Integer; // value shown with the brightest color
    FShowSpectrogram    : Boolean;
    FSpectrogramMissing : String;  // text when there's no spectrogram for the audio
    {$IFDEF USEBGRABITMAP}
    FSpecPalette        : array[0..255] of TBGRAPixel;
    {$ENDIF}

    FSubtitles       : TUWSubtitles;

    FBackBuffer,
    FBackBufferWAVE,
    FBackBufferItems : {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF};

    FFileName        : String;
    FFPS             : Double;
    FFPSTimeMode     : Boolean;
    FSMPTE           : Boolean;
    FTimecodeMode    : TTimecodeMode;

    FLengthMS      : Integer;
    FMediaLengthMS : Integer; // real media/audio length, FLengthMS can be longer to reach the last subtitle
    FVideoLengthMS : Integer; // length of the video in the player, can be longer than its audio/wave
    FPositionMS    : Integer;
    FPageSizeMS    : Integer;

    FStepMs  : Integer;
    FStepLog : Integer;

    FOffsetMs : Integer;

    FVerticalScaling : Integer; // 1..800%
    FTimeLineHeight  : Byte;

    FDynamicEditMode   : TDynamicEditMode;
    FDynamicSelSub     : PUWSubtitleItem;
    FDynamicSelOldSub  : PUWSubtitleItem;
    FDynamicEditTimeMs : Integer;

    FSelectedSubtitle  : PUWSubtitleItem;
    FDynamicSelection  : TUWSubtitleItem;
    FDynamicSelValueMs : Integer;
    FNeedToSortList    : Boolean;
    FPendingUpdate     : TUpdateViewFlags; // to draw in the next Paint

    // multiple selection: the entries selected in the list (sorted pointers,
    // only compared, never dereferenced) and the group being dragged
    FMultiSel          : array of PtrUInt;
    FGroupDrag         : Boolean;
    FGroup             : array of TGroupDragItem;
    FGroupNb           : array of TGroupNeighbour;
    FGroupGiveWay      : Boolean;
    FGroupMinIT        : Integer;
    FGroupMaxFT        : Integer;

    FDrawThumbnails    : Boolean;
    FThumbnails        : TThumbnails;
    FThumbTimes        : TIntegerDynArray; // shot change time of each thumbnail
    FDefaultThumbnail  : TBitmap;
    FStretchThumbnails : Boolean;
    {$IFDEF USEBGRABITMAP}
    // thumbnails already converted and resampled to the drawn size
    FThumbCache        : array of TBGRABitmap;
    FDefaultThumbCache : TBGRABitmap;
    // rendered texts (time line labels, subtitle texts), see DrawCachedText
    FTextCache         : TStringList;
    FTextCachePixels   : Int64;
    {$ENDIF}

    FGAP               : Integer; // Minimum blank between subtitle in ms
    FDrawGAP           : Boolean;
    FSubtitlesPercent  : Integer;   // height of the entries row, % of the area below the thumbnails
    FSplitDragging     : Boolean;   // dragging the line between the entries and the wave
    FSnappingEnabled   : Boolean;

    FMinBlankInfo1,
    FMinBlankInfo2 : TMinBlankInfo;

    FMinSelTime  : Integer;
    FMaxSelTime  : Integer;

    FPrevSubIdx : Integer;
    FNextSubIdx : Integer;
    // the neighbour Alt/Option + drag of an edge can move, and its times
    // before the drag (for the undo)
    FNeighbourSub   : PUWSubtitleItem;
    FNeighbourOldIT : Integer;
    FNeighbourOldFT : Integer;
    // Alt/Option + drag of a whole entry: the end of the previous entry and
    // the start of the next one before the drag. They give way to the moved
    // entry and come back when it moves away
    FPrevOldFT : Integer;
    FNextOldIT : Integer;

    FSceneChangeList    : TIntegerDynArray;
    FSceneChangeEnabled : Boolean;
    FOnSceneChangeListChange : TNotifyEvent;
    FOnSceneChangeHover      : TSceneChangeHoverEvent;
    FHoverSceneChange        : Integer; // index of the scene change under the mouse, or -1
    // the thumbnails that arrive are redrawn together, at most every 150 ms:
    // a redraw for each one (the whole timeline) froze the app while a long
    // list of shot changes was applied with the thumbnails shown
    FThumbRedrawTimer        : TTimer;

    FMouseIsDown                 : Boolean;
    FEnableMouseAntiOverlapping  : Boolean;

    FCursorMS        : Integer;
    FPlayCursorMS    : Integer;
    FCenterPlay      : Boolean;

    FOldInitialTime : Integer;
    FOldFinalTime   : Integer;
    FOldMouseDownX  : Integer;
    FDblClickOnTimeLine : Boolean; // the double click was on the time ruler

    FScrollBar : TUWScrollBar;

    // scrolls the view while dragging an entry/edge/selection outside it
    FAutoScrollTimer : TTimer;
    FLastMoveX       : Integer;
    FLastMoveY       : Integer;
    FLastMoveShift   : TShiftState;
    FMouseDownPixelX : Integer;
    FDragMoved       : Boolean;
    FAutoScrollBlocked : Boolean; // the dragged entry/edge reached another entry

    FTS : TTextStyle;
    FEmptyText : String;

    FMsToPixelRatio: Double; // caché

    FOnPeakCreation               : TPeakCreationEvent;
    FOnCustomDrawSubtitleItem     : TCustomDrawSubtitleEvent;
    FOnItemChangedEvent           : TSubtitleItemChangedEvent;
    FOnCursorChange               : TNotifyEvent;
    FOnPlayCursorChange           : TNotifyEvent;
    FOnSelectionChange            : TNotifyEvent;
    FOnViewChange                 : TNotifyEvent;
    FOnSelectedSubtitleItem       : TSelectedSubtitleItemEvent;
    FOnSelectedSubtitleItemChange : TNotifyEvent;
    FOnTimeLineClickEvent         : TTimeLineClickEvent;
    FOnDynamicEditTime            : TTimeLineClickEvent;
    FOnDynamicEditEnd             : TNotifyEvent;
    FKeepView                     : Boolean;
    FOnSubtitleItemToggle         : TSubtitleItemIndexEvent;
    FOnSubtitleItemsMoved         : TSubtitleItemsMovedEvent;
    FOnSubtitleItemsEdgeChanged   : TSubtitleItemsMovedEvent;
    FOnSubtitleItemRangeSelect    : TSubtitleItemIndexEvent;
    FSelIdxHint                   : Integer; // index of FSelectedSubtitle last time
    //FOnSubtitleItemStartDblClick  : TSubtitleItemDblClickEvent;
    //FOnSubtitleItemStopDblClick   : TSubtitleItemDblClickEvent;

    function PixelToTime(const Pixel: Integer): Integer;
    function TimeToPixel(const Time: Integer): Integer;
    function GetCorrectTimePos(const PosMs: Integer): Integer;
    function GetCanvasHeight: Integer;
    function GetSubCanvasHeight: Integer;
    function GetSubCanvasY: Integer;
    function GetWAVECanvasY: Integer;
    function GetWAVECanvasHeight: Integer;
    function GetThumbCanvasHeight: Integer;
    function IsOnSplitLine(const Y: Integer): Boolean;
    procedure SetSubtitlesPercent(const AValue: Integer);

    function IsTimeLineClicked(const XY: Integer): Boolean;

    function FindSnappingPoint(const PosMs: Integer): Integer;
    function FindCorrectedSnappingPoint(const PosMs: Integer): Integer;
    function SetMinBlankOnIdx(const Idx: Integer): Boolean;
    function SetMinBlankAt(const TimeMs: Integer): Boolean;

    procedure SetSelectedSubtitleItem(const Value: PUWSubtitleItem; const UpdateDisplay: Boolean; const UpdatePosition: Boolean);
    function IsMultiSelected(const Item: PUWSubtitleItem): Boolean;
    function SubtitleAtPos(const X, Y: Integer): PUWSubtitleItem;
    procedure PrepareGroupDrag(const ALimits: Boolean; const AGiveWay: Boolean = False);
    procedure MoveGroup(const ADelta: Integer);
    function CheckSubtitleItemForDynamicSelection(constref Subtitle: TUWSubtitleItem; const CursorPosMS, SubtitleSelWindow, X, Y: Integer): Boolean;
    procedure SetLengthMS(const LenghtMS: Integer);
    procedure ApplyLengthMS(const NewLengthMS: Integer);
    function GetSubtitlesEndMS: Integer;
    procedure UpdateLengthMS;
    procedure SetVideoLengthMS(const AValue: Integer);
    procedure SetPositionMS(NewPosition: Integer);
    procedure OnScrollBarChange(Sender: TObject);
    procedure OnAutoScrollTimer(Sender: TObject);
    procedure OnThumbRedrawTimer(Sender: TObject);
    function SceneChangeAtX(const X: Integer): Integer;
    procedure SetHoverSceneChange(const AIndex: Integer);
    procedure CheckAutoScroll;
    procedure StopAutoScroll;
    procedure ValidateSelection;
    function GetPositionMS: Integer;
    procedure UpdateView(const UpdateViewFlags: TUpdateViewFlags; const DoRepaint: Boolean = True);
    procedure ZoomSubtitle(const Subtitle: TUWSubtitleItem); overload;
    procedure ZoomSubtitle(const Start, Stop: Integer); overload;
    procedure SetEmptyText(const AText: String);
    procedure SetOffset(const Value: Integer);

    // peak
    procedure ClearPeakData;
    procedure CreatePeakTab(WAVFile: TUWWAVEFile);
    function NormalizePeakTab(NormFactor: Double): Boolean;
    // draw
    procedure DrawAlphaRect(const ABitmap:{$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const x1, x2 : Integer; const y1, y2 : Integer; const AColor: {$IFDEF USEBGRABITMAP}TBGRAPixel{$ELSE}TColor{$ENDIF});
    procedure DrawAlphaRectByTimes(const ABitmap:{$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const t1, t2 : Integer; const y1, y2 : Integer; const AColor: {$IFDEF USEBGRABITMAP}TBGRAPixel{$ELSE}TColor{$ENDIF});
    procedure DrawWave(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF});
    {$IFDEF USEBGRABITMAP}
    procedure PrepareSpectrogramPalette;
    procedure DrawSpectrogram(const ABitmap: TBGRABitmap);
    {$ENDIF}
    procedure SetShowSpectrogram(const AValue: Boolean);
    procedure SetSpectrogramMissing(const AText: String);
    procedure DrawTimeLine(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF});
    procedure DrawItemsCanvas(const ACompleteDraw: Boolean = False);
    function GetItemBorderColor(const AStart: Boolean): {$IFDEF USEBGRABITMAP}TBGRAPixel{$ELSE}TColor{$ENDIF};
    procedure DrawSubtitleItem(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const ATop, ABottom: Integer);
    procedure DrawThumbnails(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const ATop, ABottom: Integer);
    procedure DrawSelection(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF});
    procedure DrawMultiSelection(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF});
    procedure DrawCursor(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF});
    procedure DrawPlayCursor(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF});
    procedure DrawGridLines(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF});
    procedure DrawSceneChange(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const ATop, ABottom: Integer; const AAlpha: Byte = 255; const AFromMS: Integer = -1; const AToMS: Integer = -1);
    procedure DrawMinimumBlank(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const ATop, ABottom: Integer);
    procedure PutThumbnail(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const R: TRect; const AIndex: Integer; const AVisibleWidth: Integer = -1);
    procedure DoSceneChangeListChange;
    procedure DefaultThumbnailChange(Sender: TObject);
    procedure ClearThumbCache(const AOnlyDefault: Boolean = False);
    {$IFDEF USEBGRABITMAP}
    function GetThumbBGRA(const AIndex, AWidth, AHeight: Integer): TBGRABitmap;
    procedure ClearTextCache;
    procedure DrawCachedText(const ABitmap: TBGRABitmap; const AIsRect: Boolean; const R: TRect; const X, Y: Integer; const S: String; const ATS: TTextStyle);
    {$ENDIF}
    // a size in pixels at 96 dpi, in pixels of the screen (see the .inc)
    function UIScale(const AValue: Integer): Integer;
    procedure DoTextOut(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const X, Y: Integer; const S: String);
    procedure DoTextRect(const ABitmap: {$IFDEF USEBGRABITMAP}TBGRABitmap{$ELSE}TBitmap{$ENDIF}; const R: TRect; const X, Y: Integer; const S: String; const ATS: TTextStyle);
    procedure CalculateTimeDivisionStepMs;
    procedure GetFrameRulerStep(out AStepFrames, ASubFrames: Integer);
    function RulerFrameToMs(const AFrame: Int64): Integer;
    function RulerFirstFrame(const AStepFrames: Integer): Int64;
    function GetFramePixels: Double;
    function GetMinorGridColor: {$IFDEF USEBGRABITMAP}TBGRAPixel{$ELSE}TColor{$ENDIF};
  protected
    procedure Paint; override;
    procedure DoOnResize; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseLeave; override;
    procedure Click; override;
    procedure DblClick; override;
    function DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean; override;
  public
    CustomColors: TCustomColors;
    //
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function IsPeakDataLoaded: Boolean;
    // the spectrogram of the loaded audio exists (a .peak made by an older
    // version, or from a wav that was deleted, has none)
    function IsSpectrogramLoaded: Boolean;
    // APeakFileName: where the .peak (and its .spectrogram) of a wave file is
    // read and saved; empty, next to the wave file
    function LoadWaveFromFile(const FileName: String; const APeakFileName: String = ''): Boolean;
    procedure GenerateDummyPeakTab(const LengthMS: Cardinal);
    procedure Close;
    function IsOnlySelection: Boolean;
    function SelectionIsEmpty: Boolean;
    procedure ClearSelection;
    function IsTimeLineEnabled: Boolean;
    function IsTimeInView(const ATimeMS: Integer): Boolean;
    function GetPlayCursorMS: Integer;
    procedure SetPlayCursorMS(NewPosMS: Integer; const ABothCursor: Boolean = False);
    procedure SetCursorMS(NewPosMS: Integer; const AUpdate: Boolean = False);
    procedure ZoomAll;
    procedure ZoomIn;
    procedure ZoomOut;
    procedure ZoomSelection;
    procedure SetSelectionAndPos(const Start, Stop: Integer);
    procedure VZoomRestore(const AInvalidate: Boolean = False);
    procedure VZoomMore(const AInvalidate: Boolean = False);
    procedure VZoomLess(const AInvalidate: Boolean = False);
    procedure SelectSubtitle(const Index: Integer; const UpdateDisplay: Boolean; const UpdatePosition: Boolean);
    // the entries selected in the list, drawn selected too (2 or more)
    procedure SetMultiSelection(const AItems: array of PUWSubtitleItem);
    function GetSubtitleIdxAtCursorPos: Integer;
    procedure DoUpdate(const Complete: Boolean = True);
    procedure DoUpdateSubtitles;
    // scenechange
    procedure SetSceneChangeEnabled(const AValue: Boolean);
    procedure LoadSceneChangeFile(const AFileName: String; const ASMPTE: Boolean = False);
    procedure SaveSceneChangeFile(const AFileName: String);
    procedure SetSceneChangeList(const SceneChangeList: TIntegerDynArray);
    procedure ClearSceneChange;
    function GetSceneChangeCount: Integer;
    function GetSceneChangeList: TIntegerDynArray;
    function GetSceneChangeAt(const Index: Integer): Integer;
    function GetNextSceneChangeIndex(const ATimeMS: Integer; const ABackward: Boolean = False): Integer;
    function GetNextSceneChange(const ATimeMS: Integer): Integer;
    function GetPreviousSceneChange(const ATimeMS: Integer): Integer;
    function FindSceneChangeIndexAt(const ATimeMS: Integer): Integer;
    function SceneChangeInFrame(const ATimeMS: Integer): Boolean;
    function ContainsSceneChange(const AStart, AStop: Integer): Boolean;
    // how many shot changes DeleteSceneChange would delete
    function CountSceneChanges(const AStart, AStop: Integer): Integer;
    function DeleteSceneChange(const AInitialTimeMS, AFinalTimeMS: Integer): TIntegerDynArray;
    procedure InsertSceneChange(const Src: TIntegerDynArray); overload;
    procedure InsertSceneChange(const ATimeInMS: Integer); overload;
    procedure SetSceneChangeTimeMode(const ASMPTE: Boolean);
    // thumbnails (one for each scene change)
    procedure SetThumbnails(const ATimes: TIntegerDynArray; const ABitmaps: TThumbnails);
    procedure ThumbnailChanged(const AIndex: Integer);
    function ThumbnailsVisible: Boolean;
    // silent/zonelist
    procedure ClearZoneList(var AZoneList: TZonesList);
    function DetectZoneList(var AZoneList: TZonesList; const AFindSilent: Boolean = True; const Threshold: Integer = 100; const WinSizeMS: Integer = 100): Boolean;
    function DetectSilentZone(const Threshold: Integer = 100; const WinSizeMS: Integer = 100): Boolean;
    // properties
    property Selection: TUWSubtitleItem read FDynamicSelection;
    property SelectedItem: PUWSubtitleItem read FSelectedSubtitle;
    property IsMouseDown: Boolean read FMouseIsDown;
    // True while the clicked entry is part of a multiple selection, which
    // must be kept (to drag all of them)
    property KeepMultiSelection: Boolean read FGroupDrag;
    property SubTextStyle: TTextStyle read FTS write FTS;
    property Thumbnails: TThumbnails read FThumbnails;
    property DefaultThumbnail: TBitmap read FDefaultThumbnail;
    property SMPTE: Boolean read FSMPTE write FSMPTE;
    property TimecodeMode: TTimecodeMode read FTimecodeMode write FTimecodeMode;
  published
    property Subtitles                     : TUWSubtitles                 read FSubtitles                    write FSubtitles;
    property MinimumBlank                  : Integer                      read FGAP                          write FGAP;
    property EmptyText                     : String                       read FEmptyText                    write SetEmptyText;
    property FileName                      : String                       read FFileName;
    property FPS                           : Double                       read FFPS                          write FFPS;
    property FPSTimeMode                   : Boolean                      read FFPSTimeMode                  write FFPSTimeMode;
    property CursorPosMS                   : Integer                      read FCursorMS;
    property OffsetMs                      : Integer                      read FOffsetMs                     write SetOffset;
    property VideoLengthMS                 : Integer                      read FVideoLengthMS                write SetVideoLengthMS;
    property CenterPlayCursor              : Boolean                      read FCenterPlay                   write FCenterPlay;
    property SceneChangeEnabled            : Boolean                      read FSceneChangeEnabled           write SetSceneChangeEnabled;
    property DrawGAP                       : Boolean                      read FDrawGAP                      write FDrawGAP;
    property SubtitlesPercent              : Integer                      read FSubtitlesPercent             write SetSubtitlesPercent;
    property DrawThumbnail                 : Boolean                      read FDrawThumbnails               write FDrawThumbnails;
    property SilentZones                   : TZonesList                   read FSilentZones;
    property SavePeakToFile                : Boolean                      read FSavePeakToFile               write FSavePeakToFile;
    property StretchThumbnails             : Boolean                      read FStretchThumbnails            write FStretchThumbnails;
    // the spectrogram of the audio under the wave (the wave is drawn translucent)
    property ShowSpectrogram               : Boolean                      read FShowSpectrogram              write SetShowSpectrogram;
    property SpectrogramMissingText        : String                       read FSpectrogramMissing           write SetSpectrogramMissing;
    property OnCustomDrawSubtitleItem      : TCustomDrawSubtitleEvent     read FOnCustomDrawSubtitleItem     write FOnCustomDrawSubtitleItem;
    property OnCursorChange                : TNotifyEvent                 read FOnCursorChange               write FOnCursorChange;
    property OnPlayCursorChange            : TNotifyEvent                 read FOnPlayCursorChange           write FOnPlayCursorChange;
    property OnSelectionChange             : TNotifyEvent                 read FOnSelectionChange            write FOnSelectionChange;
    property OnViewChange                  : TNotifyEvent                 read FOnViewChange                 write FOnViewChange;
    property OnSelectedSubtitleItem        : TSelectedSubtitleItemEvent   read FOnSelectedSubtitleItem       write FOnSelectedSubtitleItem;
    property OnSelectedSubtitleItemChange  : TNotifyEvent                 read FOnSelectedSubtitleItemChange write FOnSelectedSubtitleItemChange;
    property OnSelectedSubtitleItemChanged : TSubtitleItemChangedEvent    read FOnItemChangedEvent           write FOnItemChangedEvent;
    property OnTimeLineClick               : TTimeLineClickEvent          read FOnTimeLineClickEvent         write FOnTimeLineClickEvent;
    // while resizing an entry: the time of the edge being moved (not when the whole entry is moved)
    property OnDynamicEditTime             : TTimeLineClickEvent          read FOnDynamicEditTime            write FOnDynamicEditTime;
    // the drag of an edge of an entry ended (mouse up)
    property OnDynamicEditEnd              : TNotifyEvent                 read FOnDynamicEditEnd             write FOnDynamicEditEnd;
    // the play cursor moves without scrolling the view (the frame preview
    // of a drag and the return to where the video was)
    property KeepView                      : Boolean                      read FKeepView                     write FKeepView;
    property OnPeakCreation                : TPeakCreationEvent           read FOnPeakCreation               write FOnPeakCreation;
    // Ctrl+click (Cmd+click on macOS) on an entry: add it to or remove it from the selection
    property OnSubtitleItemToggle          : TSubtitleItemIndexEvent      read FOnSubtitleItemToggle         write FOnSubtitleItemToggle;
    // several selected entries were dragged together (the list is already sorted)
    property OnSubtitleItemsMoved          : TSubtitleItemsMovedEvent     read FOnSubtitleItemsMoved         write FOnSubtitleItemsMoved;
    // Alt/Option + drag of an edge moved the neighbour too: the entry [0] and
    // the neighbour [1], with their times before the drag (one undo step)
    property OnSubtitleItemsEdgeChanged    : TSubtitleItemsMovedEvent     read FOnSubtitleItemsEdgeChanged   write FOnSubtitleItemsEdgeChanged;
    // Shift+click on another entry: select the entries from the selected one to it
    property OnSubtitleItemRangeSelect     : TSubtitleItemIndexEvent      read FOnSubtitleItemRangeSelect    write FOnSubtitleItemRangeSelect;
    property OnSceneChangeListChange       : TNotifyEvent                 read FOnSceneChangeListChange      write FOnSceneChangeListChange;
    property OnSceneChangeHover            : TSceneChangeHoverEvent       read FOnSceneChangeHover           write FOnSceneChangeHover;
    //property OnSubtitleItemStartDblClick   : TSubtitleItemDblClickEvent   read FOnSubtitleItemStartDblClick  write FOnSubtitleItemStartDblClick;
    //property OnSubtitleItemStopDblClick    : TSubtitleItemDblClickEvent   read FOnSubtitleItemStopDblClick   write FOnSubtitleItemStopDblClick;

    property Align;
    property Anchors;
    property BorderSpacing;
    property Constraints;
    property Enabled;
    property PopupMenu;
    property ShowHint;
    property TabStop;
    property TabOrder;
    property Visible;
    property OnClick; // only if not wav is loaded
    property OnContextPopup;
    property OnKeyDown;
  end;

procedure Register;

// -----------------------------------------------------------------------------

implementation

uses
  UWSystem.SysUtils, Forms, LazUTF8;

const
  DefaultPageSizeMS = 15000;
  MinFramePixels = 5; // min. pixels per frame to draw a line for every frame
  // key to add/remove entries to/from the selection with a click
  MultiSelectKey = {$IFDEF DARWIN}ssMeta{$ELSE}ssCtrl{$ENDIF};
  // shot change lines seen through the entries (0..255)
  SceneChangeOverItemsAlpha = 110;

// -----------------------------------------------------------------------------

{ Helpers }

// -----------------------------------------------------------------------------

constructor TMinBlankInfo.Create;
begin
  inherited;
  Range := NIL;
end;

// -----------------------------------------------------------------------------

function TMinBlankInfo.Exists : Boolean;
begin
  Result := Assigned(Range);
end;

// -----------------------------------------------------------------------------

function TMinBlankInfo.SetInfo(NewRange : PUWSubtitleItem; NewPart : TMinBlankInfoPart) : Boolean;
begin
  Result := False;
  if (Range <> NewRange) then
  begin
    Range := NewRange;
    Result := True; // Changed
  end;
  if (Part <> NewPart) then
  begin
    Part := NewPart;
    Result := True; // Changed
  end;
end;

// -----------------------------------------------------------------------------

function TMinBlankInfo.GetStart(MinBlankTime : Integer): Integer;
begin
  if (Part = mbipStart) then
    Result := Range^.InitialTime - MinBlankTime
  else
    Result := Range^.FinalTime;
end;

// -----------------------------------------------------------------------------

function TMinBlankInfo.GetStop(MinBlankTime : Integer) : Integer;
begin
  if (Part = mbipStart) then
    Result := Range^.InitialTime
  else
    Result := Range^.FinalTime + MinBlankTime;
end;

// -----------------------------------------------------------------------------

function TMinBlankInfo.GetSnappingPoint(MinBlankTime : Integer) : Integer;
begin
  if (Part = mbipStart) then
    Result := GetStart(MinBlankTime)
  else
    Result := GetStop(MinBlankTime);
end;

// -----------------------------------------------------------------------------

{ TUWWaveformDisplayer }

// -----------------------------------------------------------------------------

constructor TUWWaveformDisplayer.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  AutoSize := False;
  TabStop  := True;

  FLengthMS        := 0;
  FMediaLengthMS   := 0;
  FVideoLengthMS   := 0;
  FPositionMS      := 0;
  FPageSizeMS      := DefaultPageSizeMS;
  FPeakDataLoaded  := False;
  FSavePeakToFile  := True;
  FVerticalScaling := 85;
  FTimeLineHeight  := 16;

  FDynamicEditMode   := demNone;
  FDynamicSelSub     := NIL;
  FDynamicSelOldSub  := NIL;
  FDynamicEditTimeMs := 0;

  FSceneChangeEnabled := False;

  FSnappingEnabled := True;
  FDrawGAP         := False;
  FSubtitlesPercent := 50;
  FSplitDragging   := False;
  FGAP             := 30;
  FMinBlankInfo1   := TMinBlankInfo.Create;
  FMinBlankInfo2   := TMinBlankInfo.Create;

  FDrawThumbnails   := False;
  FThumbnails       := NIL;
  FThumbTimes       := NIL;
  FDefaultThumbnail := TBitmap.Create;
  FDefaultThumbnail.OnChange := @DefaultThumbnailChange;
  StretchThumbnails := False;

  ClearSpectrogram(FSpectrogram);
  FSpecTop            := 255;
  FShowSpectrogram    := False;
  FSpectrogramMissing := '';
  {$IFDEF USEBGRABITMAP}
  PrepareSpectrogramPalette;
  {$ENDIF}
  {$IFDEF USEBGRABITMAP}
  FThumbCache        := NIL;
  FDefaultThumbCache := NIL;
  FTextCache         := TStringList.Create;
  FTextCache.Sorted        := True;
  FTextCache.CaseSensitive := True;
  FTextCache.OwnsObjects   := True;
  FTextCachePixels   := 0;
  {$ENDIF}

  FDynamicSelection.InitialTime := 0;
  FDynamicSelection.FinalTime   := 0;

  FMouseIsDown                := False;
  FEnableMouseAntiOverlapping := True;

  FNeedToSortList    := False;
  FDynamicSelValueMs := -1;
  FCursorMS          := 0;
  FPlayCursorMS      := 0;
  FCenterPlay        := True;

  FOldInitialTime    := -1;
  FOldFinalTime      := -1;

  FMinSelTime  := -1;
  FMaxSelTime  := -1;

  FPrevSubIdx := -1;
  FNextSubIdx := -1;


  FOffsetMs := 0;

  FScrollBar          := TUWScrollBar.Create(Self);
  FScrollBar.Parent   := Self;
  FScrollBar.Height   := UIScale(7);
  FScrollBar.Align    := alBottom;
  FScrollBar.Min      := 0;
  FScrollBar.Max      := FLengthMs;
  FScrollBar.Position := 0;
  FScrollBar.PageSize := FLengthMs;
  FScrollBar.OnChange := @OnScrollBarChange;

  FAutoScrollTimer          := TTimer.Create(Self);
  FAutoScrollTimer.Enabled  := False;
  FAutoScrollTimer.Interval := 40;
  FAutoScrollTimer.OnTimer  := @OnAutoScrollTimer;

  FHoverSceneChange          := -1;
  FThumbRedrawTimer          := TTimer.Create(Self);
  FThumbRedrawTimer.Enabled  := False;
  FThumbRedrawTimer.Interval := 150;
  FThumbRedrawTimer.OnTimer  := @OnThumbRedrawTimer;
  FLastMoveX       := 0;
  FLastMoveY       := 0;
  FLastMoveShift   := [];
  FMouseDownPixelX := 0;
  FDragMoved       := False;
  FSelIdxHint      := -1;

  FillByte(FTS, SizeOf(FTS), 0);
  FTS.Clipping    := True;
  FTS.SingleLine  := False;
  //FTS.EndEllipsis := True;

  FFPS          := 25;
  FFPSTimeMode  := False;
  FSMPTE        := False;
  FTimecodeMode := tcNDF;
  FEmptyText    := '';

  with CustomColors do
  begin
    Waveform     := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(0, 84, 184);
    Background   := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(10, 10, 10);
    GridLine     := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(45, 45, 45);
    Text         := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(224, 224, 224);
    PlayCursor   := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(255, 255, 255);
    Cursor       := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(230, 230, 0);
    Item         := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(0, 35, 65);
    ItemSelected := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(255, 255, 255);
    SceneChange  := {$IFDEF USEBGRABITMAP}BGRA{$ELSE}RGBToColor{$ENDIF}(200, 100, 40);
  end;

  {$IFDEF USEBGRABITMAP}
  FBackBufferWAVE  := TBGRABitmap.Create(Width, Height, CustomColors.Background);
  FBackBufferWAVE.AntialiasingDrawMode := dmSet;
  FBackBufferWAVE.CanvasBGRA.AntialiasingMode := amOff;
  FBackBuffer:= TBGRABitmap.Create(Width, Height, CustomColors.Background);
  FBackBuffer.AntialiasingDrawMode := dmSet;
  FBackBuffer.CanvasBGRA.AntialiasingMode := amOff;
  FBackBufferItems := TBGRABitmap.Create(Width, Height, CustomColors.Background);
  FBackBufferItems.AntialiasingDrawMode := dmSetExceptTransparent;
  FBackBufferItems.CanvasBGRA.AntialiasingMode := amOff;

  FBackBufferWAVE.CanvasBGRA.Font.Name := 'Tahoma';
  {$ELSE}
  FBackBufferWAVE := TBitmap.Create;
  FBackBufferWAVE.PixelFormat := pf32bit;
  FBackBufferWAVE.SetSize(Width, Height);
  FBackBufferWAVE.Canvas.Brush.Color := CustomColors.Background;
  FBackBufferWAVE.Canvas.FillRect(FBackBufferWAVE.Canvas.ClipRect);

  FBackBuffer := TBitmap.Create;
  FBackBuffer.PixelFormat := pf32bit;
  FBackBuffer.SetSize(Width, Height);
  FBackBuffer.Canvas.Brush.Color := CustomColors.Background;
  FBackBuffer.Canvas.FillRect(FBackBuffer.Canvas.ClipRect);

  FBackBufferItems := TBitmap.Create;
  FBackBufferItems.PixelFormat := pf32bit;
  FBackBufferItems.SetSize(Width, Height);
  FBackBufferItems.Canvas.Brush.Color := CustomColors.Background;
  FBackBufferItems.Canvas.FillRect(FBackBufferItems.Canvas.ClipRect);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

destructor TUWWaveformDisplayer.Destroy;
begin
  FPeakTab          := NIL;
  FDynamicSelSub    := NIL;
  FDynamicSelOldSub := NIL;
  FSubtitles        := NIL;

  ClearZoneList(FSilentZones);

  FAutoScrollTimer.Enabled := False;
  FAutoScrollTimer.OnTimer := NIL;
  FThumbRedrawTimer.Enabled := False;
  FThumbRedrawTimer.OnTimer := NIL;

  ClearThumbCache;
  {$IFDEF USEBGRABITMAP}
  FTextCache.Free;
  {$ENDIF}
  FDefaultThumbnail.Free;
  FBackBufferItems.Free;
  FBackBufferWAVE.Free;
  FBackBuffer.Free;
  FScrollBar.Free;
  FMinBlankInfo1.Free;
  FMinBlankInfo2.Free;

  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TUWWaveformDisplayer.Paint;
var
  Flags : TUpdateViewFlags;
begin
  // the view changed while dragging (see MouseMove)
  if (FPendingUpdate <> []) then
  begin
    Flags := FPendingUpdate;
    FPendingUpdate := [];
    if IsTimeLineEnabled then
      UpdateView(Flags, False);
  end;

  if (FBackBuffer.Width > 0) and (FBackBuffer.Height > 0) then
    {$IFDEF USEBGRABITMAP}
    FBackBuffer.Draw(Canvas, 0, 0)
    {$ELSE}
    Canvas.Draw(0, 0, FBackBuffer)
    {$ENDIF}
  else
  begin
    Canvas.Brush.Color := CustomColors.Background;
    Canvas.FillRect(ClientRect);
  end;
end;

// -----------------------------------------------------------------------------

procedure TUWWaveformDisplayer.DoOnResize;
begin
  UpdateView([uvfPageSize], False);
end;

// -----------------------------------------------------------------------------

function TUWWaveformDisplayer.PixelToTime(const Pixel: Integer): Integer;
begin
  if not IsTimeLineEnabled then
    Result := 0
  else
    Result := Round(Pixel * (FPageSizeMS / Width));
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.TimeToPixel(const Time: Integer): Integer;
begin
  if not IsTimeLineEnabled then
    Result := 0
  else
  begin
    if FFPSTimeMode then // round the absolute time to frames, not the relative one
      Result := Round((GetCorrectTimePos(Time + FPositionMS) - FPositionMS) * FMsToPixelRatio)
    else
      Result := Round(Time * FMsToPixelRatio);
  end;
end;

// -----------------------------------------------------------------------------

function TUWWaveformDisplayer.GetCorrectTimePos(const PosMs: Integer): Integer;
begin
  if FFPSTimeMode then
  begin
    if FSMPTE then
      Result := IncDecFrame(PosMs, FFPS, 0, FSMPTE) //RoundTimeWithFrames(PosMs, NormalizeFPS(FFPS))
    else
      Result := RoundTimeWithFrames(PosMs, FFPS);
  end
  else
    Result := PosMs;
end;

// -----------------------------------------------------------------------------

function TUWWaveformDisplayer.GetCanvasHeight: Integer;
begin
  Result := Height - FScrollBar.Height;
end;

//------------------------------------------------------------------------------

// the thumbnails take the top third (if visible); the rest is shared by the
// entries row and the wave, as the user drags the line between them
function TUWWaveformDisplayer.GetThumbCanvasHeight: Integer;
begin
  if ThumbnailsVisible then
    Result := GetCanvasHeight div 3
  else
    Result := 0;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetSubCanvasHeight: Integer;
begin
  Result := ((GetCanvasHeight - GetThumbCanvasHeight) * FSubtitlesPercent) div 100;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetSubCanvasY: Integer;
begin
  Result := GetThumbCanvasHeight;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetWAVECanvasY: Integer;
begin
  Result := GetSubCanvasY + GetSubCanvasHeight;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetWAVECanvasHeight: Integer;
begin
  Result := GetCanvasHeight - GetWAVECanvasY;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.IsOnSplitLine(const Y: Integer): Boolean;
begin
  Result := Abs(Y - GetWAVECanvasY) <= 3;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetSubtitlesPercent(const AValue: Integer);
var
  v: Integer;
begin
  v := EnsureRange(AValue, 15, 85);
  if v = FSubtitlesPercent then Exit;
  FSubtitlesPercent := v;
  UpdateView([uvfPageSize]);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.IsTimeLineClicked(const XY: Integer): Boolean;
begin
  Result := InRange(XY, GetCanvasHeight - FTimeLineHeight,  GetCanvasHeight);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.FindSnappingPoint(const PosMs: Integer): Integer;
const
  SNAPPING_DISTANCE_PIXEL: Integer = 8;

var
  Candidate,
  SnappingDistanceTime,
  Idx, IdxForward, IdxBackward,
  DistForward, DistBackward: Integer;
begin
  Result    := -1;
  Candidate := -1;

  SnappingDistanceTime := PixelToTime(SNAPPING_DISTANCE_PIXEL);

  if (FGAP > 0) then
  begin
    if (FMinBlankInfo1.Exists) then
    begin
      Candidate := FMinBlankInfo1.GetSnappingPoint(FGAP);
      if Abs(Candidate - PosMs) <= SnappingDistanceTime then
      begin
        Result := Candidate;
        Exit;
      end;
    end;

    if (FMinBlankInfo2.Exists) then
    begin
      Candidate := FMinBlankInfo2.GetSnappingPoint(FGAP);
      if Abs(Candidate - PosMs) <= SnappingDistanceTime then
      begin
        Result := Candidate;
        Exit;
      end;
    end;
  end;

  if FSceneChangeEnabled and (System.Length(FSceneChangeList) > 0) then
  begin
    Idx         := BinarySearch_IntArray(FSceneChangeList, PosMs);
    IdxForward  := Idx;
    IdxBackward := Idx - 1;

    if (FDynamicSelValueMs = -1) then
    begin
      // Choose the closest one
      if (IdxForward < System.Length(FSceneChangeList)) and (IdxBackward >= 0) then
      begin
        DistForward := FSceneChangeList[IdxForward] - PosMs;
        DistBackward := PosMs - FSceneChangeList[IdxBackward];

        if (DistForward < DistBackward) then
          Candidate := FSceneChangeList[IdxForward]
        else
          Candidate := FSceneChangeList[IdxBackward];
      end
      else if (IdxBackward >= 0) then
      begin
        Candidate := FSceneChangeList[IdxBackward];
      end
      else if (IdxForward < System.Length(FSceneChangeList)) then
      begin
        Candidate := FSceneChangeList[IdxForward];
      end;

      if (Candidate <> -1) and (Abs(Candidate - PosMs) <= SnappingDistanceTime) then
        Result := Candidate;
    end
    else
    begin
      // Check forward
      if (IdxForward < System.Length(FSceneChangeList)) and (FDynamicSelValueMs < FSceneChangeList[IdxForward]) then
      begin
        Candidate := FSceneChangeList[IdxForward];
        if Abs(Candidate - PosMs) <= SnappingDistanceTime then
          Exit(Candidate);
      end;

      // Check backward
      if (IdxBackward >= 0) and (FDynamicSelValueMs > FSceneChangeList[IdxBackward]) then
      begin
        Candidate := FSceneChangeList[IdxBackward];
        if Abs(Candidate - PosMs) <= SnappingDistanceTime then
          Exit(Candidate);
      end;
    end;
  end;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.FindCorrectedSnappingPoint(const PosMs: Integer): Integer;
begin
  Result := FindSnappingPoint(PosMs);
  if (Result = -1) or (not FEnableMouseAntiOverlapping) then
    Exit;

  // Do a correction here
  if (FMinSelTime <> -1) and (Result < FMinSelTime) then
    Result := FMinSelTime;

  if (FMaxSelTime <> -1) and (Result > FMaxSelTime) then
    Result := FMaxSelTime;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.SetMinBlankOnIdx(const Idx: Integer): Boolean;
var
  ChangedInStep : Boolean;
begin
  Result := False;

  if (Idx > 0) then
    ChangedInStep := FMinBlankInfo1.SetInfo(FSubtitles.ItemPointer[Idx - 1], mbipStop)
  else
    ChangedInStep := FMinBlankInfo1.SetInfo(nil, mbipInvalid);

  Result := Result or ChangedInStep;

  if (Idx < FSubtitles.Count-1) then
    ChangedInStep := FMinBlankInfo2.SetInfo(FSubtitles.ItemPointer[Idx + 1], mbipStart)
  else
    ChangedInStep := FMinBlankInfo2.SetInfo(NIL, mbipInvalid);

  Result := Result or ChangedInStep;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.SetMinBlankAt(const TimeMs: Integer): Boolean;
var
  idx : Integer;
  ChangedInStep : Boolean;
begin
  Result := False;

  idx := FSubtitles.IndexOf(TimeMs);
  if (idx <> -1) then
  begin
    ChangedInStep := SetMinBlankOnIdx(idx);
    Result := Result or ChangedInStep;
  end
  else
  begin
    idx := FSubtitles.FindInsertPos(TimeMs, -1);
    if (idx > 0) then
      ChangedInStep := FMinBlankInfo1.SetInfo(FSubtitles.ItemPointer[Idx - 1], mbipStop)
    else
      ChangedInStep := FMinBlankInfo1.SetInfo(nil, mbipInvalid);

    Result := Result or ChangedInStep;

    if (idx < FSubtitles.Count) then
      ChangedInStep := FMinBlankInfo2.SetInfo(FSubtitles.ItemPointer[Idx], mbipStart)
    else
      ChangedInStep := FMinBlankInfo2.SetInfo(NIL, mbipInvalid);

    Result := Result or ChangedInStep;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.CalculateTimeDivisionStepMs;
var
  MaxPosStep : Integer;
begin
  // Do some little calculation to try to show "round" time
  // (frames mode uses GetFrameRulerStep, calculated when drawing)
  MaxPosStep := Max(1, Round(Width / (Canvas.TextWidth('0:00:00.000') * 2)));
  FStepMs    := Round(FPageSizeMS / MaxPosStep);
  if FStepMs = 0 then FStepMs := 1;

  FStepLog := Trunc(Power(10, Trunc(Log10(FStepMs))));
  FStepMs  := FStepMs div FStepLog * FStepLog;

  if FPageSizeMS > 0 then
    FMsToPixelRatio := Width / FPageSizeMS
  else
    FMsToPixelRatio := 0;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.GetFrameRulerStep(out AStepFrames, ASubFrames: Integer);
const
  // frame steps, then steps in seconds (multiplied by the nominal fps)
  FrameSteps : array[0..3] of Integer = (1, 2, 5, 10);
  SecSteps   : array[0..12] of Integer = (1, 2, 5, 10, 15, 30, 60, 120, 300, 600, 900, 1800, 3600);
var
  FPSNom, MinPx, i : Integer;
  FramePx : Double;
begin
  if FFPS > 0 then
    FPSNom := Max(1, Round(FFPS))
  else
    FPSNom := 25;

  FramePx := GetFramePixels;
  MinPx := Canvas.TextWidth('00:00:00:00') + 12;

  AStepFrames := 0;
  for i := Low(FrameSteps) to High(FrameSteps) do
    if (FrameSteps[i] < FPSNom) and (FrameSteps[i] * FramePx >= MinPx) then
    begin
      AStepFrames := FrameSteps[i];
      Break;
    end;

  if AStepFrames = 0 then
  begin
    AStepFrames := SecSteps[High(SecSteps)] * FPSNom;
    for i := Low(SecSteps) to High(SecSteps) do
      if (SecSteps[i] * FPSNom * FramePx >= MinPx) then
      begin
        AStepFrames := SecSteps[i] * FPSNom;
        Break;
      end;
  end;

  // subdivision
  if AStepFrames mod 2 = 0 then
    ASubFrames := AStepFrames div 2
  else if AStepFrames mod 5 = 0 then
    ASubFrames := AStepFrames div 5
  else
    ASubFrames := 0;

  if (ASubFrames > 0) and (ASubFrames * FramePx < 4) then
    ASubFrames := 0;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.RulerFrameToMs(const AFrame: Int64): Integer;
begin
  if FFPS > 0 then
    Result := Round(AFrame * 1000.0 / FFPS)
  else
    Result := Round(AFrame * 1000.0 / 25);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetFramePixels: Double;
begin
  Result := FMsToPixelRatio * (RulerFrameToMs(1000) / 1000.0);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.RulerFirstFrame(const AStepFrames: Integer): Int64;
var
  AFPS: Double;
begin
  if FFPS > 0 then AFPS := FFPS else AFPS := 25;
  Result := Trunc(FPositionMS * AFPS / 1000) div AStepFrames * AStepFrames;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetPlayCursorMS: Integer;
begin
  Result := FPlayCursorMS;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetPlayCursorMS(NewPosMS: Integer; const ABothCursor: Boolean = False);
var
  AMiddle, OldPositionMS: Integer;
  OldPixel, NewPixel: Integer;
begin
  Constrain(NewPosMS, 0, FLengthMS);
  if FPlayCursorMS <> NewPosMS then
  begin
    OldPixel := TimeToPixel(FPlayCursorMS - FPositionMS);

    FPlayCursorMS := NewPosMS;
    if ABothCursor then FCursorMS := FPlayCursorMS;
    if Assigned(FOnPlayCursorChange) then FOnPlayCursorChange(Self);

    NewPixel := TimeToPixel(FPlayCursorMS - FPositionMS);
    OldPositionMS := FPositionMS;

    if FKeepView then
      // the view stays: only the play cursor is drawn again (see below)
    else if not FCenterPlay then
    begin
      if not FMouseIsDown and ((NewPosMS < FPositionMS) or (NewPosMS > (FPositionMS + FPageSizeMS))) then
        SetPositionMS(NewPosMS - (FPageSizeMS div 8)); // Keep 1/8 of the previous display
    end
    else
    begin
      AMiddle := FPageSizeMS div 2;
      if not FMouseIsDown and
        ((NewPosMS >= (FPositionMS + AMiddle)) and ((NewPosMS - AMiddle) <= (FLengthMS - FPageSizeMS))) or
        ((NewPosMS < FPositionMS) or (NewPosMS > (FPositionMS + FPageSizeMS))) then
        SetPositionMS(NewPosMS - AMiddle);
    end;

    // The view didn't scroll, redraw only the play cursor. This also covers
    // SetPositionMS with the same position (it doesn't redraw), e.g. a frame
    // step back to the centered position after stepping backwards
    if (FPositionMS = OldPositionMS) and (OldPixel <> NewPixel) then
      UpdateView([uvfPlayCursor]);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetCursorMS(NewPosMS: Integer; const AUpdate: Boolean = False);
begin
  Constrain(NewPosMS, 0, FLengthMS);
  if FCursorMS <> NewPosMS then
  begin
    FCursorMS := NewPosMS;
    if AUpdate then UpdateView([uvfCursor]);
  end;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.IsOnlySelection: Boolean;
begin
  Result := (not SelectionIsEmpty) and (not Assigned(FSelectedSubtitle));
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.SelectionIsEmpty: Boolean;
begin
  Result := (FDynamicSelection.FinalTime = 0);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ClearSelection;
begin
  SetSelectedSubtitleItem(NIL, False, False);
  if Assigned(FOnSelectionChange) then FOnSelectionChange(Self);
  UpdateView([uvfSelection, uvfSubtitle]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetMultiSelection(const AItems: array of PUWSubtitleItem);

  procedure QuickSort(var A: array of PtrUInt; L, R: Integer);
  var
    i, j: Integer;
    p, t: PtrUInt;
  begin
    repeat
      i := L;
      j := R;
      p := A[(L + R) div 2];
      repeat
        while A[i] < p do Inc(i);
        while A[j] > p do Dec(j);
        if i <= j then
        begin
          t := A[i]; A[i] := A[j]; A[j] := t;
          Inc(i);
          Dec(j);
        end;
      until i > j;
      if L < j then QuickSort(A, L, j);
      L := i;
    until i >= R;
  end;

var
  A : array of PtrUInt;
  i : Integer;
  IsChanged : Boolean;
begin
  A := NIL;
  SetLength(A, Length(AItems));
  for i := 0 to High(AItems) do
    A[i] := PtrUInt(AItems[i]);

  if Length(A) > 1 then
    QuickSort(A, 0, High(A));

  // one entry (or none) is the normal selection, nothing to draw
  if (Length(A) < 2) and (Length(FMultiSel) < 2) then
  begin
    FMultiSel := A;
    Exit;
  end;

  IsChanged := Length(A) <> Length(FMultiSel);
  if not IsChanged then
    for i := 0 to High(A) do
      if A[i] <> FMultiSel[i] then
      begin
        IsChanged := True;
        Break;
      end;

  if not IsChanged then Exit;
  FMultiSel := A;

  if IsTimeLineEnabled then
    UpdateView([uvfSelection]);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.IsMultiSelected(const Item: PUWSubtitleItem): Boolean;
var
  lo, hi, mid : Integer;
  P : PtrUInt;
begin
  Result := False;
  if (Item = NIL) or (Length(FMultiSel) < 2) then Exit;

  P  := PtrUInt(Item);
  lo := 0;
  hi := High(FMultiSel);
  while lo <= hi do
  begin
    mid := (lo + hi) div 2;
    if FMultiSel[mid] = P then
      Exit(True)
    else if FMultiSel[mid] < P then
      lo := mid + 1
    else
      hi := mid - 1;
  end;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.SubtitleAtPos(const X, Y: Integer): PUWSubtitleItem;
var
  t : Integer;
  P : PUWSubtitleItem;
begin
  Result := NIL;
  if not Assigned(FSubtitles) or (Y <= GetSubCanvasY) or (Y >= GetSubCanvasY+GetSubCanvasHeight) then Exit;

  t := PixelToTime(X) + FPositionMS;
  P := FSubtitles.FindFirstPointer(t, 0);
  while Assigned(P) do
  begin
    if (t >= P^.InitialTime) and (t <= P^.FinalTime) then Exit(P);
    P := FSubtitles.FindNextPointer;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.PrepareGroupDrag(const ALimits: Boolean; const AGiveWay: Boolean = False);
var
  i, c, First, Last, MinLen : Integer;
  P, N : PUWSubtitleItem;
  HasSelected : Boolean;
  MinDelta, MaxDelta : Integer;

  procedure AddNeighbour(const ANb, ASel: PUWSubtitleItem; const APrev: Boolean);
  begin
    SetLength(FGroupNb, Length(FGroupNb)+1);
    with FGroupNb[High(FGroupNb)] do
    begin
      Item   := ANb;
      SelIT  := ASel^.InitialTime;
      SelFT  := ASel^.FinalTime;
      OldIT  := ANb^.InitialTime;
      OldFT  := ANb^.FinalTime;
      IsPrev := APrev;
    end;
  end;

begin
  // the selected entries that still exist, in the order of the list
  FGroup := NIL;
  FGroupNb := NIL;
  FGroupGiveWay := False;
  // (the neighbour of one entry dragged with Alt/Option: not for a group)
  FPrevSubIdx := -1;
  FNextSubIdx := -1;
  FNeighbourSub := NIL;
  SetLength(FGroup, Length(FMultiSel));
  c := 0;
  First := -1;
  Last  := -1;
  HasSelected := False;
  FGroupMinIT := MaxInt;
  FGroupMaxFT := 0;

  for i := 0 to FSubtitles.Count-1 do
  begin
    P := FSubtitles.ItemPointer[i];
    if IsMultiSelected(P) and (c <= High(FGroup)) then
    begin
      FGroup[c].Item        := P;
      FGroup[c].InitialTime := P^.InitialTime;
      FGroup[c].FinalTime   := P^.FinalTime;
      Inc(c);
      if First = -1 then First := i;
      Last := i;
      if P = FSelectedSubtitle then HasSelected := True;
      FGroupMinIT := Min(FGroupMinIT, P^.InitialTime);
      FGroupMaxFT := Max(FGroupMaxFT, P^.FinalTime);
    end;
  end;
  SetLength(FGroup, c);

  if (c < 2) or not HasSelected then
  begin
    FGroupDrag := False;
    FGroup := NIL;
    Exit;
  end;

  // anti-overlapping: no selected entry can go over a not selected one
  // (the ones between the selected entries too), the group stops at the
  // first one it touches
  if ALimits then
  begin
    // (the end of the timeline is checked in MouseMove with the current
    // FLengthMS, it grows while the group is dragged after the end)
    MinDelta := -FGroupMinIT;
    MaxDelta := MaxInt;

    for i := First to Last do
    begin
      P := FSubtitles.ItemPointer[i];
      if not IsMultiSelected(P) then Continue;

      if (i > 0) and not IsMultiSelected(FSubtitles.ItemPointer[i-1]) then
        MinDelta := Max(MinDelta, FSubtitles[i-1].FinalTime + FGAP - P^.InitialTime);

      if (i < FSubtitles.Count-1) and not IsMultiSelected(FSubtitles.ItemPointer[i+1]) then
        MaxDelta := Min(MaxDelta, FSubtitles[i+1].InitialTime - FGAP - P^.FinalTime);
    end;

    // entries already overlapping: don't jump, only block that direction
    MinDelta := Min(MinDelta, 0);
    MaxDelta := Max(MaxDelta, 0);

    FMinSelTime := FSelectedSubtitle^.InitialTime + MinDelta;
    if MaxDelta = MaxInt then
      FMaxSelTime := MaxInt
    else
      FMaxSelTime := FSelectedSubtitle^.FinalTime + MaxDelta;
  end
  else if AGiveWay then
  begin
    // Alt/Option: as with one entry, the not selected entries next to the
    // group give way, they get shorter (gap included) down to one frame (or
    // one millisecond) and there the group stops. Before, the group went
    // over them (tester list of 31/12). One that already overlapped is left
    // as is
    MinLen := 1;
    if FFPSTimeMode and (FFPS > 0) then
      MinLen := Max(1, FramesToTime(1, FFPS));
    MinDelta := -FGroupMinIT;
    MaxDelta := MaxInt;

    for i := First to Last do
    begin
      P := FSubtitles.ItemPointer[i];
      if not IsMultiSelected(P) then Continue;

      if (i > 0) then
      begin
        N := FSubtitles.ItemPointer[i-1];
        if not IsMultiSelected(N) and (N^.FinalTime <= P^.InitialTime) then
        begin
          MinDelta := Max(MinDelta, Min(0, GetCorrectTimePos(N^.InitialTime) + FGAP + MinLen - P^.InitialTime));
          AddNeighbour(N, P, True);
        end;
      end;

      if (i < FSubtitles.Count-1) then
      begin
        N := FSubtitles.ItemPointer[i+1];
        if not IsMultiSelected(N) and (N^.InitialTime >= P^.FinalTime) then
        begin
          MaxDelta := Min(MaxDelta, Max(0, GetCorrectTimePos(N^.FinalTime) - FGAP - MinLen - P^.FinalTime));
          AddNeighbour(N, P, False);
        end;
      end;
    end;

    FGroupGiveWay := True;
    FMinSelTime := FSelectedSubtitle^.InitialTime + MinDelta;
    if MaxDelta = MaxInt then
      FMaxSelTime := MaxInt
    else
      FMaxSelTime := FSelectedSubtitle^.FinalTime + MaxDelta;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.MoveGroup(const ADelta: Integer);
var
  i : Integer;
begin
  for i := 0 to High(FGroup) do
    if FGroup[i].Item <> FSelectedSubtitle then
    begin
      FGroup[i].Item^.InitialTime := FGroup[i].InitialTime + ADelta;
      FGroup[i].Item^.FinalTime   := FGroup[i].FinalTime + ADelta;
    end;

  // Alt/Option: the neighbours give way, and get back their times (not
  // more) when the group moves away
  for i := 0 to High(FGroupNb) do
    with FGroupNb[i] do
      if IsPrev then
        Item^.FinalTime := Min(OldFT, SelIT + ADelta - FGAP)
      else
        Item^.InitialTime := Max(OldIT, SelFT + ADelta + FGAP);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetSelectedSubtitleItem(const Value: PUWSubtitleItem; const UpdateDisplay: Boolean; const UpdatePosition: Boolean);
begin
  // Make sure to reset selection if Value is nil
  if (Value = NIL) then
  begin
    FDynamicSelection.InitialTime := 0;
    FDynamicSelection.FinalTime   := 0;
  end;

  if (FSelectedSubtitle <> Value) then
  begin
    FSelectedSubtitle := Value;
    if (FSelectedSubtitle <> NIL) then
    begin
      FDynamicSelection.InitialTime := FSelectedSubtitle^.InitialTime;
      FDynamicSelection.FinalTime   := FSelectedSubtitle^.FinalTime;

      SetMinBlankAt(FSelectedSubtitle^.InitialTime);
    end;

    if UpdateDisplay and not UpdatePosition then
      UpdateView([uvfSelection, uvfSubtitle]);

    if Assigned(FOnSelectionChange) then FOnSelectionChange(Self);
  end;

  // (also when it was already selected, e.g. a double click in the list)
  if UpdatePosition and (Value <> NIL) then
  begin
    // the start of the entry at the left edge made it awkward to edit it:
    // center the entry when it fits in the view, otherwise leave 1/8 of
    // the view before its start (like when following the play cursor)
    if (Value^.FinalTime - Value^.InitialTime) <= (FPageSizeMS * 3 div 4) then
      SetPositionMS(((Value^.InitialTime + Value^.FinalTime) div 2) - (FPageSizeMS div 2))
    else
      SetPositionMS(Value^.InitialTime - (FPageSizeMS div 8));
    // SetPositionMS doesn't redraw when the position doesn't change
    if UpdateDisplay then
      UpdateView([uvfSelection, uvfSubtitle]);
  end;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.CheckSubtitleItemForDynamicSelection(constref Subtitle: TUWSubtitleItem;
  const CursorPosMS, SubtitleSelWindow, X, Y: Integer): Boolean;
var
  NewDynamicEditMode : TDynamicEditMode;
  VisualStartX, VisualEndX, Sensitivity: Integer;
begin
  Result             := False;
  NewDynamicEditMode := demNone;
  Sensitivity        := 6; // Sensibilidad visual fija (6px)

  // 1. Obtener coordenadas visuales EXACTAS (incluye el ajuste de frames si está activo)
  VisualStartX := TimeToPixel(Subtitle.InitialTime - FPositionMS);
  VisualEndX   := TimeToPixel(Subtitle.FinalTime - FPositionMS);

  if (Y > GetSubCanvasY) and (Y < GetSubCanvasY+GetSubCanvasHeight) then
  begin
    // 2. Detección basada puramente en PÍXELES
    // Borde Inicial
    if (Abs(X - VisualStartX) <= Sensitivity) then
    begin
      NewDynamicEditMode := demInitial;
      FDynamicEditTimeMs := Subtitle.InitialTime;
    end
    // Borde Final
    else if (Abs(X - VisualEndX) <= Sensitivity) then
    begin
      NewDynamicEditMode := demFinal;
      FDynamicEditTimeMs := Subtitle.FinalTime;
    end
    // Cuerpo del subtítulo (Click central)
    else if (X > VisualStartX + Sensitivity) and (X < VisualEndX - Sensitivity) then
    begin
      NewDynamicEditMode := demWhole;
      FDynamicEditTimeMs := Subtitle.InitialTime;
    end
    // Caso especial: Subtítulos muy pequeños donde no caben los bordes
    else if ((VisualEndX - VisualStartX) <= (Sensitivity * 2)) and
            (X >= VisualStartX) and (X <= VisualEndX) then
    begin
      NewDynamicEditMode := demWhole;
      FDynamicEditTimeMs := Subtitle.InitialTime;
    end;

    // Asignar cursor
    if (NewDynamicEditMode = demWhole) then
      Cursor := crHandPoint
    else if (NewDynamicEditMode = demInitial) or (NewDynamicEditMode = demFinal) then
      Cursor := crHSplit;
  end;

  if (NewDynamicEditMode <> demNone) then
  begin
    Result := True;
    FDynamicEditMode := NewDynamicEditMode;
    FDynamicSelOldSub := FDynamicSelSub;

    if not FSubtitles.IsEqualItemTimes(Subtitle, FDynamicSelection) then
      FDynamicSelSub := @Subtitle
    else if Assigned(FSelectedSubtitle) then
      FDynamicSelSub := FSelectedSubtitle
    else
      FDynamicSelSub := NIL;
  end;

  if (FDynamicSelSub <> FDynamicSelOldSub) then
  begin
    if Assigned(FDynamicSelSub) and (NewDynamicEditMode <> demNone) then
      SetMinBlankAt(FDynamicSelSub^.InitialTime);
    if FDrawGAP then
      UpdateView([uvfSubtitle]);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  UpdateFlags  : TUpdateViewFlags;
  ACursorPosMs : Integer;
  x1, x2, i,
  Dist         : Integer;
  MinNeighbourLength: Integer;
  SubAtPos     : PUWSubtitleItem;
begin
  inherited;

  SetHoverSceneChange(-1);
  FPrevSubIdx := -1;
  FNextSubIdx := -1;
  FNeighbourSub := NIL;
  UpdateFlags  := [];

  // take the keyboard focus, so the keys (arrows...) work in the timeline
  if not Focused and CanFocus then
  try
    SetFocus;
  except
  end;

  if (ssDouble in Shift) then
    FDblClickOnTimeLine := IsTimeLineClicked(Y);

  if (ssDouble in Shift) or (not IsTimeLineEnabled) or (not InRange(X, 0, Width)) then Exit;

  if IsTimeLineClicked(Y) then
  begin
    if Assigned(FOnTimeLineClickEvent) then
      FOnTimeLineClickEvent(Self, PixelToTime(X) + FPositionMS);

    Exit;
  end;

  // the line between the entries and the wave can be dragged to resize them
  if (Button = mbLeft) and IsOnSplitLine(Y) then
  begin
    FSplitDragging := True;
    Cursor         := crVSplit;
    Exit;
  end;

  // right click on an entry not selected: select it, so the actions of the
  // context menu (combine, extend, delete...) work on the entry clicked
  if (Button = mbRight) then
  begin
    SubAtPos := SubtitleAtPos(X, Y);
    if Assigned(SubAtPos) and (SubAtPos <> FSelectedSubtitle) and not IsMultiSelected(SubAtPos) then
    begin
      SetSelectedSubtitleItem(SubAtPos, True, False);
      if Assigned(FOnSelectedSubtitleItem) then
        FOnSelectedSubtitleItem(Self, FSubtitles.IndexOf(FSelectedSubtitle), FSelectedSubtitle^, False);
    end;
    Exit;
  end;

  // Shift+click on another entry: select the entries from the selected one to
  // it, as in the list. Shift+click on an empty place still extends the
  // selected entry (or the selection) to that point
  if (ssLeft in Shift) and (ssShift in Shift) and not (ssCtrl in Shift) and
    not (MultiSelectKey in Shift) and not (ssAlt in Shift) and Assigned(FOnSubtitleItemRangeSelect) then
  begin
    SubAtPos := SubtitleAtPos(X, Y);
    if Assigned(SubAtPos) and (SubAtPos <> FSelectedSubtitle) then
    begin
      FOnSubtitleItemRangeSelect(Self, FSubtitles.IndexOf(SubAtPos));
      Exit;
    end;
  end;

  if (ssLeft in Shift) and not (ssCtrl in Shift) and not (MultiSelectKey in Shift) then
  begin
    FMouseIsDown   := True;
    FOldMouseDownX := PixelToTime(X) + FPositionMS;
    FMouseDownPixelX := X;
    FDragMoved       := False;
    FAutoScrollBlocked := False;

    // Re-adjust mouse cursor position
    if (FDynamicEditMode <> demNone) then
      X := TimeToPixel(FDynamicEditTimeMs - FPositionMS);

    ACursorPosMs := PixelToTime(X) + FPositionMS;

    // Snapping
    if (not (ssCtrl in Shift)) and (FSnappingEnabled) then
    begin
      Dist := FindCorrectedSnappingPoint(ACursorPosMs);
      if (Dist <> -1) then
      begin
        ACursorPosMs := Dist;
      end
    end;

    if (ssShift in Shift) or (FDynamicEditMode <> demNone) then
    begin
      // dragging an entry of a multiple selection moves all of them
      FGroupDrag := (FDynamicEditMode = demWhole) and not (ssShift in Shift) and IsMultiSelected(FDynamicSelSub);

      if Assigned(FDynamicSelSub) and (FDynamicSelSub <> FSelectedSubtitle) then
      begin
        SetSelectedSubtitleItem(FDynamicSelSub, False, False);
        Include(UpdateFlags, uvfSelection);
        if Assigned(FOnSelectedSubtitleItem) then FOnSelectedSubtitleItem(Self, FSubtitles.IndexOf(FSelectedSubtitle), FSelectedSubtitle^, True);
      end;

      // Shift+click extends the selected entry: it must not go over the
      // previous/next entry (Alt allows it, as when dragging the edges)
      if (ssShift in Shift) and (FDynamicEditMode = demNone) and Assigned(FSelectedSubtitle) and
        FEnableMouseAntiOverlapping and not (ssAlt in Shift) then
      begin
        i  := FSubtitles.IndexOf(FSelectedSubtitle);
        x1 := 0;
        x2 := MaxInt;
        if (i > 0) then
          x1 := FSubtitles[i-1].FinalTime + FGAP;
        if (i >= 0) and (i < FSubtitles.Count-1) then
          x2 := FSubtitles[i+1].InitialTime - FGAP;
        // (entries already overlapping: only the side that is free)
        x1 := Min(x1, FSelectedSubtitle^.InitialTime);
        x2 := Max(x2, FSelectedSubtitle^.FinalTime);
        Constrain(ACursorPosMs, x1, x2);
      end;

      // Selection modification using shift key
      if (ACursorPosMs >FDynamicSelection.InitialTime + ((FDynamicSelection.FinalTime - FDynamicSelection.InitialTime) div 2)) then
      begin
        // We are close to the end of the selection
        if SelectionIsEmpty then
        begin
          if (ACursorPosMs > FCursorMs) then
          begin
            FDynamicSelection.FinalTime   := ACursorPosMs;
            FDynamicSelection.InitialTime := FCursorMs;
          end
          else
          begin
            FDynamicSelection.FinalTime   := FCursorMs;
            FDynamicSelection.InitialTime := ACursorPosMs;
          end;
        end
        else
          FDynamicSelection.FinalTime := ACursorPosMs;

        FDynamicSelValueMs := FDynamicSelection.InitialTime;
      end
      else
      begin
        // We are close to the start of the selection
        FDynamicSelection.InitialTime := ACursorPosMs;
        FDynamicSelValueMs            := FDynamicSelection.FinalTime;
      end;

      if Assigned(FSelectedSubtitle) then
      begin
        //FNeedToSortList := True;
        FOldInitialTime := FSelectedSubtitle^.InitialTime;
        FOldFinalTime   := FSelectedSubtitle^.FinalTime;

        if (FDynamicEditMode <> demWhole) then
        begin
          FSelectedSubtitle^.InitialTime := FDynamicSelection.InitialTime;
          FSelectedSubtitle^.FinalTime   := FDynamicSelection.FinalTime;
        end;
        Include(UpdateFlags, uvfSubtitle);
        if Assigned(FOnSelectedSubtitleItemChange) and (FDynamicEditMode = demNone) then FOnSelectedSubtitleItemChange(Self);
      end;
      if Assigned(FOnSelectionChange) then FOnSelectionChange(Self);
      Include(UpdateFlags, uvfSelection);
    end
    else
    begin
      if (FDynamicSelection.InitialTime <> FDynamicSelection.FinalTime) then Include(UpdateFlags, uvfSelection); // clear selection
      FDynamicSelValueMs := ACursorPosMs;
      SetSelectedSubtitleItem(NIL, False, False);
    end;

    if FEnableMouseAntiOverlapping then
    begin
      // Clip mouse left/right position to avoid overlapp on previous/next subtitle
      MinNeighbourLength := 1;
      if FFPSTimeMode and (FFPS > 0) then
        MinNeighbourLength := Max(1, FramesToTime(1, FFPS));
      x1 := 0;
      x2 := Width;
      FMinSelTime := -1;
      FMaxSelTime := -1;

      i := FSubtitles.FindInsertPos(ACursorPosMs, -1);
      if (i >= 0) then
      begin
        if Assigned(FSelectedSubtitle) then
        begin
          if (FDynamicEditMode = demWhole) and (ssAlt in Shift) and not FGroupDrag then
          begin
            // Alt/Option + drag of the whole entry: the neighbours give way,
            // they get shorter (gap included) down to one frame (or one
            // millisecond) and there the entry stops. It never covers an
            // entry. A neighbour that already overlapped it is left as is
            i := FSubtitles.IndexOf(FSelectedSubtitle);
            FMinSelTime := 0;
            FMaxSelTime := MaxInt;
            if (i > 0) and (FSubtitles[i-1].FinalTime <= FSelectedSubtitle^.InitialTime) then
            begin
              FPrevSubIdx := i-1;
              FPrevOldFT  := FSubtitles[FPrevSubIdx].FinalTime;
              FMinSelTime := Min(FSelectedSubtitle^.InitialTime,
                GetCorrectTimePos(FSubtitles[FPrevSubIdx].InitialTime) + FGAP + MinNeighbourLength);
            end;
            if (i >= 0) and (i < FSubtitles.Count-1) and (FSubtitles[i+1].InitialTime >= FSelectedSubtitle^.FinalTime) then
            begin
              FNextSubIdx := i+1;
              FNextOldIT  := FSubtitles[FNextSubIdx].InitialTime;
              FMaxSelTime := Max(FSelectedSubtitle^.FinalTime,
                GetCorrectTimePos(FSubtitles[FNextSubIdx].FinalTime) - FGAP - MinNeighbourLength);
            end;
          end
          else if (FDynamicEditMode = demWhole) and not (ssAlt in Shift) then
          begin
            i := FSubtitles.IndexOf(FSelectedSubtitle);
            if (i > 0) then
              FMinSelTime := FSubtitles[i-1].FinalTime + FGAP
            else
              FMinSelTime := 0;

            // the last entry: no limit here, the timeline grows while it is
            // dragged after the end (MouseMove keeps it inside FLengthMS,
            // updated on every scroll). FLengthMS of the mouse down was an
            // invisible wall when the view scrolled and the timeline grew
            if (i < FSubtitles.Count-1) then
              FMaxSelTime := FSubtitles[i+1].InitialTime - FGAP
            else
              FMaxSelTime := MaxInt;
          end
          else
          begin
            if (ACursorPosMs = FSelectedSubtitle^.InitialTime) then
            begin
              if (i > 0) then
              begin
                if not (ssAlt in Shift) then
                  FMinSelTime := FSubtitles[i-1].FinalTime + FGAP
                else
                begin
                  FPrevSubIdx := i-1;
                  // Leave one frame (or one millisecond) for the neighbour.
                  FMinSelTime := GetCorrectTimePos(FSubtitles[FPrevSubIdx].InitialTime) + FGAP + MinNeighbourLength;
                  if FMinSelTime > FSelectedSubtitle^.InitialTime then
                  begin
                    FMinSelTime := FSelectedSubtitle^.InitialTime;
                    FPrevSubIdx := -1;
                  end;
                end;
                x1 := TimeToPixel(FMinSelTime - FPositionMs);
              end;
              FMaxSelTime := FSelectedSubtitle^.FinalTime - FGAP;
              x2 := TimeToPixel(FMaxSelTime - FPositionMs);
            end
            else
            begin
              // TODO : better change stop when ovelapping on next sub ???
              FMinSelTime := FSelectedSubtitle^.InitialTime + FGAP;
              x1 := TimeToPixel(FMinSelTime - FPositionMs);
              if(i < FSubtitles.Count) then
              begin
                if not (ssAlt in Shift) then
                  FMaxSelTime := FSubtitles[i].InitialTime - FGAP
                else
                begin
                  FNextSubIdx := i;
                  FMaxSelTime := GetCorrectTimePos(FSubtitles[FNextSubIdx].FinalTime) - FGAP - MinNeighbourLength;
                  if FMaxSelTime < FSelectedSubtitle^.FinalTime then
                  begin
                    FMaxSelTime := FSelectedSubtitle^.FinalTime;
                    FNextSubIdx := -1;
                  end;
                end;
                x2 := TimeToPixel(FMaxSelTime - FPositionMs);
              end;
            end;
          end;
        end
        else
        begin
          // a selection (not an entry): free, it can go over the entries (to
          // play or zoom a part, delete shot changes...). It was limited to
          // the gap where it started (and free if it started inside an entry),
          // an invisible wall; "Add entry" keeps the new entry in the gap
        end;
      end;
    end;
    // the neighbour that Alt/Option + drag can push, as it is now
    FNeighbourSub := NIL;
    if FPrevSubIdx <> -1 then
      FNeighbourSub := FSubtitles.ItemPointer[FPrevSubIdx]
    else if FNextSubIdx <> -1 then
      FNeighbourSub := FSubtitles.ItemPointer[FNextSubIdx];
    if Assigned(FNeighbourSub) then
    begin
      FNeighbourOldIT := FNeighbourSub^.InitialTime;
      FNeighbourOldFT := FNeighbourSub^.FinalTime;
    end;

    if FGroupDrag then
      PrepareGroupDrag(FEnableMouseAntiOverlapping and not (ssAlt in Shift),
        FEnableMouseAntiOverlapping and (ssAlt in Shift));

    Constrain(x1, 0, Width);
    Constrain(x2, 0, Width);
    if (FCursorMS <> ACursorPosMs) and (FDynamicEditMode = demNone) then
    begin
      FCursorMS := ACursorPosMs;
      if Assigned(FOnCursorChange) then FOnCursorChange(Self);
    end;

    UpdateView(UpdateFlags);
  end
  else if (ssLeft in Shift) and ((ssCtrl in Shift) or (MultiSelectKey in Shift)) then
  begin
    // Ctrl+click (Cmd+click on macOS) on an entry: add/remove it to/from the selection
    if (MultiSelectKey in Shift) and Assigned(FOnSubtitleItemToggle) then
    begin
      SubAtPos := SubtitleAtPos(X, Y);
      if Assigned(SubAtPos) then
      begin
        FOnSubtitleItemToggle(Self, FSubtitles.IndexOf(SubAtPos));
        Exit;
      end;
    end;

    FDynamicSelection.InitialTime := 0;
    FDynamicSelection.FinalTime   := 0;
    FCursorMs := PixelToTime(X) + FPositionMS;
    UpdateView([uvfCursor]);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  ACursorPosMs      : Integer;
  SubtitleUnder     : PUWSubtitleItem;
  SubtitleSelWindow : Integer;
  UpdateFlags       : TUpdateViewFlags;
  SubLen,
  NewIT, NewFT      : Integer;
  EndSnapPos        : Integer;
  SnapPos           : Integer;
  GroupDelta        : Integer;
  SelX1, SelX2      : Integer;
  SelMode           : TDynamicEditMode;
begin
  inherited;

  if (ssDouble in Shift) or (not IsTimeLineEnabled) then Exit;

  // the shot change under the mouse (shows its frame, see OnSceneChangeHover)
  if FMouseIsDown or FSplitDragging or IsOnSplitLine(Y) then
    SetHoverSceneChange(-1)
  else
    SetHoverSceneChange(SceneChangeAtX(X));

  if FSplitDragging then
  begin
    if (GetCanvasHeight - GetThumbCanvasHeight) > 0 then
      SetSubtitlesPercent(Round((Y - GetThumbCanvasHeight) * 100 / (GetCanvasHeight - GetThumbCanvasHeight)));
    Exit;
  end
  else if not FMouseIsDown and IsOnSplitLine(Y) then
  begin
    Cursor := crVSplit;
    Exit;
  end;

  UpdateFlags := [];

  if (FMouseIsDown) then
  begin
    if (ssLeft in Shift) then
    begin
      // (the auto scroll repeats this move with the same mouse position)
      FLastMoveX     := X;
      FLastMoveY     := Y;
      FLastMoveShift := Shift;
      if Abs(X - FMouseDownPixelX) > 3 then FDragMoved := True;
      CheckAutoScroll;

      Constrain(X, 0, Width);
      ACursorPosMS := PixelToTime(X) + FPositionMS;

      // Make sure to clip selection
      if(FMinSelTime <> -1) then
        Constrain(ACursorPosMS, FMinSelTime, MaxInt);

      if(FMaxSelTime <> -1) then
        Constrain(ACursorPosMS, 0, FMaxSelTime);

      // Snapping
      if (not (ssCtrl in Shift)) and (FSnappingEnabled) then
      begin
        SnapPos := FindCorrectedSnappingPoint(ACursorPosMS);
        if (SnapPos <> -1) then
          ACursorPosMS := SnapPos;
      end;

      if (FDynamicSelValueMs <> -1) and (FDynamicSelValueMs <> ACursorPosMS) then
      begin
        // Update selection
        if FDynamicEditMode <> demWhole then
        begin  //Move cursors
          ACursorPosMS := GetCorrectTimePos(ACursorPosMS);
          if (ACursorPosMS > FDynamicSelValueMs) then
          begin
            FDynamicSelection.InitialTime := FDynamicSelValueMs;
            FDynamicSelection.FinalTime   := ACursorPosMS;

            if (FNextSubIdx <> -1) then
            begin
              // Move the adjacent edge as soon as the gap would shrink.
              NewIT := ACursorPosMS + FGAP;
              if NewIT > FSubtitles[FNextSubIdx].InitialTime then
                FSubtitles.ItemPointer[FNextSubIdx]^.InitialTime := NewIT;
            end;
          end
          else
          begin
            FDynamicSelection.InitialTime := ACursorPosMS;
            FDynamicSelection.FinalTime   := FDynamicSelValueMs;

            if (FPrevSubIdx <> -1) then
            begin
              NewFT := ACursorPosMS - FGAP;
              if NewFT < FSubtitles[FPrevSubIdx].FinalTime then
                FSubtitles.ItemPointer[FPrevSubIdx]^.FinalTime := NewFT;
            end;
          end;
        end //Move cursors
        else if (FDynamicEditMode = demWhole) and Assigned(FSelectedSubtitle) then
        begin //Drag selection
          SubLen := Range(FOldFinalTime - FOldInitialTime, 0, FOldFinalTime);
          NewIT  := FOldInitialTime + ((PixelToTime(X) + FPositionMS) - FOldMouseDownX);
          NewIT := GetCorrectTimePos(NewIT);
          NewFT  := NewIT + SubLen;

          // Snapping of the moved entry: its start or its end, the closest
          if (not (ssCtrl in Shift)) and (FSnappingEnabled) then
          begin
            SnapPos := FindSnappingPoint(NewIT);
            EndSnapPos := FindSnappingPoint(NewFT);
            if (EndSnapPos <> -1) and ((SnapPos = -1) or (Abs(EndSnapPos - NewFT) < Abs(SnapPos - NewIT))) then
              NewIT := EndSnapPos - SubLen
            else if (SnapPos <> -1) then
              NewIT := SnapPos;
            NewFT := NewIT + SubLen;
          end;

          if (FPrevSubIdx <> -1) or (FNextSubIdx <> -1) then
          begin
            // Alt/Option: up to where the neighbours can give way
            if (FNextSubIdx <> -1) and (NewFT > FMaxSelTime) then
            begin
              NewFT := FMaxSelTime;
              NewIT := NewFT-SubLen;
            end
            else if (FPrevSubIdx <> -1) and (NewIT < FMinSelTime) then
            begin
              NewIT := FMinSelTime;
              NewFT := NewIT+SubLen;
            end;
          end
          else if FGroupDrag and FGroupGiveWay then
          begin
            // Alt/Option with a group: up to where the neighbours can give way
            if NewFT > FMaxSelTime then
            begin
              NewFT := FMaxSelTime;
              NewIT := NewFT-SubLen;
            end
            else if NewIT < FMinSelTime then
            begin
              NewIT := FMinSelTime;
              NewFT := NewIT+SubLen;
            end;
          end
          else if FEnableMouseAntiOverlapping and not (ssAlt in Shift) then
          begin
            if NewFT >= FMaxSelTime then
            begin
              NewFT := FMaxSelTime;
              NewIT := NewFT-SubLen;
            end
            else if NewIT <= FMinSelTime then
            begin
              NewIT := FMinSelTime;
              NewFT := NewIT+SubLen;
            end;
          end;

          FDynamicSelection.InitialTime := Range(NewIT, 0, FLengthMS-SubLen);
          FDynamicSelection.FinalTime   := Range(NewFT, SubLen, FLengthMS);

          if FGroupDrag then
          begin
            // the whole group must stay inside the media
            GroupDelta := FDynamicSelection.InitialTime - FOldInitialTime;
            if GroupDelta < -FGroupMinIT then
              GroupDelta := -FGroupMinIT
            else if (FLengthMS > FGroupMaxFT) and (GroupDelta > FLengthMS - FGroupMaxFT) then
              GroupDelta := FLengthMS - FGroupMaxFT;

            FDynamicSelection.InitialTime := FOldInitialTime + GroupDelta;
            FDynamicSelection.FinalTime   := FDynamicSelection.InitialTime + SubLen;
          end
          else
          begin
            // Alt/Option: the neighbours give way to the entry, and get back
            // their times (not more) when it moves away
            if (FPrevSubIdx <> -1) then
              FSubtitles.ItemPointer[FPrevSubIdx]^.FinalTime :=
                Min(FPrevOldFT, FDynamicSelection.InitialTime - FGAP);
            if (FNextSubIdx <> -1) then
              FSubtitles.ItemPointer[FNextSubIdx]^.InitialTime :=
                Max(FNextOldIT, FDynamicSelection.FinalTime + FGAP);
          end;
        end; //Drag selection

        if Assigned(FSelectedSubtitle) then
        begin
          FNeedToSortList := True;

          if (FSelectedSubtitle^.InitialTime <> FDynamicSelection.InitialTime) or
             (FSelectedSubtitle^.FinalTime <> FDynamicSelection.FinalTime) then
          begin
            FSelectedSubtitle^.InitialTime := FDynamicSelection.InitialTime;
            FSelectedSubtitle^.FinalTime   := FDynamicSelection.FinalTime;

            if FGroupDrag then
              MoveGroup(FSelectedSubtitle^.InitialTime - FOldInitialTime);

            Include(UpdateFlags, uvfSubtitle);
            if Assigned(FOnSelectedSubtitleItemChange) then FOnSelectedSubtitleItemChange(Self);

            // only when resizing: moving the whole entry doesn't seek the video
            if Assigned(FOnDynamicEditTime) and (FDynamicEditMode in [demInitial, demFinal]) then
              FOnDynamicEditTime(Self, ACursorPosMS);
          end;
        end;
        if Assigned(FOnSelectionChange) then FOnSelectionChange(Self);
        Include(UpdateFlags, uvfSelection);
      end;

      if (FCursorMS <> ACursorPosMS) and (FDynamicEditMode = demNone) then
      begin
        FCursorMS := ACursorPosMS;
        if Assigned(FOnCursorChange) then FOnCursorChange(Self);
        Include(UpdateFlags, uvfCursor);
      end;
    end;
  end
  else
  begin
    Constrain(X, 0, Width);
    ACursorPosMS := PixelToTime(X) + GetCorrectTimePos(FPositionMS);

    // "Dynamic selection"
    if (Shift = []) or (ssAlt in Shift) then
    begin
      // Find a subtitle under the mouse
      SubtitleSelWindow := PixelToTime(6);
      if (SubtitleSelWindow < 1) then SubtitleSelWindow := 1;

      if FFPSTimeMode and (FFPS > 0) then
        SubtitleSelWindow := Max(SubtitleSelWindow, Round(1000 / FFPS) + 2);

      // First pass : check only inside sub
      SubtitleUnder := FSubtitles.FindFirstPointer(ACursorPosMS, 0);
      while Assigned(SubtitleUnder) do
      begin
        if CheckSubtitleItemForDynamicSelection(SubtitleUnder^, ACursorPosMS, SubtitleSelWindow, X, Y) then Exit;
        SubtitleUnder := FSubtitles.FindNextPointer;
      end;

      // 2nd pass : Wider search
      SubtitleSelWindow := PixelToTime(4);
      if (SubtitleSelWindow < 1) then SubtitleSelWindow := 1;

      if FFPSTimeMode and (FFPS > 0) then
        SubtitleSelWindow := Max(SubtitleSelWindow, Round(1000 / FFPS) + 2);

      SubtitleUnder := FSubtitles.FindFirstPointer(ACursorPosMS, SubtitleSelWindow);
      while Assigned(SubtitleUnder) do
      begin
        if CheckSubtitleItemForDynamicSelection(SubtitleUnder^, ACursorPosMS, SubtitleSelWindow, X, Y) then Exit;
        SubtitleUnder := FSubtitles.FindNextPointer;
      end;

      // the edges of a selection (not an entry) can be dragged too
      if not SelectionIsEmpty and not Assigned(FSelectedSubtitle) and not IsTimeLineClicked(Y) then
      begin
        SelX1 := TimeToPixel(FDynamicSelection.InitialTime - FPositionMS);
        SelX2 := TimeToPixel(FDynamicSelection.FinalTime - FPositionMS);
        SelMode := demNone;
        if Abs(X - SelX1) <= 6 then
        begin
          SelMode            := demInitial;
          FDynamicEditTimeMs := FDynamicSelection.InitialTime;
        end
        else if Abs(X - SelX2) <= 6 then
        begin
          SelMode            := demFinal;
          FDynamicEditTimeMs := FDynamicSelection.FinalTime;
        end;

        if SelMode <> demNone then
        begin
          FDynamicEditMode  := SelMode;
          Cursor            := crHSplit;
          FDynamicSelOldSub := FDynamicSelSub;
          FDynamicSelSub    := NIL;
          Exit;
        end;
      end;
    end;

    if SetMinBlankAt(ACursorPosMs) then
      Include(UpdateFlags, uvfSubtitle);

    Cursor            := crDefault;
    FDynamicEditMode  := demNone;
    FDynamicSelOldSub := FDynamicSelSub;
    FDynamicSelSub    := NIL;

    if (FDynamicSelSub <> FDynamicSelOldSub) then
      Include(UpdateFlags, uvfSubtitle);
  end;

  if FMouseIsDown and (UpdateFlags <> []) then
  begin
    // while dragging, several mouse moves can arrive before the control is
    // painted again: compose the view once, when it is painted
    FPendingUpdate := FPendingUpdate + UpdateFlags;
    Invalidate;
  end
  else
    UpdateView(UpdateFlags);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  Moved : TMovedSubtitleItems;
  i     : Integer;
  SnapPos : Integer;
  WasNoneEditMode : Boolean;
  WasEdgeEditMode : Boolean;
begin
  inherited;

  StopAutoScroll;

  if FSplitDragging then
  begin
    FSplitDragging := False;
    Cursor         := crDefault;
    Exit;
  end;

  if (FMouseIsDown) then
  begin
    WasNoneEditMode := (FDynamicEditMode = demNone);
    WasEdgeEditMode := (FDynamicEditMode in [demInitial, demFinal]);
    if ((FDynamicSelection.FinalTime - FDynamicSelection.InitialTime) < 40) and
      (not (Assigned(FSelectedSubtitle) or Assigned(FDynamicSelSub))) then
      ClearSelection;

    if FGroupDrag and Assigned(FSelectedSubtitle) then
    begin
      // several entries dragged together
      if FNeedToSortList then FSubtitles.Sort;
      FNeedToSortList := False;

      if (FSelectedSubtitle^.InitialTime <> FOldInitialTime) then
      begin
        if Assigned(FOnSubtitleItemsMoved) then
        begin
          SetLength(Moved, Length(FGroup));
          for i := 0 to High(FGroup) do
          begin
            Moved[i].Index          := FSubtitles.IndexOf(FGroup[i].Item);
            Moved[i].OldInitialTime := FGroup[i].InitialTime;
            Moved[i].OldFinalTime   := FGroup[i].FinalTime;
            Moved[i].Neighbour      := False;
          end;
          // the neighbours that gave way (Alt/Option), in the same undo
          for i := 0 to High(FGroupNb) do
            with FGroupNb[i] do
              if (Item^.InitialTime <> OldIT) or (Item^.FinalTime <> OldFT) then
              begin
                SetLength(Moved, Length(Moved)+1);
                Moved[High(Moved)].Index          := FSubtitles.IndexOf(Item);
                Moved[High(Moved)].OldInitialTime := OldIT;
                Moved[High(Moved)].OldFinalTime   := OldFT;
                Moved[High(Moved)].Neighbour      := True;
              end;
          FGroupDrag := False;
          FOnSubtitleItemsMoved(Self, Moved);
        end;
      end
      else if Assigned(FOnSelectedSubtitleItem) then
      begin
        // a click (without dragging) on an entry of the group selects only it
        FGroupDrag := False;
        FOnSelectedSubtitleItem(Self, FSubtitles.IndexOf(FSelectedSubtitle), FSelectedSubtitle^, False);
      end;
    end;
    FGroupDrag := False;
    FGroup     := NIL;
    FGroupNb   := NIL;
    FGroupGiveWay := False;

    // The selected sub has changed, we need to keep Subtitle list sorted
    if FNeedToSortList then
    begin
      // Alt/Option + drag of a whole entry: the neighbour that gave way (only
      // one can end shorter, the entry keeps its length) goes in the undo
      if (FDynamicEditMode = demWhole) and ((FPrevSubIdx <> -1) or (FNextSubIdx <> -1)) then
      begin
        FNeighbourSub := NIL;
        if (FPrevSubIdx <> -1) and (FSubtitles[FPrevSubIdx].FinalTime <> FPrevOldFT) then
        begin
          FNeighbourSub   := FSubtitles.ItemPointer[FPrevSubIdx];
          FNeighbourOldIT := FNeighbourSub^.InitialTime;
          FNeighbourOldFT := FPrevOldFT;
        end
        else if (FNextSubIdx <> -1) and (FSubtitles[FNextSubIdx].InitialTime <> FNextOldIT) then
        begin
          FNeighbourSub   := FSubtitles.ItemPointer[FNextSubIdx];
          FNeighbourOldIT := FNextOldIT;
          FNeighbourOldFT := FNeighbourSub^.FinalTime;
        end;
      end;

      // Alt/Option + drag of an edge moved the neighbour too: both in the
      // same undo step (before, undo restored only the dragged entry)
      if Assigned(FNeighbourSub) and Assigned(FSelectedSubtitle) and
        Assigned(FOnSubtitleItemsEdgeChanged) and
        ((FNeighbourSub^.InitialTime <> FNeighbourOldIT) or (FNeighbourSub^.FinalTime <> FNeighbourOldFT)) then
      begin
        SetLength(Moved, 2);
        Moved[0].Index          := FSubtitles.IndexOf(FSelectedSubtitle);
        Moved[0].OldInitialTime := FOldInitialTime;
        Moved[0].OldFinalTime   := FOldFinalTime;
        Moved[1].Index          := FSubtitles.IndexOf(FNeighbourSub);
        Moved[1].OldInitialTime := FNeighbourOldIT;
        Moved[1].OldFinalTime   := FNeighbourOldFT;
        Moved[0].Neighbour      := False;
        Moved[1].Neighbour      := False;
        FOnSubtitleItemsEdgeChanged(Self, Moved);
      end
      else if Assigned(FOnItemChangedEvent) and Assigned(FSelectedSubtitle) then
        FOnItemChangedEvent(Self, FSubtitles.IndexOf(FSelectedSubtitle), FOldInitialTime, FOldFinalTime, FNeedToSortList);

      // Make sure we keep the list sorted internally
      FSubtitles.Sort;
      FNeedToSortList := False;
    end;

    if FDynamicEditMode = demNone then
      Cursor := crDefault;

    FDynamicSelValueMs := -1;
    FDynamicEditMode   := demNone;
    FMouseIsDown       := False;
    FDynamicSelSub     := NIL;
    FMinSelTime        := -1;
    FMaxSelTime        := -1;
    FPrevSubIdx        := -1;
    FNextSubIdx        := -1;
    FNeighbourSub      := NIL;
    // a click keeps the snapped position of MouseDown/MouseMove (a shot
    // change, an entry edge...): without it the cursor ended a few ms off
    // the shot change and "Delete shot change" didn't find it
    // after dragging the start or end of an entry the cursor stays where it
    // was, it doesn't jump to where the mouse was released (tester list of
    // 16/12)
    if not WasEdgeEditMode then
    begin
      SnapPos := -1;
      if WasNoneEditMode and FSnappingEnabled and not (ssCtrl in Shift) then
        SnapPos := FindSnappingPoint(PixelToTime(X) + FPositionMS);
      if (SnapPos <> -1) then
        FCursorMS := SnapPos
      else
        FCursorMS := GetCorrectTimePos(PixelToTime(X) + FPositionMS);
    end;

    UpdateView([uvfSelection, uvfSubtitle]);

    if WasEdgeEditMode and Assigned(FOnDynamicEditEnd) then
      FOnDynamicEditEnd(Self);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.Click;
begin
  if not IsTimeLineEnabled then inherited;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.DblClick;
{var
  idx : Integer;
  Sub : PUWSubtitleItem;}
var
  SeekMS : Integer;
begin
  if not IsTimeLineEnabled then Exit;

  // on the time ruler the first click already went to that position (and
  // FOldMouseDownX/FCursorMS are from an older click on the wave)
  if FDblClickOnTimeLine then Exit;

  if Assigned(FOnTimeLineClickEvent) then
  begin
    // go to the frame the cursor shows: the raw mouse position is the frame
    // under the mouse, but the cursor is rounded to the nearest frame (the
    // next one when clicking in the second half of a frame) or snapped to a
    // shot change/entry, so the preview showed a different frame. A quarter
    // of frame inside it, exactly on the frame start the seek can land on
    // the previous frame
    SeekMS := FCursorMS;
    if FFPSTimeMode and (FFPS > 0) then
      SeekMS := SeekMS + Round(250 / FFPS);
    FOnTimeLineClickEvent(Self, SeekMS);
  end;

{  // Detect double click on start or stop timestamp
  inherited;

  if Assigned(FDynamicSelSub) then
  begin
    case FDynamicEditMode of
      demInitial : if Assigned(FOnSubtitleItemStartDblClick) then
                   begin
                     FOnSubtitleItemStartDblClick(Self, FDynamicSelSub^);
                     Exit;
                   end;
      demFinal   : if Assigned(FOnSubtitleItemStopDblClick) then
                   begin
                     FOnSubtitleItemStopDblClick(Self, FDynamicSelSub^);
                     Exit;
                   end;
    end;
  end
  else
  begin
    idx := FSubtitles.FindFirst(FCursorMS);
    if idx = -1 then
      Sub := NIL
    else
      Sub := FSubtitles.ItemPointer[idx];

    // Full subtitle selection
    SetSelectedSubtitleItem(Sub, False, False);
    UpdateView([uvfSelection, uvfSubtitle]);
    if Assigned(FOnSelectedSubtitleItem) then FOnSelectedSubtitleItem(Self, FSubtitles.IndexOf(FSelectedSubtitle), FSelectedSubtitle^, False);
  end;}
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.DoMouseWheel(Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint): Boolean;
var
  ScrollAmount : Integer;
begin
  Result := True;
  // the view moves: the line is not under the mouse anymore
  SetHoverSceneChange(-1);

  ScrollAmount := Round(FPageSizeMS / 4); // scroll amount = 1/4 of visible interval
  if (ScrollAmount = 0) then ScrollAmount := 1;

  if WheelDelta > 0 then
  begin
    if ssShift in Shift then
      ZoomIn
    else if ssCtrl in Shift then
      VZoomLess
    else
      SetPositionMS(FPositionMs + ScrollAmount);
  end
  else
  begin
    if ssShift in Shift then
      ZoomOut
    else if ssCtrl in Shift then
      VZoomMore
    else
      SetPositionMS(FPositionMs - ScrollAmount);
  end;

  UpdateView([uvfPageSize]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.Close;
begin
  FPeakDataLoaded        := False;
  FPeakTab               := NIL;
  FPeakTabSize           := 0;
  FSamplesPerPeak        := 0;

  FFileName              := '';
  FPageSizeMS            := 0;
  FPositionMs            := 0;
  FDynamicSelection.InitialTime := 0;
  FDynamicSelection.FinalTime   := 0;
  FDynamicEditMode       := demNone;
  FDynamicSelSub         := NIL;
  FDynamicEditTimeMs     := 0;
  FCursorMS              := 0;
  FPlayCursorMS          := 0;
  FLengthMS              := 0;
  FMediaLengthMS         := 0;
  FVideoLengthMS         := 0;
  FDynamicSelValueMs     := -1;
  FOldInitialTime        := -1;
  FOldFinalTime          := -1;
  FMinSelTime            := -1;
  FMaxSelTime            := -1;
  FPrevSubIdx            := -1;
  FNextSubIdx            := -1;
  FNeighbourSub          := NIL;

  FMouseIsDown           := False;
  FNeedToSortList        := False;

  FillByte(FWaveFormat, SizeOf(FWaveFormat), 0);

  FScrollBar.PageSize := 0;
  FScrollBar.Position := 0;
  FScrollBar.Min      := 0;
  FScrollBar.Max      := 0;

  ClearSceneChange;
  UpdateView([uvfPageSize]);

  Cursor := crDefault;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.LoadWaveFromFile(const FileName: String; const APeakFileName: String = ''): Boolean;
var
  PeakFileName    : String;
  SpecFileName    : String;
  PeakFS          : TFileStream;
  PeakFileIDRead  : String;
  PeakFileVerRead : Cardinal;
  WAVFile         : TUWWAVEFile;
  HDRSize         : Integer;
  CreatePeakFile  : Boolean;
  Normalized      : Boolean;
  LengthMS        : Integer;

const
  PeakFileID  : AnsiString = 'PeakFile';
  PeakFileVer : Cardinal   = $0100;

  procedure SavePeakFile;
  begin
    PeakFS := TFileStream.Create(PeakFileName, fmCreate);
    try
      with PeakFS do
      begin
        WriteBuffer(PeakFileID[1], Length(PeakFileID));
        WriteBuffer(PeakFileVer, SizeOf(PeakFileVer));
        WriteBuffer(LengthMS, SizeOf(FLengthMS));
        WriteBuffer(FWaveFormat.nSamplesPerSec, SizeOf(FWaveFormat.nSamplesPerSec));
        WriteBuffer(FWaveFormat.nChannels, SizeOf(FWaveFormat.nChannels));
        WriteBuffer(FWaveFormat.wBitsPerSample, SizeOf(FWaveFormat.wBitsPerSample));
        WriteBuffer(FSamplesPerPeak, SizeOf(FSamplesPerPeak));
        WriteBuffer(FPeakTabSize, SizeOf(FPeakTabSize));
        WriteBuffer(FPeakTab[0], FPeakTabSize*SizeOf(TPeak));
      end;
    finally
      PeakFS.Free;
    end;
  end;

  procedure SaveSpectrogram;
  begin
    if SpectrogramLoaded(FSpectrogram) then
      SaveSpectrogramFile(SpecFileName, FSpectrogram);
  end;

begin
  Result := False;
  ClearPeakData;
  FPeakDataLoaded := False;
  CreatePeakFile  := True;

  // Search for a "peak" file with the same name
  if APeakFileName <> '' then
    PeakFileName := APeakFileName
  else
    PeakFileName := ChangeFileExt(FileName, '.peak');
  SpecFileName := ChangeFileExt(PeakFileName, '.spectrogram');
  if FileExists(PeakFileName) then
  begin
    // Load peak file. Validate signature, version and size: a damaged file
    // must not make us allocate a huge table or read past its end; in that
    // case the peak data is regenerated from the wave file.
    Normalized := False;
    PeakFS := TFileStream.Create(PeakFileName, fmOpenRead or fmShareDenyWrite);
    try
      try
        // Check filesize, we need at least
        HDRSize := Length(PeakFileID) + SizeOf(PeakFileVerRead) + SizeOf(FLengthMs) +
          SizeOf(FWaveFormat.nSamplesPerSec) + SizeOf(FWaveFormat.nChannels) +
          SizeOf(FWaveFormat.wBitsPerSample) + SizeOf(FSamplesPerPeak) +
          SizeOf(FPeakTabSize);

        if (PeakFS.Size > HDRSize) then
        begin
          SetLength(PeakFileIDRead, Length(PeakFileID));
          PeakFS.ReadBuffer(PeakFileIDRead[1], Length(PeakFileID));
          PeakFS.ReadBuffer(PeakFileVerRead, SizeOf(PeakFileVerRead));
          PeakFS.ReadBuffer(LengthMS, SizeOf(LengthMS));
          PeakFS.ReadBuffer(FWaveFormat.nSamplesPerSec, SizeOf(FWaveFormat.nSamplesPerSec));
          PeakFS.ReadBuffer(FWaveFormat.nChannels, SizeOf(FWaveFormat.nChannels));
          PeakFS.ReadBuffer(FWaveFormat.wBitsPerSample, SizeOf(FWaveFormat.wBitsPerSample));
          PeakFS.ReadBuffer(FSamplesPerPeak, SizeOf(FSamplesPerPeak));
          PeakFS.ReadBuffer(FPeakTabSize, SizeOf(FPeakTabSize));

          if (PeakFileIDRead = PeakFileID) and (PeakFileVerRead = PeakFileVer) and
             (FPeakTabSize > 0) and (FSamplesPerPeak > 0) and
             (Int64(FPeakTabSize) * SizeOf(TPeak) = PeakFS.Size - HDRSize) then
          begin
            FPeakTab := NIL;
            SetLength(FPeakTab, FPeakTabSize);
            PeakFS.ReadBuffer(FPeakTab[0], FPeakTabSize * SizeOf(TPeak));

            Normalized := NormalizePeakTab(-1);
            CreatePeakFile := False;
          end;
        end;
      except
        CreatePeakFile := True;
      end;

      if CreatePeakFile then
      begin
        FPeakTab := NIL;
        FPeakTabSize := 0;
      end;
    finally
      PeakFS.Free;
    end;

    // rewrite normalized data, once the file is no longer open for reading
    if Normalized and not CreatePeakFile then
      SavePeakFile;

    // its spectrogram, if it was saved with it
    if not CreatePeakFile then
    begin
      if LoadSpectrogramFile(SpecFileName, FSpectrogram) then
        FSpecTop := SpectrogramTopValue(FSpectrogram)
      // a .peak of an older version, without spectrogram: made again if the
      // wave file is still there
      else if not SameText(ExtractFileExt(FileName), '.peak') and FileExists(FileName) then
        CreatePeakFile := True;
    end;
  end;

  if CreatePeakFile then
  begin
    // No wave file
    if not FileExists(FileName) then Exit;

    WAVFile := TUWWAVEFile.Create;
    if not WAVFile.Open(FileName) then
    begin
      WAVFile.Free;
      Exit;
    end;

    LengthMS    := WAVFile.Duration;
    // nothing to show (empty or unfinished wav): don't leave the timeline
    // "loaded" with length 0
    if LengthMS <= 0 then
    begin
      WAVFile.Free;
      Exit;
    end;
    FWaveFormat := WAVFile.GetWaveFormatEx^;
    // Create the "peak" file
    CreatePeakTab(WAVFile);
    // Save it
    if FSavePeakToFile then
    begin
      SavePeakFile;
      SaveSpectrogram;
    end;

    WAVFile.Close;
    WAVFile.Free;
  end;

  // a peak file of length 0 (saved from an unfinished wav) is not valid either
  if LengthMS <= 0 then
  begin
    ClearPeakData;
    Exit;
  end;

  FPageSizeMS := DefaultPageSizeMS;
  SetLengthMS(LengthMS);
  FPeakDataLoaded := True;
  FFileName := PeakFileName;
  Result := True;
  UpdateView([uvfPageSize]);
end;

// -----------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetLengthMS(const LenghtMS: Integer);
begin
  if FPeakDataLoaded then Exit;

  FMediaLengthMS := LenghtMS;
  UpdateLengthMS;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ApplyLengthMS(const NewLengthMS: Integer);
begin
  if (FLengthMS <> NewLengthMS) then
  begin
    FLengthMS := NewLengthMS;
    if (FPositionMS + FPageSizeMS > NewLengthMS) then
    begin
      if (FPageSizeMS < NewLengthMS) then
        FPositionMS := NewLengthMS - FPageSizeMS
      else
      begin
        FPositionMS := 0;
        FPageSizeMS := NewLengthMS;
      end;
    end;

    FScrollBar.Max      := NewLengthMS;
    FScrollBar.PageSize := FPageSizeMs;
    FScrollBar.Position := FPositionMs;
  end;
end;

//------------------------------------------------------------------------------

// Final time of the subtitle that ends last (not always the last one in the list)
function TUWWaveformDisplayer.GetSubtitlesEndMS: Integer;
var
  i: Integer;
begin
  Result := 0;
  if FSubtitles = NIL then Exit;

  for i := 0 to FSubtitles.Count-1 do
    if FSubtitles.ItemPointer[i]^.FinalTime > Result then
      Result := FSubtitles.ItemPointer[i]^.FinalTime;
end;

//------------------------------------------------------------------------------

// The timeline length is the media length (the longest of the wave and the
// video, its audio can end before), extended when there are subtitles after
// the end of the media: otherwise the last entries can't be reached
procedure TUWWaveformDisplayer.UpdateLengthMS;
const
  EndMarginMS = 5000;
var
  MediaEndMS, SubsEndMS: Integer;
begin
  // without media the timeline stays disabled
  if FMediaLengthMS <= 0 then
  begin
    ApplyLengthMS(FMediaLengthMS);
    Exit;
  end;

  MediaEndMS := Max(FMediaLengthMS, FVideoLengthMS) + Max(FOffsetMs, 0);
  SubsEndMS  := GetSubtitlesEndMS;
  if SubsEndMS + EndMarginMS > MediaEndMS then
    ApplyLengthMS(SubsEndMS + EndMarginMS)
  else
    ApplyLengthMS(MediaEndMS);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetVideoLengthMS(const AValue: Integer);
begin
  if FVideoLengthMS = AValue then Exit;
  FVideoLengthMS := AValue;
  if FMediaLengthMS > 0 then
  begin
    UpdateLengthMS;
    UpdateView([uvfPageSize]);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetPositionMS(NewPosition: Integer);
begin
  // subtitles may have been loaded/changed: keep the last ones reachable
  if FMediaLengthMS > 0 then UpdateLengthMS;
  Constrain(NewPosition, 0, FLengthMS - FPageSizeMS);
  if NewPosition <> FPositionMS then
  begin
    FPositionMS         := NewPosition;
    FScrollBar.Position := FPositionMS;
    UpdateView([uvfPageSize, uvfPosition]);
    if Assigned(FOnViewChange) then FOnViewChange(Self);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.OnScrollBarChange(Sender: TObject);
begin
  FPositionMS := GetPositionMS;
  UpdateView([uvfPageSize]);
  if Assigned(FOnViewChange) then FOnViewChange(Self);
end;

//------------------------------------------------------------------------------

const
  AutoScrollEdge = 8; // px from the edges where the view starts to scroll

procedure TUWWaveformDisplayer.CheckAutoScroll;
begin
  // dragging (an entry, one of its edges or a selection) to the left/right
  // edge of the view, or beyond it: scroll the view while the mouse is there
  if FMouseIsDown and FDragMoved and (FDynamicSelValueMs <> -1) and not FAutoScrollBlocked and
    ((FLastMoveX < AutoScrollEdge) or (FLastMoveX > Width - AutoScrollEdge)) then
  begin
    if not FAutoScrollTimer.Enabled then
      FAutoScrollTimer.Enabled := True;
  end
  else
  begin
    StopAutoScroll;
    // the mouse is back in the view: it can scroll again
    if (FLastMoveX >= AutoScrollEdge) and (FLastMoveX <= Width - AutoScrollEdge) then
      FAutoScrollBlocked := False;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.MouseLeave;
begin
  inherited;
  SetHoverSceneChange(-1);
end;

//------------------------------------------------------------------------------

// the scene change whose line is at X (3 px to each side), or -1
function TUWWaveformDisplayer.SceneChangeAtX(const X: Integer): Integer;
var
  lo, hi, mid, i, x1, d, Best, BestD, Win: Integer;
begin
  Result := -1;
  if not FSceneChangeEnabled or (Length(FSceneChangeList) = 0) or (FPageSizeMS <= 0) then Exit;

  Win := Max(UIScale(3), 3);
  // the first one at or after the left of the window (the list is sorted)
  lo := 0;
  hi := Length(FSceneChangeList);
  mid := FPositionMS + PixelToTime(Max(X - Win, 0));
  while lo < hi do
  begin
    i := (lo + hi) div 2;
    if FSceneChangeList[i] < mid then
      lo := i + 1
    else
      hi := i;
  end;

  Best  := -1;
  BestD := MaxInt;
  for i := Max(lo - 1, 0) to High(FSceneChangeList) do
  begin
    if FSceneChangeList[i] < FPositionMS then Continue;
    x1 := TimeToPixel(FSceneChangeList[i] - FPositionMS);
    if x1 > X + Win then Break;
    d := Abs(x1 - X);
    if (d <= Win) and (d < BestD) then
    begin
      Best  := i;
      BestD := d;
    end;
  end;
  Result := Best;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetHoverSceneChange(const AIndex: Integer);
var
  t, x: Integer;
begin
  if AIndex = FHoverSceneChange then Exit;
  FHoverSceneChange := AIndex;
  if not Assigned(FOnSceneChangeHover) then Exit;

  if (AIndex >= 0) and (AIndex <= High(FSceneChangeList)) then
  begin
    t := FSceneChangeList[AIndex];
    x := TimeToPixel(t - FPositionMS);
    FOnSceneChangeHover(Self, AIndex, t, x);
  end
  else
  begin
    FHoverSceneChange := -1;
    FOnSceneChangeHover(Self, -1, -1, -1);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.OnThumbRedrawTimer(Sender: TObject);
begin
  FThumbRedrawTimer.Enabled := False;
  if ThumbnailsVisible then
    UpdateView([uvfPageSize]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.StopAutoScroll;
begin
  if FAutoScrollTimer.Enabled then
    FAutoScrollTimer.Enabled := False;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.OnAutoScrollTimer(Sender: TObject);
var
  Dist, Step, OldPos, OldIT, OldFT: Integer;
  Editing: Boolean;
begin
  if not FMouseIsDown or not IsTimeLineEnabled then
  begin
    StopAutoScroll;
    Exit;
  end;

  // faster the further the mouse is outside the view
  if FLastMoveX < AutoScrollEdge then
    Dist := AutoScrollEdge - FLastMoveX
  else
    Dist := FLastMoveX - (Width - AutoScrollEdge);
  if Dist <= 0 then
  begin
    StopAutoScroll;
    Exit;
  end;

  // (at least 3 times the snapping distance, 8 px: a step can't snap again
  // to the same point, it would look like the entry is blocked)
  Step := Max(Max(1, FPageSizeMS div 40), PixelToTime(24)) * (1 + Min(Dist, 200) div 25);
  if FLastMoveX < AutoScrollEdge then Step := -Step;

  OldPos := FPositionMS;
  SetPositionMS(FPositionMS + Step);
  if FPositionMS = OldPos then
  begin
    // start/end of the media reached
    StopAutoScroll;
    Exit;
  end;

  // move the entry/edge/selection with the view, as if the mouse moved
  Editing := Assigned(FSelectedSubtitle) and (FDynamicEditMode <> demNone);
  if Editing then
  begin
    OldIT := FSelectedSubtitle^.InitialTime;
    OldFT := FSelectedSubtitle^.FinalTime;
  end;
  MouseMove(FLastMoveShift, FLastMoveX, FLastMoveY);

  // the entry (or its edge) reached the previous/next entry and can't move
  // anymore: undo this step and stop, before the view kept scrolling alone
  // and the entry stopped out of sight, as if there were an invisible wall
  if Editing and Assigned(FSelectedSubtitle) and
    (FSelectedSubtitle^.InitialTime = OldIT) and (FSelectedSubtitle^.FinalTime = OldFT) then
  begin
    FAutoScrollBlocked := True;
    StopAutoScroll;
    // show where it stopped, with the entry that blocks it
    if Step > 0 then
      SetPositionMS(FSelectedSubtitle^.FinalTime + (FPageSizeMS div 8) - FPageSizeMS)
    else
      SetPositionMS(FSelectedSubtitle^.InitialTime - (FPageSizeMS div 8));
  end;
end;

//------------------------------------------------------------------------------

// Called only internally when the scroll bar change
function TUWWaveformDisplayer.GetPositionMS: Integer;
begin
  if (FScrollBar.Position + FPageSizeMS - 1) > FLengthMS then
    Result := (FLengthMS - FPageSizeMS)
  else
    Result := FScrollBar.Position;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.UpdateView(const UpdateViewFlags: TUpdateViewFlags; const DoRepaint: Boolean = True);
begin
  if (UpdateViewFlags = []) then Exit;

  if (uvfPageSize in UpdateViewFlags) then
  begin
    // subtitles may have been loaded/changed: keep the last ones reachable
    if FMediaLengthMS > 0 then UpdateLengthMS;

    FBackBufferWAVE.SetSize(Width, Height);
    FBackBuffer.SetSize(FBackBufferWAVE.Width, FBackBufferWAVE.Height);
    FBackBufferItems.SetSize(FBackBufferWAVE.Width, FBackBufferWAVE.Height);
  end;

  if not IsTimeLineEnabled then
  begin
    FBackBufferWAVE.Canvas.Brush.Color := CustomColors.Background;
    FBackBufferWAVE.Canvas.FillRect(FBackBufferWAVE.Canvas.ClipRect);
    FBackBuffer.Canvas.Brush.Color := CustomColors.Background;
    FBackBuffer.Canvas.FillRect(FBackBuffer.Canvas.ClipRect);
    DrawGridLines(FBackBuffer);

    {$IFDEF USEBGRABITMAP}
    FBackBuffer.FontName   := 'Tahoma';
    FBackBuffer.FontHeight := 11;
    {$ELSE}
    FBackBuffer.Canvas.Brush.Style := bsClear;
    FBackBuffer.Canvas.Font.Name   := 'Tahoma';
    FBackBuffer.Canvas.Font.Size   := 8;
    FBackBuffer.Canvas.Font.Color  := CustomColors.Text;
    {$ENDIF}

    if not FEmptyText.IsEmpty then
    begin
      {$IFDEF USEBGRABITMAP}
      FBackBuffer.TextRect(
        Rect(FBackBuffer.ClipRect.Left, FBackBuffer.ClipRect.Top, FBackBuffer.ClipRect.Right, FBackBuffer.ClipRect.Bottom),
        FEmptyText, taCenter, tlCenter, CustomColors.Text);
      {$ELSE}
      FTS.Alignment := taCenter;
      FTS.Layout    := tlCenter;
      with FBackBuffer.Canvas do
        TextRect(ClipRect, ClipRect.Left, ClipRect.Top, FEmptyText, FTS);
      {$ENDIF}
    end;

    {$IFDEF USEBGRABITMAP}
    FBackBuffer.Rectangle(FBackBuffer.Canvas.ClipRect, BGRA(40, 40, 40)); // Some border
    {$ELSE}
    FBackBuffer.Canvas.Pen.Color := RGBToColor(40, 40, 40);
    FBackBuffer.Canvas.Rectangle(FBackBuffer.Canvas.ClipRect); // Some border
    {$ENDIF}

    Invalidate;
    Exit;
  end;

  if (uvfPageSize in UpdateViewFlags) then
  begin
    CalculateTimeDivisionStepMs;
    DrawWave(FBackBufferWAVE);
    DrawTimeLine(FBackBufferWAVE);

    if ThumbnailsVisible then
      DrawThumbnails(FBackBufferWAVE, 0, GetThumbCanvasHeight);
  end
  else if (uvfPosition in UpdateViewFlags) then
  begin
    DrawWave(FBackBufferWAVE);
    DrawTimeLine(FBackBufferWAVE);

    if ThumbnailsVisible then
      DrawThumbnails(FBackBufferWAVE, 0, GetThumbCanvasHeight);
  end;

  if (uvfPageSize in UpdateViewFlags) or (uvfSubtitle in UpdateViewFlags) then
    DrawItemsCanvas(True)
  else
    DrawItemsCanvas(False);

  //if (uvfCursor in UpdateViewFlags) then
    DrawCursor(FBackBuffer);

  //if (uvfSelection in UpdateViewFlags) then
    DrawSelection(FBackBuffer);

  //if (uvfPlayCursor in UpdateViewFlags) then
    DrawPlayCursor(FBackBuffer);

  if DoRepaint then Invalidate;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ZoomSubtitle(const Subtitle: TUWSubtitleItem);
const
  MaxZoom = 200;

var
  NewPosition, NewPageSize : Integer;
  UpdateFlags : TUpdateViewFlags;
begin
  if (Subtitle.InitialTime >= Subtitle.FinalTime) then Exit;

  NewPageSize := Subtitle.FinalTime - Subtitle.InitialTime;
  if (NewPageSize < MaxZoom) then
  begin
    NewPageSize := MaxZoom; // Zoom to max ms
    NewPosition := Subtitle.InitialTime + ((Subtitle.FinalTime - Subtitle.InitialTime - NewPageSize) div 2);
  end
  else
  begin
    Constrain(NewPageSize, 0, FLengthMs);
    NewPosition := Subtitle.InitialTime;
  end;

  Constrain(NewPosition, 0, FLengthMs - NewPageSize);
  FScrollBar.SetPositionAndPageSize(NewPosition, NewPageSize);

  UpdateFlags := [];
  if (NewPosition <> FPositionMs) or (NewPageSize <> FPageSizeMs) then
  begin
    if(NewPageSize <> FPageSizeMs) then Include(UpdateFlags, uvfPageSize);
    FPageSizeMs := NewPageSize;
    if(NewPosition <> FPositionMs) then Include(UpdateFlags, uvfPosition);
    FPositionMs := NewPosition;
    UpdateView(UpdateFlags);
    if Assigned(FOnViewChange) then FOnViewChange(Self);
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ZoomSubtitle(const Start, Stop: Integer);
var
  Subtitle: TUWSubtitleItem;
begin
  Subtitle.InitialTime := Start;
  Subtitle.FinalTime   := Stop;
  ZoomSubtitle(Subtitle);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ZoomAll;
begin
  ZoomSubtitle(0, FLengthMs);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ZoomIn;
begin
  ZoomSubtitle(FPositionMS + Round(FPageSizeMS / 3), FPositionMS + Round((FPageSizeMS / 3) * 2));
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ZoomOut;
begin
  ZoomSubtitle(FPositionMS - FPageSizeMS, FPositionMS + (FPageSizeMS * 2));
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ZoomSelection;
begin
  ZoomSubtitle(FDynamicSelection.InitialTime, FDynamicSelection.FinalTime);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.VZoomRestore(const AInvalidate: Boolean = False);
begin
  FVerticalScaling := 100;
  if AInvalidate then UpdateView([uvfPageSize]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.VZoomMore(const AInvalidate: Boolean = False);
begin
  if InRange(FVerticalScaling, 5, 400) then Dec(FVerticalScaling, 5);
  if AInvalidate then UpdateView([uvfPageSize]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.VZoomLess(const AInvalidate: Boolean = False);
begin
  if InRange(FVerticalScaling, 0, 395) then Inc(FVerticalScaling, 5);
  if AInvalidate then UpdateView([uvfPageSize]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetSelectionAndPos(const Start, Stop: Integer);
begin
  FDynamicSelection.InitialTime := Start;
  FDynamicSelection.FinalTime   := Stop;
  SetPositionMS(Start);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SelectSubtitle(const Index: Integer; const UpdateDisplay: Boolean; const UpdatePosition: Boolean);
var
  ASubtitle: PUWSubtitleItem;
begin
  if FSubtitles.ValidIndex(Index) then
    ASubtitle := FSubtitles.ItemPointer[Index]
  else
    Exit;

  // Full subtitle selection
  SetSelectedSubtitleItem(ASubtitle, UpdateDisplay, UpdatePosition);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.GetSubtitleIdxAtCursorPos: Integer;
begin
  Result := FSubtitles.FindFirst(FCursorMS);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.ValidateSelection;
var
  i: Integer;
begin
  // The selected entry can be deleted, combined with others or get new times
  // (time edits, actions...) out of the timeline: the selection kept the old
  // times and was drawn there, a residue of the entry (and the pointer of a
  // deleted entry was kept). Follow the entry, or clear it when it's gone.
  if FMouseIsDown or (FSelectedSubtitle = NIL) or (FSubtitles = NIL) then Exit;

  i := FSelIdxHint;
  if not ((i >= 0) and (i < FSubtitles.Count) and (FSubtitles.ItemPointer[i] = FSelectedSubtitle)) then
    i := FSubtitles.IndexOf(FSelectedSubtitle);
  FSelIdxHint := i;

  if i < 0 then
  begin
    FSelectedSubtitle  := NIL;
    FDynamicSelSub     := NIL;
    FDynamicSelOldSub  := NIL;
    FDynamicSelection.InitialTime := 0;
    FDynamicSelection.FinalTime   := 0;
    if Assigned(FOnSelectionChange) then FOnSelectionChange(Self);
  end
  else
  begin
    FDynamicSelection.InitialTime := FSelectedSubtitle^.InitialTime;
    FDynamicSelection.FinalTime   := FSelectedSubtitle^.FinalTime;
  end;
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.DoUpdateSubtitles;
var
  OldLengthMS: Integer;
begin
  ValidateSelection;
  // an entry inserted/moved after the end (mainly without video, where the
  // length is the one of the entries): the timeline grows to reach it
  OldLengthMS := FLengthMS;
  if FMediaLengthMS > 0 then UpdateLengthMS;

  if FLengthMS <> OldLengthMS then
    UpdateView([uvfPageSize])
  else
    // redraw only the subtitles layer over the cached wave (cheap), e.g. while
    // typing, also during playback
    UpdateView([uvfSubtitle]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.DoUpdate(const Complete: Boolean = True);
begin
  ValidateSelection;
  if Complete then
    UpdateView([uvfPageSize])
  else
    UpdateView([uvfSelection]);

  SetMinBlankAt(-1);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetShowSpectrogram(const AValue: Boolean);
begin
  if FShowSpectrogram = AValue then Exit;
  FShowSpectrogram := AValue;
  // the wave layer and the entries over it
  if IsTimeLineEnabled then
    UpdateView([uvfPosition, uvfSubtitle]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetSpectrogramMissing(const AText: String);
begin
  FSpectrogramMissing := AText;
  if FShowSpectrogram and FPeakDataLoaded and not IsSpectrogramLoaded then
    UpdateView([uvfPosition, uvfSubtitle]);
end;

//------------------------------------------------------------------------------

procedure TUWWaveformDisplayer.SetEmptyText(const AText: String);
begin
  FEmptyText := AText;
  if not IsTimeLineEnabled then
    UpdateView([uvfPosition]);
end;

//------------------------------------------------------------------------------

// The video offset: the timeline is in entry time (the times of the
// subtitles), the audio/video start at FOffsetMs. The wave is drawn moved and
// the scene changes (always in entry time here) are moved with it
procedure TUWWaveformDisplayer.SetOffset(const Value: Integer);
var
  Delta, i: Integer;
  NewList: TIntegerDynArray;
begin
  if FOffsetMs <> Value then
  begin
    Delta := Value - FOffsetMs;
    FOffsetMs := Value;

    if System.Length(FSceneChangeList) > 0 then
    begin
      // a new array: GetSceneChangeList may have given the old one
      NewList := NIL;
      SetLength(NewList, System.Length(FSceneChangeList));
      for i := 0 to High(FSceneChangeList) do
        NewList[i] := FSceneChangeList[i] + Delta;
      FSceneChangeList := NewList;
      DoSceneChangeListChange;
    end;

    if FMediaLengthMS > 0 then
    begin
      UpdateLengthMS;
      UpdateView([uvfPageSize]);
    end
    else
      DoUpdate;
  end;
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.IsTimeInView(const ATimeMS: Integer): Boolean;
begin
  Result := (ATimeMS >= FPositionMS) and (ATimeMS <= FPositionMS + FPageSizeMS);
end;

//------------------------------------------------------------------------------

function TUWWaveformDisplayer.IsTimeLineEnabled: Boolean;
begin
  Result := FLengthMS > 0;
end;

//------------------------------------------------------------------------------

{$I WAVDisplayer_PeakFile.inc}
{$I WAVDisplayer_Draw.inc}
{$I WAVDisplayer_SceneChange.inc}
{$I WAVDisplayer_SilentZone.inc}

//------------------------------------------------------------------------------

procedure RegisterWaveformDisplayer;
begin
  RegisterComponents('URUWorks Tero', [TUWWaveformDisplayer]);
end;

procedure Register;
begin
  RegisterUnit('WAVDisplayer', @RegisterWaveformDisplayer);
end;

// -----------------------------------------------------------------------------

initialization
  {$I TeroControls.lrs}

// -----------------------------------------------------------------------------

end.

