{
 ***************************************************************************
 *                                                                         *
 *   This source is free software; you can redistribute it and/or modify   *
 *   it under the terms of the GNU General Public License as published by  *
 *   the Free Software Foundation; either version 2 of the License, or     *
 *   (at your option) any later version.                                   *
 *                                                                         *
 *   This code is distributed in the hope that it will be useful, but      *
 *   WITHOUT ANY WARRANTY; without even the implied warranty of            *
 *   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU     *
 *   General Public License for more details.                              *
 *                                                                         *
 *   A copy of the GNU General Public License is available on the World    *
 *   Wide Web at <http://www.gnu.org/copyleft/gpl.html>. You can also      *
 *   obtain it by writing to the Free Software Foundation,                 *
 *   Inc., 51 Franklin Street - Fifth Floor, Boston, MA 02110-1335, USA.   *
 *                                                                         *
 ***************************************************************************

  Author: Mattias Gaertner

  Abstract:
    Frame for messages - output lines for (compiler) messages.
}
unit etMessageFrame;

{$mode objfpc}{$H+}

{$I ide.inc}

interface

uses
  Types, Math, StrUtils, Classes, SysUtils, AVL_Tree,
  // LCL
  Forms, Buttons, ExtCtrls, Controls, LMessages, LCLType, LCLIntf,
  Graphics, Themes, ImgList, Menus, Clipbrd, Dialogs, StdCtrls, GraphUtil,
  // LazUtils
  GraphType, UTF8Process, LazUTF8, LazFileCache, LazFileUtils, IntegerList, LazLoggerBase,
  // SynEdit
  SynEdit, SynEditMarks, SynEditMarkupGutterMark,
  // Codetools
  CodeCache,
  // BuildIntf
  ProjectIntf, PackageIntf, CompOptsIntf, IDEExternToolIntf,
  // IDEIntf
  IDEImagesIntf, MenuIntf, IDECommands, IDEDialogs, LazIDEIntf, IdeIntfStrConsts,
  IDEMsgIntf,
  // IdeConfig
  EnvironmentOpts, IDEOptionDefs, CompilerOptions, ExtTools, IdeConfStrConsts,
  // IDE
  LazarusIDEStrConsts, HelpFPCMessages, etSrcEditMarks,
  MsgWnd_Options, etQuickFixes, EnvGuiOptions;

const
  CustomViewCaption = '------------------------------';

type
  TMessagesCtrl = class;

  // One logical line as painted in the last Paint (valid only while
  // FPaintStamp=Control.FPaintStamp). A logical line may span several visual
  // rows when it is wrapped, so YTop..YBottom covers all of them.
  TMsgWndPaintedLine = record
    LogLine: integer;   // -1=header, 0..Lines.Count-1=message, Lines.Count=progress
    YTop, YBottom: integer; // pixel in client area
  end;
  TMsgWndPaintedLineArray = array of TMsgWndPaintedLine;

  { TLMsgWndView }

  TLMsgWndView = class(TLazExtToolView)
  private
    FAsyncQueued: boolean;
    FControl: TMessagesCtrl;
    FIndex: integer;          // 0-based index in Control, kept in sync by the Control
    FViewFilter: TLMsgViewFilter;
    fPaintBottom: integer;    // only valid if FPaintStamp=Control.FPaintStamp
    FPaintStamp: int64;
    fPaintTop: integer;       // only valid if FPaintStamp=Control.FPaintStamp
    fPaintedLines: TMsgWndPaintedLineArray; // only valid if FPaintStamp=Control.FPaintStamp
    fPaintedCount: integer;   // number of used entries in fPaintedLines
    FPendingChanges: TETMultiSrcChanges;
    FSelectedLines: TIntegerList;
    function GetSelLineFirst: integer;
    function GetSelLineLast: integer;
    procedure SetViewFilter(AValue: TLMsgViewFilter);
    procedure SetSelLineFirst(AValue: integer);
    // Selection
    procedure ClearSelection;
    procedure ExtendSelection(LineNumber: integer);
    procedure ExtendSelByOffset(Offset: integer);
    procedure SelectAll(Forward: boolean);
    procedure SelectUptoLine(LineNumber: integer; Forward: boolean);
    procedure ToggleCursorLine(CursorLine: integer);
    procedure ToggleSelectedLine(LineNumber: integer);
    //
    procedure MarksFixed(ListOfTMessageLine: TFPList); // (main thread) called after mlfFixed was added to these messages
    procedure CallOnChangedInMainThread({%H-}Data: PtrInt); // (main thread)
    function AsHintString(const aHintLastLine: integer): string;
  protected
    procedure SetToolState(AValue: TLMVToolState); override;
    procedure FetchAllPending; override; // (main thread)
    procedure ToolExited; override; // (main thread)
    procedure QueueAsyncOnChanged; override; // (worker thread)
    procedure RemoveAsyncOnChanged; override; // (worker thread)
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function GetHeaderText: string;
    function LineFits(Line: TMessageLine): boolean; override; // (worker thread)
    function HasContent: boolean;
    function GetShownLineCount(WithHeader, WithProgressLine: boolean): integer;
    procedure RebuildLines; // (main thread)
    function ApplySrcChanges(Changes: TETSingleSrcChanges): boolean; // true if something changed
  public
    property Control: TMessagesCtrl read FControl;
    // 0-based index in Control, or -1 when not attached to a Control
    property Index: integer read FIndex;
    // requires Enter/LeaveCriticalSection, write only via main thread
    property ViewFilter: TLMsgViewFilter read FViewFilter write SetViewFilter;
    property PendingChanges: TETMultiSrcChanges read FPendingChanges;// src changes for messages adding to view
    // First initially selected line, -1=header line, can be on progress line (=View.Count)
    property SelLineFirst: integer read GetSelLineFirst write SetSelLineFirst;
    // Last line selected by mouse, arrow keys or Ctrl-Space. FSelectedLines is adjusted accordingly.
    property SelLineLast: integer read GetSelLineLast;
  end;

  { TMsgCtrlUrgencyStyle }

  TMsgCtrlUrgencyStyle = class
  private
    FColor: TColor;
    FControl: TMessagesCtrl;
    FImageIndex: integer;
    FTranslated: string;
    FUrgency: TMessageLineUrgency;
    procedure SetColor(AValue: TColor);
    procedure SetImageIndex(AValue: integer);
    procedure SetTranslated(AValue: string);
    procedure Changed;
  public
    constructor Create(AControl: TMessagesCtrl; TheUrgency: TMessageLineUrgency);
    function Equals(Obj: TObject): boolean; override;
    procedure Assign(Src: TMsgCtrlUrgencyStyle);
    procedure SetValues(TheTranslated: string; TheImageIndex: integer = -1; TheColor: TColor = clDefault);
    property Control: TMessagesCtrl read FControl;
    property Urgency: TMessageLineUrgency read FUrgency;
    property Translated: string read FTranslated write SetTranslated;
    property ImageIndex: integer read FImageIndex write SetImageIndex default -1;
    property Color: TColor read FColor write SetColor default clDefault;
  end;

type
  TOnOpenMessageLine = function(Sender: TObject; Msg: TMessageLine): boolean of object;

  TMsgCtrlState = (
    mcsFocused
    );
  TMsgCtrlStates = set of TMsgCtrlState;

  TMsgCtrlOption = (
    mcoSingleClickOpensFile, // otherwise double click
    mcoShowStats, // show numbers of errors, warnings and hints in view header line
    mcoShowTranslated, // show translation (e.g. messages from German message file)
    mcoShowMessageID,  // show message ID
    mcoShowMsgIcons,
    mcoAutoOpenFirstError, // when all views stopped, open first error
    mcoSrcEditPopupSelect, // when user right clicks on gutter mark,
                           // scroll and select message of the quickfixes
    mcoAlwaysDrawFocused   // draw selected item as focused, even if the window is not
    );
  TMsgCtrlOptions = set of TMsgCtrlOption;

  TMsgCursorSelection = (
    mcSelect,             // Move cursor to a line and select only it.
    mcExtendSel,          // Move cursor to a line and extend selection upto it.
    mcCursorOnly          // Move cursor only, keep selection.
    );

  TMsgPoint = record
    View: TLMsgWndView;
    LineNumber: integer;
  end;

const
  MCDefaultOptions = [mcoShowStats,mcoShowTranslated,
                      mcoAutoOpenFirstError,mcoShowMsgIcons,
                      mcoSrcEditPopupSelect];
  MsgPointDefault: TMsgPoint = (View: nil; LineNumber: 0);

  // maximum number of cached ComputeRowBreaks results
  MsgRowBreaksCacheMaxCount = 1024;

type

  // Cached wrapped-row counts for a contiguous range of message lines of one
  // view. Used by the scrollbar heuristic so we never measure all lines.
  // Stored in TMessagesCtrl.fWrapChunks, an AVL tree sorted by View.Index then
  // FirstLine.
  TWrapChunk = class
    View: TLMsgWndView;
    FirstLine, LastLine: integer;    // inclusive message-line range within View
    RowCounts: array of integer;     // one visual-row count per line FirstLine..LastLine
  end;

  TMsgRowBreaksCacheItem = class
    Text: string;
    HasIcon: boolean;
    RowStarts: TIntegerDynArray;
    RowCount: integer;
    Older, Newer: TMsgRowBreaksCacheItem;
  end;

  { TMessagesCtrl }

  TMessagesCtrl = class(TCustomControl)
  private
    FActiveFilter: TLMsgViewFilter;
    FBackgroundColor: TColor;
    FFilenameStyle: TMsgWndFileNameStyle;
    FHeaderBackground: array[TLMVToolState] of TColor;
    FIdleConnected: boolean;
    FImageChangeLink: TChangeLink;
    FImages: TCustomImageList;
    FItemHeight: integer;
    FOnAllViewsStopped: TNotifyEvent;
    FOnMsgCountsChanged: TNotifyEvent;
    FOnOpenMessage: TOnOpenMessageLine;
    FOnOptionsChanged: TNotifyEvent;
    FOptions: TMsgCtrlOptions;
    FScrollLeft: integer;
    FScrollTop: integer;         // top of viewport as an approximate global visual-row index
    FWordWrap: boolean;          // wrap long message lines into several visual rows
    fWrapStamp: int64;           // bumped whenever width/font/options/content change
    fWrapChunks: TAVLTree;       // of TWrapChunk, sorted by View.Index then FirstLine, ascending left to right
    fWrapWinStamp: int64;        // for which fWrapChunks was last built
    fWrapWinScrollTop: integer;
    fWrapWinWidth, fWrapWinHeight: integer;
    fArrowWidth: integer;
    fIconWidth: integer;
    fRowBreaksCache: TAVLTree;   // of TMsgRowBreaksCacheItem, sorted by HasIcon then Text
    fRowBreaksOldest: TMsgRowBreaksCacheItem;
    fRowBreaksNewest: TMsgRowBreaksCacheItem;
    fRowBreaksSearchItem: TMsgRowBreaksCacheItem; // reused search key, never in the tree
    fRowBreaksFirstWidth: integer;
    fRowBreaksContWidth: integer;
    FSourceMarks: TETMarks;
    FTextColor: TColor;
    fUpdateLock: integer;
    FUpdateTimer: TTimer;
    fSomeViewsRunning: boolean;
    fHasHeaderHint: boolean;
    fHeaderHintView: TLMsgWndView; // The View whose header is painted as hint over the first visual row.
    fUrgencyStyles: array[TMessageLineUrgency] of TMsgCtrlUrgencyStyle;
    // The View with the first selected line (property SelLineFirst).
    // Extending selection is done relative to this.
    FStartSelectionView: TLMsgWndView;
    FTextCursorPoint: TMsgPoint; // View/Line of the text cursor
    fAutoScrollStopped: boolean; // A tool has failed: the error was made visible, stop auto scrolling. User can scroll.
    fFailedView: TLMsgWndView; // the first view whose tool failed
    fUserSelectedMsg: boolean; // True if the user selected a message
    FHintLast: TMsgPoint;
    FLastSearchStart: TMsgPoint;
    FSearchText: string;
    FLastLoSearchText: string;     // lower case search text
    FViews: TFPList;               // list of TLMsgWndView
    FStates: TMsgCtrlStates;
    FPaintStamp: int64;
    FCustomMarksPending: boolean;  // custom messages were added, create their source marks on idle
    function AllMessagesAsString(OnlyShown: boolean): String;
    procedure CopyAllToClipboard(OnlyShown: boolean);
    procedure CopySelectedToClipboard(OnlyFilename: boolean);
    procedure CreateSourceMark(MsgLine: TMessageLine; aSynEdit: TSynEdit);
    procedure CreateSourceMarks(View: TLMsgWndView; StartLineNumber: Integer);
    procedure CheckFirstFailedView;
    procedure NotifyMsgCountsChanged;
    procedure DoAllViewsStopped;
    function GetActiveFilter: TLMsgViewFilter; inline;
    function GetHeaderBackground(aToolState: TLMVToolState): TColor;
    function GetUrgencyStyles(Urgency: TMessageLineUrgency): TMsgCtrlUrgencyStyle;
    function GetViews(Index: integer): TLMsgWndView;
    procedure UpdateViewIndices; // keep TLMsgWndView.Index in sync with FViews
    function FirstViewWithContext(out Line: integer): TLMsgWndView;
    function LastViewWithContext(out Line: integer): TLMsgWndView;
    function ViewsHaveContent: Boolean;
    function ViewsAreRunning: Boolean;
    procedure ViewChanged(Sender: TObject); // (main thread)
    procedure MsgCtrlMouseMove(Sender: TObject; {%H-}Shift: TShiftState; {%H-}X,Y: Integer);
    procedure MsgUpdateTimerTimer(Sender: TObject);
    function OptionToggle(Opt: TMsgCtrlOption): boolean;
    procedure SaveToFile(OnlyShown: boolean);
    procedure SetActiveFilter(AValue: TLMsgViewFilter); inline;
    procedure SetBackgroundColor(AValue: TColor);
    procedure SetFilenameStyle(AValue: TMsgWndFileNameStyle);
    procedure SetFileStyleByMenuCmd(Cmd: TIDEMenuCommand);
    procedure SetHeaderBackground(aToolState: TLMVToolState; AValue: TColor);
    procedure SetIdleConnected(AValue: boolean);
    procedure SetImages(AValue: TCustomImageList);
    procedure SetItemHeight(AValue: integer);
    procedure SetOptions(NewOptions: TMsgCtrlOptions);
    procedure SetScrollLeft(AValue: integer);
    procedure SetScrollTop(AValue: integer);
    procedure SetSearchText(AValue: string);
    procedure SetSourceMarks(AValue: TETMarks);
    procedure SetTextColor(AValue: TColor);
    procedure SetWordWrap(AValue: boolean);
    procedure SetUrgencyStyles(Urgency: TMessageLineUrgency;
      AValue: TMsgCtrlUrgencyStyle);
    procedure WMHScroll(var Msg: TLMScroll); message LM_HSCROLL;
    procedure WMVScroll(var Msg: TLMScroll); message LM_VSCROLL;
    procedure WMMouseWheel(var Message: TLMMouseEvent); message LM_MOUSEWHEEL;
    procedure WMSetFocus(var Message: TLMSetFocus); message LM_SETFOCUS;
    procedure WMKillFocus(var Message: TLMKillFocus); message LM_KILLFOCUS;
    procedure MsgCtrlShowHint(Sender: TObject; {%H-}HintInfo: PHintInfo);
    procedure ImageListChange(Sender: TObject);
    procedure OnIdle(Sender: TObject; var {%H-}Done: Boolean);
    procedure FilterChanged(Sender: TObject);
    function GetPageScroll: integer;
    procedure FetchNewMessages;
    function FetchNewMessages(View: TLMsgWndView): boolean; // true if new lines
    procedure UpdateScrollBar(InvalidateScrollMax: boolean);
    procedure UpdateItemHeight; // compute ItemHeight from font and icon size
    // line wrapping / scrollbar heuristic
    function VisiblePageRows: integer; // number of regular rows fitting in ClientHeight (the "n")
    function ViewShownRows(View: TLMsgWndView): integer; // logical rows of a view (header+lines+progress)
    procedure MsgLineRowWidths(IconW: integer; out FirstRowWidth, ContRowWidth: integer);
    function FindRowBreak(const aText: string; StartByte, RowWidth: integer): integer;
    function ComputeRowBreaksUncached(const aText: string; FirstRowWidth,
      ContRowWidth: integer; out RowStarts: TIntegerDynArray): integer;
    function ComputeRowBreaks(const aText: string; HasIcon: boolean;
      out RowStarts: TIntegerDynArray): integer;
    function MeasureRowCount(const aText: string; HasIcon: boolean): integer;
    procedure ClearRowBreaksCache;
    procedure RowBreaksCacheUnlink(Item: TMsgRowBreaksCacheItem); // remove from LRU chain
    procedure RowBreaksCacheTouch(Item: TMsgRowBreaksCacheItem); // move to newest
    function LineRowCount(View: TLMsgWndView; MsgLine: integer): integer; // measured, else 1
    function FindWrapChunk(View: TLMsgWndView; MsgLine: integer): TWrapChunk; // chunk covering the line, else nil
    function FirstWrapChunkNode(View: TLMsgWndView): TAVLTreeNode; // node of view's chunk with lowest FirstLine, else nil
    procedure InvalidateWrapCache;
    procedure RefreshWrapMetrics; // recompute fArrowWidth/fIconWidth
    procedure EnsureWrapWindows;
    function ViewApproxVisualRows(View: TLMsgWndView): integer;
    function ApproxTotalVisualRows: integer;
    procedure VisualRowToPos(VisualRow: integer; out ViewIdx, InternalRow, SubRow: integer);
    function EstimateLogicalAtVisual(VisualRow: integer): integer;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure Paint; override;
    procedure CreateWnd; override;
    procedure DoSetBounds(ALeft, ATop, AWidth, AHeight: integer); override;
    procedure Resize; override;
    procedure FontChanged(Sender: TObject); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure BeginUpdate;
    procedure EndUpdate;
    procedure EraseBackground({%H-}DC: HDC); override;
    procedure ApplyEnvironmentOptions;
    function UrgencyToStr(Urgency: TMessageLineUrgency): string;

    // views
    function ViewCount: integer; inline;
    property Views[Index: integer]: TLMsgWndView read GetViews;
    function IndexOfView(View: TLMsgWndView): integer;
    procedure ClearViews(OnlyFinished: boolean); // deletes/frees all views
    procedure RemoveView(View: TLMsgWndView); // remove without free
    function GetView(aCaption: string; CreateIfNotExist: boolean): TLMsgWndView;
    function GetLineAt(Y: integer; out View: TLMsgWndView; out Line: integer): boolean;
    function GetLineText(Line: TMessageLine): string;
    function FindUnfinishedView: TLMsgWndView; // running or waiting for run
    function GetLastViewWithContent: TLMsgWndView;
    // number of shown messages of this urgency or higher, over all views
    function GetUrgentMsgCount(aMinUrgency: TMessageLineUrgency): integer;

    // filter
    property ActiveFilter: TLMsgViewFilter read GetActiveFilter write SetActiveFilter;
    function Filters: TLMsgViewFilters; inline;

    // select, search
    procedure ClearSelections;
    procedure ExtendSelection(View: TLMsgWndView; LineNumber: integer);
    procedure ExtendSelection(ViewInd, LineNumber: integer);
    function MoveByOffset(Offset: integer; CursorSel: TMsgCursorSelection): boolean;
    procedure MoveCursor(View: TLMsgWndView; LineNumber: integer);
    procedure ToggleCursorLine;
    procedure ToggleSelectedLine(View: TLMsgWndView; LineNumber: integer);
    procedure SelectAll;
    procedure SelectOne(MsgPoint: TMsgPoint);
    procedure SelectOne(View: TLMsgWndView; LineNumber: integer);
    procedure SelectMsgLine(Msg: TMessageLine);
    function GetSelectedMsg: TMessageLine;
    function NextSearchOccurrence(Downwards: boolean): boolean;
    function SearchNext(StartPoint: TMsgPoint;
      SkipStart, Downwards: boolean; out FoundPoint: TMsgPoint): boolean;
    function SearchNextUrgent(StartPoint: TMsgPoint; SkipStart, Downwards: boolean;
      aMinUrgency: TMessageLineUrgency; WithSrcPos: boolean; out FoundPoint: TMsgPoint): boolean;
    function SelectFirstUrgentMessage(aMinUrgency: TMessageLineUrgency;
      WithSrcPos: boolean): boolean;
    function SelectNextUrgentMessage(aMinUrgency: TMessageLineUrgency;
      WithSrcPos: boolean; Downwards: boolean): boolean;

    // scroll
    procedure ScrollToLine(MsgPoint: TMsgPoint; FullyVisible: boolean);
    procedure ScrollToLine(View: TLMsgWndView; LineNumber: integer; FullyVisible: boolean);
    function GetLineTop(View: TLMsgWndView; LineNumber: integer; Scrolled: boolean): integer;
    property ScrollLeft: integer read FScrollLeft write SetScrollLeft;
    property ScrollTop: integer read FScrollTop write SetScrollTop;
    function ScrollLeftMax: integer;
    function ScrollTopMax: integer;
    procedure StoreSelectedAsSearchStart;

    // file
    function OpenSelection: boolean;
    procedure CreateMarksForFile(aSynEdit: TSynEdit; aFilename: string; DeleteOld: boolean);
    function ApplySrcChanges(Changes: TETSingleSrcChanges): boolean; // true if something changed
  public
    // properties
    property BackgroundColor: TColor read FBackgroundColor write SetBackgroundColor default MsgWndDefBackgroundColor;
    property Color default clWindow;
    property FilenameStyle: TMsgWndFileNameStyle read FFilenameStyle write SetFilenameStyle;
    property HeaderBackground[aToolState: TLMVToolState]: TColor read GetHeaderBackground write SetHeaderBackground;
    property IdleConnected: boolean read FIdleConnected write SetIdleConnected;
    property Images: TCustomImageList read FImages write SetImages;
    property ItemHeight: integer read FItemHeight write SetItemHeight;
    property OnAllViewsStopped: TNotifyEvent read FOnAllViewsStopped write FOnAllViewsStopped;
    property OnMsgCountsChanged: TNotifyEvent read FOnMsgCountsChanged write FOnMsgCountsChanged;
    property OnOpenMessage: TOnOpenMessageLine read FOnOpenMessage write FOnOpenMessage;
    Property OnOptionsChanged: TNotifyEvent read FOnOptionsChanged write FOnOptionsChanged;
    property Options: TMsgCtrlOptions read FOptions write SetOptions default MCDefaultOptions;
    property SearchText: string read FSearchText write SetSearchText;
    property TextCursorPoint: TMsgPoint read FTextCursorPoint write FTextCursorPoint;
    property SourceMarks: TETMarks read FSourceMarks write SetSourceMarks;
    property TextColor: TColor read FTextColor write SetTextColor default MsgWndDefTextColor;
    property UrgencyStyles[Urgency: TMessageLineUrgency]: TMsgCtrlUrgencyStyle read GetUrgencyStyles write SetUrgencyStyles;
    property WordWrap: boolean read FWordWrap write SetWordWrap default true;
  end;

  { TMessagesFrame }

  TMessagesFrame = class(TFrame)
    HideSearchSpeedButton: TSpeedButton;
    MsgCtrlPopupMenu: TPopupMenu;
    SearchEdit: TEdit;
    SearchNextSpeedButton: TSpeedButton;
    SearchPanel: TPanel;
    SearchPrevSpeedButton: TSpeedButton;
    procedure HideSearchSpeedButtonClick(Sender: TObject);
    procedure MsgCtrlPopupMenuPopup(Sender: TObject);
    procedure SearchEditChange(Sender: TObject);
    procedure SearchEditKeyDown(Sender: TObject; var Key: Word; {%H-}Shift: TShiftState);
    procedure SearchNextSpeedButtonClick(Sender: TObject);
    procedure SearchPrevSpeedButtonClick(Sender: TObject);
  private
    // Event handlers
    procedure NextErrorSpeedButtonClick(Sender: TObject);
    procedure PrevErrorSpeedButtonClick(Sender: TObject);
    procedure MsgCountsChanged(Sender: TObject);
    procedure AboutToolMenuItemClick(Sender: TObject);
    procedure AddFilterMenuItemClick(Sender: TObject);
    procedure ClearFilterMsgTypesMenuItemClick(Sender: TObject);
    procedure ClearMenuItemClick(Sender: TObject);
    procedure CopyAllMenuItemClick(Sender: TObject);
    procedure CopyFilenameMenuItemClick(Sender: TObject);
    procedure CopyMsgMenuItemClick(Sender: TObject);
    procedure CopyShownMenuItemClick(Sender: TObject);
    procedure ShowHideFpcMenuItems(aShow: Boolean);
    procedure EditHelpMenuItemClick(Sender: TObject);
    procedure FileStyleMenuItemClick(Sender: TObject);
    procedure FindMenuItemClick(Sender: TObject);
    procedure HelpMenuItemClick(Sender: TObject);
    procedure FilterHintsWithoutPosMenuItemClick(Sender: TObject);
    procedure FilterMsgOfTypeMenuItemClick(Sender: TObject);
    procedure FilterUrgencyMenuItemClick(Sender: TObject);
    procedure MoreOptionsMenuItemClick(Sender: TObject);
    procedure SelectFilterClick(Sender: TObject);
    procedure OpenToolsOptionsMenuItemClick(Sender: TObject);
    procedure RemoveCompOptHideMsgClick(Sender: TObject);
    procedure SaveAllToFileMenuItemClick(Sender: TObject);
    procedure SaveShownToFileMenuItemClick(Sender: TObject);
    procedure ShowIDMenuItemClick(Sender: TObject);
    procedure SrcEditLinesChanged(Sender: TObject);
    procedure TranslateMenuItemClick(Sender: TObject);
    procedure RemoveFilterMsgTypeClick(Sender: TObject);
    procedure UpdateFilterItems;
    procedure UpdateRemoveCompOptHideMsgItems;
    procedure UpdateRemoveMsgTypeFilterItems;
  private
    FImages: TLCLGlyphs;
    FMessagesCtrl: TMessagesCtrl;
    FErrorsPanel: TPanel;
    FErrorsLabel: TLabel;
    FPrevErrorSpeedButton: TSpeedButton;
    FNextErrorSpeedButton: TSpeedButton;
    procedure CreateErrorsPanel;
    procedure UpdateErrorsPanel;
    function GetAboutView: TLMsgWndView;
    function GetViews(Index: integer): TLMsgWndView;
    procedure HideSearch;
    procedure ImagesGetWidthForPPI(Sender: TCustomImageList; {%H-}AImageWidth,
      {%H-}APPI: Integer; var AResultWidth: Integer);
    function GetMsgPattern(SubTool: string; MsgId: integer;
      WithUrgency: boolean; MaxLen: integer): string;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(TheOwner: TComponent); override;
    destructor Destroy; override;
    procedure ApplyIDEOptions;

    // Views
    function ViewCount: integer;
    property Views[Index: integer]: TLMsgWndView read GetViews;
    function GetView(aCaption: string; CreateIfNotExist: boolean): TLMsgWndView;
    function FindUnfinishedView: TLMsgWndView;
    procedure DeleteView(View: TLMsgWndView); // free view
    function IndexOfView(View: TLMsgWndView): integer;
    procedure ClearViews(OnlyFinished: boolean); // deletes/frees all views

    // source marks
    procedure CreateMarksForFile(aSynEdit: TSynEdit; aFilename: string;
      DeleteOld: boolean);
    procedure ApplySrcChanges(Changes: TETSingleSrcChanges);
    procedure ApplyMultiSrcChanges(Changes: TETMultiSrcChanges);
    procedure SourceEditorPopup(MarkLine: TSynEditMarkLine;
      const LogicalCaretXY: TPoint);
    procedure SourceEditorHint(MarkLine: TSynEditMarkLine; var HintStr: string);

    // message lines
    procedure SelectMsgLine(Msg: TMessageLine);
    function SelectFirstUrgentMessage(aMinUrgency: TMessageLineUrgency;
      WithSrcPos: boolean): boolean;
    function SelectNextUrgentMessage(aMinUrgency: TMessageLineUrgency;
      WithSrcPos, Downwards: boolean): boolean;
    procedure ClearCustomMessages(const ViewCaption: string=''; const aSrcFilename: string='');
    function AddCustomMessage(TheUrgency: TMessageLineUrgency; Msg: string;
      aFilename: string = ''; LineNumber: integer = 0; Column: integer = 0;
      const ViewCaption: string = CustomViewCaption): TMessageLine;

    property MessagesCtrl: TMessagesCtrl read FMessagesCtrl;
  end;

const
  MessagesMenuRootName = 'Messages';
var
  // Generic menu items
  MsgFindMenuItem: TIDEMenuCommand;
  MsgCopyMenuSection: TIDEMenuSection;
    MsgCopyFilenameMenuItem: TIDEMenuCommand;
    MsgCopyMsgMenuItem: TIDEMenuCommand;
    MsgCopyShownMenuItem: TIDEMenuCommand;
    MsgCopyAllMenuItem: TIDEMenuCommand;
  MsgSaveToFileMenuSection: TIDEMenuSection;
    MsgSaveAllToFileMenuItem: TIDEMenuCommand;
    MsgSaveShownToFileMenuItem: TIDEMenuCommand;
  MsgClearMenuItem: TIDEMenuCommand;
  MsgOptionsMenuItem: TIDEMenuCommand;
  // FPC settings, will be shown always.
  MsgFpcOptionsMenuSection: TIDEMenuSection;
    MsgFilenameStyleMenuSection: TIDEMenuSection;
      MsgFileStyleShortMenuItem: TIDEMenuCommand;
      MsgFileStyleRelativeMenuItem: TIDEMenuCommand;
      MsgFileStyleFullMenuItem: TIDEMenuCommand;
    MsgTranslateMenuItem: TIDEMenuCommand;
    MsgShowIDMenuItem: TIDEMenuCommand;
  // FPC message filters etc., will be hidden for non-FPC messages.
  MsgQuickFixMenuSection: TIDEMenuSection;
  MsgFilterMsgOfTypeMenuItem: TIDEMenuCommand;   // Filter all messages of type
  MsgRemoveCompOptHideMenuSection: TIDEMenuSection;  // Remove hide message
  MsgRemoveMsgTypeFilterMenuSection: TIDEMenuSection;
    MsgRemoveFilterMsgOneTypeMenuSection: TIDEMenuSection; // Remove Filter all messages of type...
    MsgRemoveFilterAllMsgTypesMenuItem: TIDEMenuCommand;
  MsgFilterBelowMenuSection: TIDEMenuSection;  // Filter non-urgent messages
    MsgFilterWarningsMenuItem: TIDEMenuCommand;
    MsgFilterNotesMenuItem: TIDEMenuCommand;
    MsgFilterHintsMenuItem: TIDEMenuCommand;
    MsgFilterVerboseMenuItem: TIDEMenuCommand;
    MsgFilterDebugMenuItem: TIDEMenuCommand;
    MsgFilterNoneMenuItem: TIDEMenuCommand;
  MsgFilterHintsWithoutPosMenuItem: TIDEMenuCommand;
  MsgCustomFilterMenuSection: TIDEMenuSection;
    MsgSelectFilterMenuSection: TIDEMenuSection;
    MsgAddFilterMenuItem: TIDEMenuCommand;
  MsgAboutSection: TIDEMenuSection;
    MsgEditFpcHelpMenuItem: TIDEMenuCommand;
    MsgFpcHelpMenuItem: TIDEMenuCommand;
    MsgAboutToolMenuItem: TIDEMenuCommand;
    MsgOpenToolOptionsMenuItem: TIDEMenuCommand;

procedure RegisterStandardMessagesViewMenuItems;

implementation

const
  cNotALineHint=low(integer);
  MsgWndWrapArrow = #$E2#$86#$B5; // U+21B5 ↵ , marks a wrapped (continued) visual row
  // upper limit of message lines whose wrapped row count is cached
  MsgWndMaxMeasuredLines = 10000;

type
  // search key for the fWrapChunks AVL tree
  PMsgWrapKey = ^TMsgWrapKey;
  TMsgWrapKey = record
    ViewIndex: integer;
    Line: integer;
  end;

function CompareMsgWrapChunks(Item1, Item2: Pointer): integer;
// sort by View.Index, then FirstLine (explicit compares avoid integer overflow)
var
  Chunk1: TWrapChunk absolute Item1;
  Chunk2: TWrapChunk absolute Item2;
  a, b: Integer;
begin
  a:=Chunk1.View.Index;
  b:=Chunk2.View.Index;
  if a>b then
    Result:=1
  else if a<b then
    Result:=-1
  else begin
    a:=Chunk1.FirstLine;
    b:=Chunk2.FirstLine;
    if a>b then
      Result:=1
    else if a<b then
      Result:=-1
    else
      Result:=0;
  end;
end;

function CompareMsgWrapKey(Key, Data: Pointer): integer;
var
  aKey: PMsgWrapKey absolute Key;
  aChunk: TWrapChunk absolute Data;
  a, b: Integer;
begin
  a:=aKey^.ViewIndex;
  b:=aChunk.View.Index;
  if a>b then
    Result:=1
  else if a<b then
    Result:=-1
  else begin
    a:=aKey^.Line;
    b:=aChunk.FirstLine;
    if a>b then
      Result:=1
    else if a<b then
      Result:=-1
    else
      Result:=0;
  end;
end;

function CompareMsgRowBreaksCacheItems(Item1, Item2: Pointer): integer;
// sort by HasIcon, then Text (the cheap compare first)
var
  Cache1: TMsgRowBreaksCacheItem absolute Item1;
  Cache2: TMsgRowBreaksCacheItem absolute Item2;
begin
  if Cache1.HasIcon<>Cache2.HasIcon then begin
    if Cache1.HasIcon then
      Result:=1
    else
      Result:=-1;
  end else
    Result:=CompareStr(Cache1.Text,Cache2.Text);
end;

procedure RegisterStandardMessagesViewMenuItems;
var
  Parent: TIDEMenuSection;
  Root: TIDEMenuSection;
begin
  MessagesMenuRoot:=RegisterIDEMenuRoot(MessagesMenuRootName);
  Root:=MessagesMenuRoot;
  // Generic menu items
  MsgFindMenuItem:=RegisterIDEMenuCommand(Root, 'Find', lisFind);
  MsgCopyMenuSection:=RegisterIDEMenuSection(Root, 'Copy');
    Parent:=MsgCopyMenuSection;
    Parent.ChildrenAsSubMenu:=true;
    Parent.Caption:=lisCopy;
    MsgCopyFilenameMenuItem:=RegisterIDEMenuCommand(Parent, 'Filename',
      lisCopyFileNamesToClipboard);
    MsgCopyMsgMenuItem:=RegisterIDEMenuCommand(Parent, 'Selected',
      lisCopySelectedMessagesToClipboard);
    MsgCopyShownMenuItem:=RegisterIDEMenuCommand(Parent, 'Shown',
      lisCopyAllShownMessagesToClipboard);
    MsgCopyAllMenuItem:=RegisterIDEMenuCommand(Parent, 'All',
      lisCopyAllOriginalMessagesToClipboard);
  MsgSaveToFileMenuSection:=RegisterIDEMenuSection(Root, 'Save');
    Parent:=MsgSaveToFileMenuSection;
    Parent.ChildrenAsSubMenu:=true;
    Parent.Caption:=lisSave;
    MsgSaveShownToFileMenuItem:=RegisterIDEMenuCommand(Parent,
      'Save Shown Messages to File', lisSaveShownMessagesToFile);
    MsgSaveAllToFileMenuItem:=RegisterIDEMenuCommand(Parent,
      'Save All Messages to File', lisSaveAllOriginalMessagesToFile);
  MsgClearMenuItem:=RegisterIDEMenuCommand(Root,'Clear',lisClear);
  MsgOptionsMenuItem:=RegisterIDEMenuCommand(Root,'Options',lisMenuGeneralOptions);
  // FPC settings, will be shown always.
  MsgFpcOptionsMenuSection:=RegisterIDEMenuSection(Root,'Option Section');
    Parent:=MsgFpcOptionsMenuSection;
    Parent.ChildrenAsSubMenu:=true;
    Parent.Caption:=lisFpcMessageOptions;
    MsgFilenameStyleMenuSection:=RegisterIDEMenuSection(Parent,'Filename Styles');
      Parent:=MsgFilenameStyleMenuSection;
      Parent.ChildrenAsSubMenu:=true;
      Parent.Caption:=lisFilenameStyle;
      MsgFileStyleShortMenuItem:=RegisterIDEMenuCommand(Parent,'Short',lisShortNoPath);
      MsgFileStyleRelativeMenuItem:=RegisterIDEMenuCommand(Parent,'Relative',lisRelative);
      MsgFileStyleFullMenuItem:=RegisterIDEMenuCommand(Parent,'Full',lisFull);
    Parent:=MsgFpcOptionsMenuSection;
    // Translate Caption will be updated later.
    MsgTranslateMenuItem:=RegisterIDEMenuCommand(Parent,'Translate','Translate');
    MsgShowIDMenuItem:=RegisterIDEMenuCommand(Parent,'ShowID',lisShowMessageTypeID);
  // FPC message filters etc., will be hidden for non-FPC messages.
  MsgQuickFixMenuSection:=RegisterIDEMenuSection(Root,'Quick Fix');
  MsgFilterMsgOfTypeMenuItem:=RegisterIDEMenuCommand(Root,'FilterMsgOfType',
    lisFilterAllMessagesOfCertainType);
  MsgRemoveCompOptHideMenuSection:=RegisterIDEMenuSection(Root,'RemoveCompOptHideMsg');
    Parent:=MsgRemoveCompOptHideMenuSection;
    Parent.ChildrenAsSubMenu:=true;
    Parent.Caption:=lisRemoveCompilerOptionHideMessage;
  MsgRemoveMsgTypeFilterMenuSection:=RegisterIDEMenuSection(Root,'RemoveMsgTypeFilters');
    Parent:=MsgRemoveMsgTypeFilterMenuSection;
    Parent.ChildrenAsSubMenu:=true;
    Parent.Caption:=lisRemoveMessageTypeFilter;
    MsgRemoveFilterMsgOneTypeMenuSection:=RegisterIDEMenuSection(Parent,'RemoveOneMsgTypeFilterSection');
    MsgRemoveFilterAllMsgTypesMenuItem:=RegisterIDEMenuCommand(Parent,
      'Remove all message type filters', lisRemoveAllMessageTypeFilters);
  MsgFilterBelowMenuSection:=RegisterIDEMenuSection(Root,'Filter Below Section');
    Parent:=MsgFilterBelowMenuSection;
    Parent.ChildrenAsSubMenu:=true;
    Parent.Caption:=lisFilterNonUrgentMessages;
    MsgFilterWarningsMenuItem:=RegisterIDEMenuCommand(Parent, 'Filter Warnings',
      lisFilterWarningsAndBelow);
    MsgFilterWarningsMenuItem.RadioItem:=true;
    MsgFilterWarningsMenuItem.GroupIndex:=2;
    MsgFilterNotesMenuItem:=RegisterIDEMenuCommand(Parent, 'Filter Notes',
      lisFilterNotesAndBelow);
    MsgFilterNotesMenuItem.RadioItem:=true;
    MsgFilterNotesMenuItem.GroupIndex:=2;
    MsgFilterHintsMenuItem:=RegisterIDEMenuCommand(Parent, 'Filter Hints',
      lisFilterHintsAndBelow);
    MsgFilterHintsMenuItem.RadioItem:=true;
    MsgFilterHintsMenuItem.GroupIndex:=2;
    MsgFilterVerboseMenuItem:=RegisterIDEMenuCommand(Parent, 'Filter Verbose Messages',
      lisFilterVerboseMessagesAndBelow);
    MsgFilterVerboseMenuItem.RadioItem:=true;
    MsgFilterVerboseMenuItem.GroupIndex:=2;
    MsgFilterDebugMenuItem:=RegisterIDEMenuCommand(Parent, 'Filter Debug Messages',
      lisFilterDebugMessagesAndBelow);
    MsgFilterDebugMenuItem.RadioItem:=true;
    MsgFilterDebugMenuItem.GroupIndex:=2;
    MsgFilterNoneMenuItem:=RegisterIDEMenuCommand(Parent, 'Filter None, do not'
      +' filter by urgency', lisFilterNoneDoNotFilterByUrgency);
    MsgFilterNoneMenuItem.RadioItem:=true;
    MsgFilterNoneMenuItem.GroupIndex:=2;
  MsgFilterHintsWithoutPosMenuItem:=RegisterIDEMenuCommand(Root,
      'Filter Hints without Source Position', lisFilterHintsWithoutSourcePosition);
  MsgCustomFilterMenuSection:=RegisterIDEMenuSection(Root,'Custom Filter Section');
    Parent:=MsgCustomFilterMenuSection;
    Parent.ChildrenAsSubMenu:=true;
    Parent.Caption:=lisCustomFilterSettings;
    MsgSelectFilterMenuSection:=RegisterIDEMenuSection(Parent,'Filters');
    MsgAddFilterMenuItem:=RegisterIDEMenuCommand(Parent,'Add Filter',lisAddFilter);
  MsgAboutSection:=RegisterIDEMenuSection(Root,'About');
    Parent:=MsgAboutSection;
    MsgEditFpcHelpMenuItem:=RegisterIDEMenuCommand(Parent,'Edit help for messages',lisEditFpcMessageHelp);
    MsgFpcHelpMenuItem:=RegisterIDEMenuCommand(Parent,'Help for this message',lisHelp);
    MsgAboutToolMenuItem:=RegisterIDEMenuCommand(Parent, 'About', lisAbout);
    MsgOpenToolOptionsMenuItem:=RegisterIDEMenuCommand(Parent, 'Open Tool Options',
      lisOpenToolOptions);
end;

{$R *.lfm}

function GetStats(Lines: TMessageLines): string;
var
  ErrCnt, WarnCnt, HintCnt: Integer;
  c: TMessageLineUrgency;
begin
  Result:='';
  ErrCnt:=0;
  WarnCnt:=0;
  HintCnt:=0;
  for c:=Low(Lines.UrgencyCounts) to high(Lines.UrgencyCounts) do begin
    //debugln(['GetStats cat=',dbgs(c),' count=',Lines.UrgencyCounts[c]]);
    if c>=mluError then
      inc(ErrCnt,Lines.UrgencyCounts[c])
    else if c=mluWarning then
      inc(WarnCnt,Lines.UrgencyCounts[c])
    else if c in [mluHint,mluNote] then
      inc(HintCnt,Lines.UrgencyCounts[c]);
  end;
  if ErrCnt>0 then
    Result+=Format(lisErrors2, [IntToStr(ErrCnt)]);
  if WarnCnt>0 then
    Result+=Format(lisWarnings, [IntToStr(WarnCnt)]);
  if HintCnt>0 then
    Result+=Format(lisHints, [IntToStr(HintCnt)]);
end;

{ TLMsgWndView }

constructor TLMsgWndView.Create(AOwner: TComponent);
begin
  fMessageLineClass:=TLMsgViewLine;
  FIndex:=-1;
  inherited Create(AOwner);
  Lines.OnMarksFixed:=@MarksFixed;
  FViewFilter:=TLMsgViewFilter.Create;
  FPendingChanges:=TETMultiSrcChanges.Create(nil);
  FSelectedLines:=TIntegerList.Create;
end;

destructor TLMsgWndView.Destroy;
begin
  inherited Destroy;
  FreeAndNil(FSelectedLines);
  FreeAndNil(FPendingChanges);
  FreeAndNil(FViewFilter);
end;

function TLMsgWndView.GetHeaderText: string;
begin
  Result:=Caption;
  if Result='' then
    Result:=lisMenuViewMessages;
  if SummaryMsg<>'' then
    Result+=': '+SummaryMsg;
  if mcoShowStats in Control.Options then begin
    Result+=GetStats(Lines);
  end;
end;

function TLMsgWndView.GetSelLineFirst: integer;
// Return the first selected line number.
begin
  if FSelectedLines.Count>0 then
    Result:=FSelectedLines[0]
  else
    Result:=-1;   // No selection.
end;

function TLMsgWndView.GetSelLineLast: integer;
// Return the last selected line number.
begin
  if FSelectedLines.Count>0 then
    Result:=FSelectedLines.Last
  else
    Result:=-1;   // No selection.
end;

procedure TLMsgWndView.MarksFixed(ListOfTMessageLine: TFPList);
var
  i, j: Integer;
  ViewLine, WorkerMsg: TMessageLine;
begin
  //debugln(['TLMsgWndView.OnMarksFixed START ',ListOfTMessageLine.Count]);
  // apply marks to WorkerMessages
  if Tool<>nil then begin
    Tool.EnterCriticalSection;
    try
      for i:=0 to ListOfTMessageLine.Count-1 do begin
        ViewLine:=TMessageLine(ListOfTMessageLine[i]);
        j:=Tool.WorkerMessages.IndexOfOutputIndex(ViewLine.OutputIndex);
        if j<0 then continue;
        WorkerMsg:=Tool.WorkerMessages[j];
        WorkerMsg.Flags:=ViewLine.Flags;
        //debugln(['TLMsgWndView.OnMarksFixed j=',j,' ',dbgs(WorkerMsg.Flags),' ',dbgs(Pointer(WorkerMsg)),' WorkerMsg.OutputIndex=',WorkerMsg.OutputIndex,' ViewLine.OutputIndex=',ViewLine.OutputIndex]);
      end;
    finally
      Tool.LeaveCriticalSection;
    end;
  end;

  // delete messages from view
  for i:=ListOfTMessageLine.Count-1 downto 0 do begin
    ViewLine:=TMessageLine(ListOfTMessageLine[i]);
    Lines.Delete(ViewLine);
  end;
  ListOfTMessageLine.Clear;

  // update control
  Control.UpdateScrollBar(true);
  Control.Invalidate;
end;

procedure TLMsgWndView.SetToolState(AValue: TLMVToolState);
begin
  if ToolState=AValue then Exit;
  inherited;
  Control.Invalidate;
end;

procedure TLMsgWndView.SetViewFilter(AValue: TLMsgViewFilter);
begin
  FViewFilter.Assign(AValue);
end;

procedure TLMsgWndView.SetSelLineFirst(AValue: integer);
// Select the given line, clear possibly existing selections.
begin
  Assert(AValue>=-1, 'TMessagesCtrl.SetSelectedLine: AValue < -1.');
  AValue:=Min(AValue, GetShownLineCount(false,true)-1);
  if (FSelectedLines.Count>0) and (FSelectedLines[0]=AValue) then begin
    //DebugLn(['TLMsgWndView.SetSelectedLine: Value ', AValue, ' already selected.']);
    Exit;
  end;
  FSelectedLines.Count:=1;    // One line.
  FSelectedLines[0]:=AValue;
end;

procedure TLMsgWndView.ClearSelection;
begin
  FSelectedLines.Clear;
end;

procedure TLMsgWndView.ExtendSelection(LineNumber: integer);
var
  i: Integer;
  Empty: Boolean;
begin
  Empty:=FSelectedLines.Count=0;
  FSelectedLines.Count:=1; // Delete possible earlier selections except first one.
  if Empty then
    FSelectedLines[0]:=LineNumber  // No earlier selection.
  else if LineNumber<FSelectedLines[0] then
    for i:=FSelectedLines[0]-1 downto LineNumber do
      FSelectedLines.Add(i)
  else if LineNumber>FSelectedLines[0] then
    for i:=FSelectedLines[0]+1 to LineNumber do
      FSelectedLines.Add(i);
  // if LineNumber=FSelectedLines[0] then do nothing.
end;

procedure TLMsgWndView.ExtendSelByOffset(Offset: integer);
var
  LineNro: Integer;
begin
  Assert(Offset<>0, 'TMessagesCtrl.ExtendSelByOffset: Offset=0');
  if ( (Offset<0) and (SelLineLast=-1) )
  or ( (Offset>0) and (SelLineLast=Lines.Count-1) ) then
  begin
    {$IFDEF VerboseMsgCtrlSelection}
    debugln(['TMessagesCtrl.ExtendSelByOffset: Cannot extend more. Offset=', Offset,
             ', Last=', FSelectedLines.Last]);
    {$ENDIF}
    Exit;
  end;
  LineNro:=SelLineLast+Offset;            // Cursor + offset.
  if LineNro<-1 then
    LineNro:=-1
  else if LineNro>=Lines.Count then
    LineNro:=Lines.Count-1;
  ExtendSelection(LineNro);
end;

procedure TLMsgWndView.SelectAll(Forward: boolean);
var
  i: Integer;
begin
  FSelectedLines.Clear;
  if Forward then
    for i:=-1 to Lines.Count-1 do
      FSelectedLines.Add(i)
  else
    for i:=Lines.Count-1 downto -1 do
      FSelectedLines.Add(i);
end;

procedure TLMsgWndView.SelectUptoLine(LineNumber: integer; Forward: boolean);
var
  i: Integer;
begin
  FSelectedLines.Clear;
  if Forward then
    for i:=Lines.Count-1 downto LineNumber do
      FSelectedLines.Add(i)
  else
    for i:=Lines.Count-1 to LineNumber do
      FSelectedLines.Add(i);
end;

procedure TLMsgWndView.ToggleCursorLine(CursorLine: integer);
var
  i: Integer;
begin
  if FSelectedLines.Count=0 then
    i:=-1
  else
    i:=FSelectedLines.IndexOf(CursorLine);
  if i=-1 then
    FSelectedLines.Add(CursorLine)
  else
    FSelectedLines.Delete(i);
end;

procedure TLMsgWndView.ToggleSelectedLine(LineNumber: integer);
var
  i: Integer;
begin
  if FSelectedLines.Count=0 then
    i:=-1
  else
    i:=FSelectedLines.IndexOf(LineNumber);
  if i=-1 then
    FSelectedLines.Add(LineNumber)
  else
    FSelectedLines.Delete(i);
end;

procedure TLMsgWndView.FetchAllPending;
var
  OldLineCount: Integer;
  i: Integer;
  OldUpdateSortedSrcPos: Boolean;
  MsgLine: TMessageLine;
  Line: Integer;
  Col: Integer;
begin
  OldLineCount:=Lines.Count;
  inherited FetchAllPending;
  if OldLineCount=Lines.Count then exit;

  // apply pending src changes
  OldUpdateSortedSrcPos:=Lines.UpdateSortedSrcPos;
  if FPendingChanges.Count>0 then begin
    Lines.UpdateSortedSrcPos:=false;
    try
      for i:=OldLineCount to Lines.Count-1 do begin
        MsgLine:=Lines[i];
        //debugln(['TLMsgWndView.FetchAllPending ',i,' ',MsgLine.Msg]);
        Line:=MsgLine.Line;
        Col:=MsgLine.Column;
        FPendingChanges.AdaptCaret(MsgLine.GetFullFilename,Line,Col,
          mlfLeftToken in MsgLine.Flags);
        MsgLine.SetSourcePosition(MsgLine.Filename,Line,Col);
      end;
    finally
      Lines.UpdateSortedSrcPos:=OldUpdateSortedSrcPos;
    end;
  end;
end;

procedure TLMsgWndView.ToolExited;
var
  ErrCount: Integer;
  u: TMessageLineUrgency;
  MsgLine: TMessageLine;
  i: Integer;
  StartLine: Integer;
  sl: TStringList;
begin
  inherited ToolExited;
  if Tool.Terminated then begin
    ToolState:=lmvtsFailed;
  end else if (ExitStatus<>0) or (ExitCode<>0) then begin
    // tool stopped with errors
    ErrCount:=0;
    EnterCriticalSection;
    try
      for u:=mluError to high(TMessageLineUrgency) do
        inc(ErrCount,Lines.UrgencyCounts[u]+PendingLines.UrgencyCounts[u]);
    finally
      LeaveCriticalSection;
    end;
    if ErrCount=0 then begin
      // parser did not add an error message
      // => add an error message
      // add up the last 100 lines of output with panic urgency
      Tool.EnterCriticalSection; // Note: always lock Tool *before* View
      try
        EnterCriticalSection;
        try
          StartLine:=Max(0,Tool.WorkerOutput.Count-100);
          if PendingLines.Count>0 then
            StartLine:=Max(StartLine,PendingLines[PendingLines.Count-1].OutputIndex+1);
          if Lines.Count>0 then
            StartLine:=Max(StartLine,Lines[Lines.Count-1].OutputIndex+1);
          for i:=StartLine to Tool.WorkerOutput.Count-1 do
          begin
            MsgLine:=PendingLines.CreateLine(-1);
            MsgLine.Msg:=Tool.WorkerOutput[i];
            MsgLine.Urgency:=mluPanic;
            PendingLines.Add(MsgLine);
          end;
          MsgLine:=PendingLines.CreateLine(-1);
          MsgLine.Urgency:=mluPanic;
          if ExitCode<>0 then
            MsgLine.Msg:=Format(lisToolStoppedWithExitCodeUseContextMenuToGetMoreInfo,
                                [IntToStr(ExitCode)])
          else
            MsgLine.Msg:=Format(lisToolStoppedWithExitStatusUseContextMenuToGetMoreInfo,
                                [IntToStr(ExitStatus)]);
          PendingLines.Add(MsgLine);
        finally
          LeaveCriticalSection;
        end;
      finally
        Tool.LeaveCriticalSection;
      end;
    end;
    ToolState:=lmvtsFailed;
  end else if Tool.ErrorMessage<>'' then begin
    // error executing the tool
    EnterCriticalSection;
    try
      sl:=TStringList.Create;
      try
        sl.Text:=Tool.ErrorMessage;
        for i:=0 to sl.Count-1 do begin
          if sl[i]='' then continue;
          MsgLine:=PendingLines.CreateLine(-1);
          MsgLine.Urgency:=mluPanic;
          MsgLine.Msg:=Format(lisInternalError, [sl[i]]);
          PendingLines.Add(MsgLine);
          if EnvironmentGuiOpts.MsgViewShowAutomatically=mwsaError then
            LazarusIDE.DoShowMessagesView;
        end;
      finally
        sl.Free;
      end;
    finally
      LeaveCriticalSection;
    end;
    ToolState:=lmvtsFailed;
  end else
    ToolState:=lmvtsSuccess;
end;

procedure TLMsgWndView.CallOnChangedInMainThread(Data: PtrInt);
begin
  FAsyncQueued:=false;
  if csDestroying in ComponentState then exit;
  if Assigned(OnChanged) then
    OnChanged(Self);
end;

function TLMsgWndView.AsHintString(const aHintLastLine: integer): string;
var
  MsgLine: TMessageLine;
  s: string;
begin
  Result := '';
  if Self=nil then Exit;
  MsgLine := nil;
  if aHintLastLine<0 then
    Result := GetHeaderText
  else if aHintLastLine < Lines.Count then
    MsgLine := Lines[aHintLastLine]
  else
    MsgLine := ProgressLine;
  if MsgLine<>nil then begin
    Result := Control.GetLineText(MsgLine);
    s := ExternalToolList.GetMsgHint(MsgLine.SubTool, MsgLine.MsgID);
    if s<>'' then
      Result += LineEnding+LineEnding + s;
  end;
end;

procedure TLMsgWndView.QueueAsyncOnChanged;
begin
  if FAsyncQueued then exit;
  FAsyncQueued:=true;
  if Application<>nil then
    Application.QueueAsyncCall(@CallOnChangedInMainThread,0);
end;

procedure TLMsgWndView.RemoveAsyncOnChanged;
begin
  if not FAsyncQueued then exit;
  FAsyncQueued:=false;
  if Application<>nil then
    Application.RemoveAsyncCalls(Self);
end;

function TLMsgWndView.LineFits(Line: TMessageLine): boolean;
begin
  if FViewFilter<>nil then
    Result:=FViewFilter.LineFits(Line)
  else
    Result:=inherited LineFits(Line);
end;

function TLMsgWndView.HasContent: boolean;
begin
  Result:=GetShownLineCount(true,true)>0;
end;

function TLMsgWndView.GetShownLineCount(WithHeader, WithProgressLine: boolean): integer;
begin
  Result:=Lines.Count;
  // the header is only shown if there SummaryMsg<>'' or ProgressLine.Msg<>'' or Lines.Count>0
  if ProgressLine.Msg<>'' then begin
    if WithHeader then
      inc(Result);
    if WithProgressLine then
      inc(Result);
  end else if Caption<>'' then begin
    if WithHeader then
      inc(Result);
  end else if (Result>0) and WithHeader then
    inc(Result);
end;

procedure TLMsgWndView.RebuildLines;
// called by main thread
var
  i: Integer;
  SrcMsg: TMessageLine;
  NewProgressLine: TMessageLine;
  NewMsg: TMessageLine;
  Line: Integer;
  Col: Integer;
begin
  if Tool=nil then exit;
  Tool.EnterCriticalSection; // lock Tool before View
  try
    EnterCriticalSection;
    try
      ClearLines;
      NewProgressLine:=nil;
      for i:=0 to Tool.WorkerMessages.Count-1 do begin
        SrcMsg:=Tool.WorkerMessages[i];
        //if Pos('"db"',SrcMsg.Msg)>0 then
         // debugln(['TLMsgWndView.RebuildLines i=',i,' Msg="',SrcMsg.Msg,'" Fits=',LineFits(SrcMsg),' ',dbgs(SrcMsg.Flags),' ',SrcMsg.OutputIndex]);
        if LineFits(SrcMsg) then begin
          NewProgressLine:=nil;
          NewMsg:=Lines.CreateLine(-1);
          NewMsg.Assign(SrcMsg);
          // adapt line,col due to src changes
          Line:=NewMsg.Line;
          Col:=NewMsg.Column;
          FPendingChanges.AdaptCaret(NewMsg.GetFullFilename,Line,Col,
                                     mlfLeftToken in NewMsg.Flags);
          NewMsg.SetSourcePosition(NewMsg.Filename,Line,Col);
          //debugln(['TLMsgWndView.RebuildLines NewMsg=',Lines.Count,'="',NewMsg.Msg,'"']);
          Lines.Add(NewMsg);
        end else begin
          NewProgressLine:=SrcMsg;
        end;
      end;
      FLastWorkerMessageCount:=Tool.WorkerMessages.Count-1;
      if (NewProgressLine<>nil) and Running then begin
        ProgressLine.Assign(NewProgressLine);
      end
      else if ProgressLine.Msg<>'' then begin
        ProgressLine.Clear;
      end;
    finally
      LeaveCriticalSection;
    end;
  finally
    Tool.LeaveCriticalSection;
  end;
end;

function TLMsgWndView.ApplySrcChanges(Changes: TETSingleSrcChanges): boolean;

  function ApplyChanges(CurChanges: TETSingleSrcChanges;
    CurLines: TMessageLines): boolean;
  var
    FromY: integer;
    MaxY: integer;
    LineDiffBehindMaxY: integer;
    ToY: Integer;
    MsgLine: TMessageLine;
    Line: Integer;
    Col: Integer;
    OldUpdateSortedSrcPos: Boolean;
  begin
    Result:=false;
    if CurChanges.First=nil then exit;
    CurChanges.GetRange(FromY,MaxY,LineDiffBehindMaxY);
    if LineDiffBehindMaxY=0 then
      ToY:=MaxY
    else
      ToY:=High(Integer);
    OldUpdateSortedSrcPos:=Lines.UpdateSortedSrcPos;
    CurLines.UpdateSortedSrcPos:=false;
    try
      {if CurLines=Lines then begin
        debugln(['ApplyChanges MinY=',FromY,' MaxY=',MaxY,' LineDiffBehindMaxY=',LineDiffBehindMaxY]);
        CurChanges.WriteDebugReport('Changes:');
      end;}
      for MsgLine in CurLines.EnumerateFile(CurChanges.Filename,FromY,ToY)
      do begin
        Line:=MsgLine.Line;
        Col:=MsgLine.Column;
        if Line>MaxY then
          inc(Line,LineDiffBehindMaxY)
        else
          CurChanges.AdaptCaret(Line,Col,mlfLeftToken in MsgLine.Flags);
        //if CurLines=Lines then
        //  debugln(['ApplyChanges ',MsgLine.Msg,' Old=',MsgLine.Line,',',MsgLine.Column,' New=',Line,',',Col]);

        if (Line=MsgLine.Line) and (MsgLine.Column=Col) then continue;
        MsgLine.SetSourcePosition(MsgLine.Filename,Line,Col);
        Result:=true;
      end;
    finally
      CurLines.UpdateSortedSrcPos:=OldUpdateSortedSrcPos;
    end;
  end;

var
  Queue: TETSingleSrcChanges;
  Change: TETSrcChange;
  Node: TAvlTreeNode;
  aFilename: String;
begin
  Result:=false;
  //debugln(['TLMsgWndView.ApplySrcChanges START ',Changes.Filename,' ',Changes.First<>nil]);
  // check if there are changes
  if Changes.First=nil then exit;
  aFilename:=Changes.Filename;
  if aFilename='' then exit;

  // update visible lines
  Result:=ApplyChanges(Changes,Lines);

  // update pending lines
  if Tool<>nil then begin
    Tool.EnterCriticalSection; // lock Tool before View
    try
      EnterCriticalSection;
      try
        Queue:=PendingChanges.GetChanges(aFilename,true);
        Change:=Changes.First;
        while Change<>nil do begin
          Queue.Add(Change.Action,Change.FromPos,Change.ToPos);
          Change:=Change.Next;
        end;
        if not Running then begin
          // apply all pending changes to Tool.WorkerMessages
          Node:=PendingChanges.AllChanges.FindLowest;
          while Node<>nil do begin
            ApplyChanges(TETSingleSrcChanges(Node.Data),Tool.WorkerMessages);
            Node:=Node.Successor;
          end;
          PendingChanges.Clear;
        end;
      finally
        LeaveCriticalSection;
      end;
    finally
      Tool.LeaveCriticalSection;
    end;
  end;
end;

{ TMsgCtrlUrgencyStyle }

procedure TMsgCtrlUrgencyStyle.SetColor(AValue: TColor);
begin
  if FColor=AValue then Exit;
  FColor:=AValue;
  Changed;
end;

procedure TMsgCtrlUrgencyStyle.SetImageIndex(AValue: integer);
begin
  if FImageIndex=AValue then Exit;
  FImageIndex:=AValue;
  Changed;
end;

procedure TMsgCtrlUrgencyStyle.SetTranslated(AValue: string);
begin
  if FTranslated=AValue then Exit;
  FTranslated:=AValue;
  Changed;
end;

procedure TMsgCtrlUrgencyStyle.Changed;
begin
  Control.Invalidate;
end;

constructor TMsgCtrlUrgencyStyle.Create(AControl: TMessagesCtrl;
  TheUrgency: TMessageLineUrgency);
begin
  FControl:=AControl;
  fUrgency:=TheUrgency;
  FImageIndex:=-1;
  FColor:=clDefault;
end;

function TMsgCtrlUrgencyStyle.Equals(Obj: TObject): boolean;
var
  Src: TMsgCtrlUrgencyStyle;
begin
  if Obj is TMsgCtrlUrgencyStyle then begin
    Src:=TMsgCtrlUrgencyStyle(Obj);
    Result:=(ImageIndex=Src.ImageIndex)
        and (Color=Src.Color)
        and (Translated=Src.Translated);
  end else
    Result:=inherited Equals(Obj);
end;

procedure TMsgCtrlUrgencyStyle.Assign(Src: TMsgCtrlUrgencyStyle);
begin
  if Equals(Src) then exit;
  fImageIndex:=Src.ImageIndex;
  fColor:=Src.Color;
  fTranslated:=Src.Translated;
  Changed;
end;

procedure TMsgCtrlUrgencyStyle.SetValues(TheTranslated: string;
  TheImageIndex: integer; TheColor: TColor);
begin
  Translated:=TheTranslated;
  ImageIndex:=TheImageIndex;
  Color:=TheColor;
end;

{ TMessagesCtrl }

constructor TMessagesCtrl.Create(AOwner: TComponent);
var
  u: TMessageLineUrgency;
begin
  inherited Create(AOwner);
  ControlStyle:=ControlStyle-[csCaptureMouse]+[csReflector];
  FOptions:=MCDefaultOptions;
  Filters.OnChanged:=@FilterChanged;
  FActiveFilter:=Filters[0];
  FViews:=TFPList.Create;
  FWordWrap:=true;
  fWrapChunks:=TAVLTree.Create(@CompareMsgWrapChunks);
  fRowBreaksCache:=TAVLTree.Create(@CompareMsgRowBreaksCacheItems);
  fRowBreaksSearchItem:=TMsgRowBreaksCacheItem.Create;
  FUpdateTimer:=TTimer.Create(Self);
  FUpdateTimer.Name:='MsgUpdateTimer';
  FUpdateTimer.Interval:=200;
  FUpdateTimer.OnTimer:=@MsgUpdateTimerTimer;
  FItemHeight:=20;
  FHintLast.LineNumber:=cNotALineHint;
  BorderWidth:=1;
  BorderStyle := bsSingle;
  BorderSpacing.Bottom := 1;
  fBackgroundColor:=MsgWndDefBackgroundColor;
  FHeaderBackground[lmvtsRunning]:=MsgWndDefHeaderBackgroundRunning;
  FHeaderBackground[lmvtsSuccess]:=MsgWndDefHeaderBackgroundSuccess;
  FHeaderBackground[lmvtsFailed]:=MsgWndDefHeaderBackgroundFailed;
  FTextColor:=MsgWndDefTextColor;
  TabStop:=True;
  ParentColor:=False;
  FImageChangeLink:=TChangeLink.Create;
  FImageChangeLink.OnChange:=@ImageListChange;
  for u:=Low(TMessageLineUrgency) to high(TMessageLineUrgency) do
    fUrgencyStyles[u]:=TMsgCtrlUrgencyStyle.Create(Self,u);
  ShowHint:=true;
  OnMouseMove:=@MsgCtrlMouseMove;
  OnShowHint:=@MsgCtrlShowHint;
end;

destructor TMessagesCtrl.Destroy;
var
  u: TMessageLineUrgency;
begin
  IdleConnected:=false;
  Images:=nil;
  ClearViews(false);
  FreeAndNil(FViews);
  if fWrapChunks<>nil then begin
    fWrapChunks.FreeAndClear;
    FreeAndNil(fWrapChunks);
  end;
  ClearRowBreaksCache;
  FreeAndNil(fRowBreaksCache);
  FreeAndNil(fRowBreaksSearchItem);
  FreeAndNil(FUpdateTimer);
  FreeAndNil(FImageChangeLink);
  for u:=Low(TMessageLineUrgency) to high(TMessageLineUrgency) do
    FreeAndNil(fUrgencyStyles[u]);
  inherited Destroy;
end;

// inline
function TMessagesCtrl.ViewCount: integer;
begin
  Result:=FViews.Count;
end;

// inline
function TMessagesCtrl.Filters: TLMsgViewFilters;
begin
  Result:=EnvironmentGuiOpts.MsgViewFilters;
end;

// inline
function TMessagesCtrl.GetActiveFilter: TLMsgViewFilter;
begin
  Result:=Filters.ActiveFilter;
end;

// inline
procedure TMessagesCtrl.SetActiveFilter(AValue: TLMsgViewFilter);
begin
  Filters.ActiveFilter:=AValue;
end;

function TMessagesCtrl.GetViews(Index: integer): TLMsgWndView;
begin
  if (Index<0) or (Index>=ViewCount) then
    raise Exception.Create('TMessagesCtrl.GetViews '+IntToStr(Index)+' out of bounds '+IntToStr(ViewCount));
  Result:=TLMsgWndView(FViews[Index]);
end;

procedure TMessagesCtrl.UpdateViewIndices;
var
  i: Integer;
begin
  for i:=0 to FViews.Count-1 do
    TLMsgWndView(FViews[i]).FIndex:=i;
end;

procedure TMessagesCtrl.ViewChanged(Sender: TObject);
var
  AllViewsStopped: Boolean;
  i: Integer;
begin
  for i:=0 to ViewCount-1 do begin
    if Views[i].Running then begin
      // the views may change many times
      // reduce the update of the control to a few per second by using a timer
      fSomeViewsRunning:=true;
      FUpdateTimer.Enabled:=true;
      exit;
    end;
  end;
  // no views are running
  // The variable fSomeViewsRunning contains the last state
  // if fSomeViewsRunning was true, then all views have stopped
  AllViewsStopped:=fSomeViewsRunning;
  fSomeViewsRunning:=false;
  // no views running => update immediately
  FetchNewMessages;

  if AllViewsStopped then
    DoAllViewsStopped;
end;

procedure TMessagesCtrl.FetchNewMessages;
// called when new messages are available from the worker threads
// calls Views to fetch and filter new messages
// scrolls to new message
var
  i: Integer;
begin
  if csDestroying in ComponentState then exit;
  BeginUpdate;
  try
    for i:=0 to ViewCount-1 do
      FetchNewMessages(Views[i]);
  finally
    EndUpdate;
  end;
  UpdateScrollBar(true);
  CheckFirstFailedView;
  NotifyMsgCountsChanged;
end;

function TMessagesCtrl.FetchNewMessages(View: TLMsgWndView): boolean;
var
  OldLineCount: Integer;
  i: Integer;
  OtherView: TLMsgWndView;
  MaxY: Integer;
  y: Integer;
begin
  Result:=false;
  if csDestroying in ComponentState then exit;
  if IndexOfView(View)<0 then exit;

  OldLineCount:=View.Lines.Count;
  if not View.ApplyPending then
    exit; // no new lines
  Result:=true;
  CreateSourceMarks(View,OldLineCount);
  UpdateScrollBar(true);
  Invalidate;

  // auto scroll
  if fAutoScrollStopped then
    exit; // a tool has failed -> keep the error visible, the user can scroll
  if FTextCursorPoint.View<>nil then
    exit; // user has selected a non progress line -> do not auto scroll

  for i:=0 to ViewCount-1 do
  begin
    OtherView:=Views[i];
    if OtherView=View then break;
    if OtherView.Running then begin
      // there is still a prior View running
      // -> keep the last line of the other View visible
      // Note: GetLineTop needs a line number: -1=header, Lines.Count=progress line
      EnsureWrapWindows;
      MaxY:=GetLineTop(OtherView,OtherView.GetShownLineCount(false,true)-1,false);
      y:=GetLineTop(View,View.GetShownLineCount(false,true)-1,false);
      ScrollTop:=Min(MaxY,y);
      exit;
    end;
  end;
  // scroll to last line
  ScrollToLine(View,View.GetShownLineCount(false,true)-1,true);
end;

function TMessagesCtrl.AllMessagesAsString(OnlyShown: boolean): String;
var
  Tool: TAbstractExternalTool;
  View: TLMsgWndView;
  i, j: Integer;
begin
  Result:='';
  for i:=0 to ViewCount-1 do begin
    View:=Views[i];
    if OnlyShown or (View.Tool=nil) then begin
      // save shown messages
      if not View.HasContent then continue;
      Result+=View.GetHeaderText+LineEnding;
      for j:=0 to View.Lines.Count-1 do
        Result+=GetLineText(View.Lines[j])+LineEnding;
    end else begin
      // save raw data
      if View.Running then continue;
      Tool:=View.Tool;
      Tool.EnterCriticalSection;
      try
        for j:=0 to Tool.WorkerOutput.Count-1 do
          Result+=Tool.WorkerOutput[j]+LineEnding;
      finally
        Tool.LeaveCriticalSection;
      end;
    end;
  end;
end;

procedure TMessagesCtrl.CopyAllToClipboard(OnlyShown: boolean);
var
  s, Msg: String;
begin
  s:=AllMessagesAsString(OnlyShown);
  if length(s)>1000000 then begin
    if length(s)<10000 then
      Msg:=Format(lisByte, [IntToStr(length(s))])
    else if Length(s)<10000000 then
      Msg:=Format(lisKB, [IntToStr(length(s) div 1000)])
    else
      Msg:=Format(lisMB, [IntToStr(length(s) div 1000)]);
    if IDEMessageDialog(lisCCOWarningCaption, Format(
      lisThisWillPutALotOfTextOnTheClipboardProceed, [Msg, #13]),
      mtConfirmation,[mbYes,mbNo])<>mrYes then exit;
  end;
  Clipboard.AsText:=s;
end;

procedure TMessagesCtrl.CopySelectedToClipboard(OnlyFilename: boolean);
var
  View: TLMsgWndView;
  Line: TMessageLine;
  OrderedSelection: TIntegerList;
  i, ViewInd, LineNumber: Integer;
  Txt: String;
begin
  Txt:='';
  OrderedSelection:=TIntegerList.Create;
  try
    for ViewInd:=0 to ViewCount-1 do begin
      View:=Views[ViewInd];
      OrderedSelection.Clear;
      // The initially selected line is first in the list. The list is not sorted.
      // Here we need the line numbers sorted.
      OrderedSelection.Assign(View.FSelectedLines);
      OrderedSelection.Sort;
      for i:=0 to OrderedSelection.Count-1 do begin
        LineNumber:=OrderedSelection[i];
        Assert(LineNumber<=View.Lines.Count, 'TMessagesFrame.CopyMsgToClipboard: LineNumber is too big.');
        if LineNumber=-1 then begin
          if OnlyFilename then
            Txt+=rsResourceFileName
          else
            Txt+=View.GetHeaderText;               // header
        end
        else begin
          if LineNumber=View.Lines.Count then
            Line:=View.ProgressLine                // progress line
          else
            Line:=View.Lines[LineNumber];          // normal messages
          if OnlyFilename then
            Txt+=Line.Filename
          else
            Txt+=GetLineText(Line);
        end;
        Txt+=LineEnding;
      end;
    end;
  finally
    OrderedSelection.Free;
  end;
  Clipboard.AsText:=Txt;
end;

procedure TMessagesCtrl.MsgUpdateTimerTimer(Sender: TObject);
begin
  FUpdateTimer.Enabled:=false;
  FetchNewMessages;
end;

function TMessagesCtrl.OptionToggle(Opt: TMsgCtrlOption): boolean;
begin
  if Opt in Options then
    Options:=Options-[Opt]
  else
    Options:=Options+[Opt];
  Result:=Opt in Options;
end;

procedure TMessagesCtrl.SaveToFile(OnlyShown: boolean);
var
  Dlg: TSaveDialog;
  Filename, s: String;
  fs: TFileStream;
begin
  Dlg:=IDESaveDialogClass.Create(nil);
  try
    Dlg.Title:=lisSaveMessages;
    Dlg.FileName:='messages.txt';
    Dlg.Options:=Dlg.Options+[ofPathMustExist,ofCreatePrompt];
    InitIDEFileDialog(Dlg);
    if not Dlg.Execute then exit;
    Filename:=TrimAndExpandFilename(Dlg.FileName);
    if DirPathExistsCached(Filename) then exit;
    s:=AllMessagesAsString(OnlyShown);
    try
      fs:=TFileStream.Create(Filename,fmCreate);
      try
        if s<>'' then
          fs.Write(s[1],length(s));
      finally
        fs.Free;
      end;
    except
      on E: Exception do begin
        IDEMessageDialog(lisWriteError, Format(lisUnableToWriteFile2, [Filename]),
          mtError, [mbCancel]);
      end;
    end;
  finally
    StoreIDEFileDialog(Dlg);
    Dlg.Free;
  end;
end;

procedure TMessagesCtrl.SetBackgroundColor(AValue: TColor);
begin
  if FBackgroundColor=AValue then Exit;
  FBackgroundColor:=AValue;
  Invalidate;
end;

procedure TMessagesCtrl.SetFilenameStyle(AValue: TMsgWndFileNameStyle);
begin
  if FFilenameStyle=AValue then Exit;
  FFilenameStyle:=AValue;
  // the filename length changes -> re-wrap and re-measure
  UpdateScrollBar(true);
  Invalidate;
end;

procedure TMessagesCtrl.SetFileStyleByMenuCmd(Cmd: TIDEMenuCommand);
begin
  if Cmd=MsgFileStyleShortMenuItem then
    FilenameStyle:=mwfsShort
  else if Cmd=MsgFileStyleRelativeMenuItem then
    FilenameStyle:=mwfsRelative
  else if Cmd=MsgFileStyleFullMenuItem then
    FilenameStyle:=mwfsFull;
  EnvironmentGuiOpts.MsgViewFilenameStyle:=FilenameStyle;
end;

procedure TMessagesCtrl.SetHeaderBackground(aToolState: TLMVToolState;
  AValue: TColor);
begin
  if FHeaderBackground[aToolState]=AValue then exit;
  FHeaderBackground[aToolState]:=AValue;
  Invalidate;
end;

procedure TMessagesCtrl.SetIdleConnected(AValue: boolean);
begin
  if FIdleConnected=AValue then Exit;
  FIdleConnected:=AValue;
  if IdleConnected then
    Application.AddOnIdleHandler(@OnIdle)
  else
    Application.RemoveOnIdleHandler(@OnIdle);
end;

procedure TMessagesCtrl.SetImages(AValue: TCustomImageList);
begin
  if FImages=AValue then Exit;
  if Images <> nil then
    Images.UnRegisterChanges(FImageChangeLink);
  FImages:=AValue;
  if Images <> nil then begin
    Images.RegisterChanges(FImageChangeLink);
    Images.FreeNotification(Self);
    if ItemHeight<Images.Height+2 then
      ItemHeight:=Images.Height+2;
  end;
  // icon width affects the wrapping of message lines
  UpdateScrollBar(true);
  Invalidate;
end;

procedure TMessagesCtrl.SetItemHeight(AValue: integer);
begin
  AValue:=Max(5,AValue);
  if FItemHeight=AValue then Exit;
  FItemHeight:=AValue;
  UpdateScrollBar(true);
  Invalidate;
end;

procedure TMessagesCtrl.SetOptions(NewOptions: TMsgCtrlOptions);
var
  ChangedOptions: TMsgCtrlOptions;
begin
  if FOptions=NewOptions then Exit;
  ChangedOptions:=(FOptions-NewOptions)+(NewOptions-FOptions);
  FOptions:=NewOptions;
  if [mcoShowStats,mcoShowTranslated,mcoShowMessageID,mcoShowMsgIcons]*ChangedOptions<>[]
  then begin
    // these change the line text or the icon width -> re-wrap and re-measure
    UpdateScrollBar(true);
    Invalidate;
  end else if mcoAlwaysDrawFocused in ChangedOptions then
    Invalidate;
  if Assigned(OnOptionsChanged) then
    OnOptionsChanged(Self);
end;

procedure TMessagesCtrl.SetScrollLeft(AValue: integer);
begin
  AValue:=Max(0,Min(AValue,ScrollLeftMax));
  if FScrollLeft=AValue then Exit;
  FScrollLeft:=AValue;
  UpdateScrollBar(false);
  Invalidate;
end;

procedure TMessagesCtrl.SetScrollTop(AValue: integer);
begin
  AValue:=Max(0,Min(AValue,ScrollTopMax));
  if FScrollTop=AValue then Exit;
  FScrollTop:=AValue;
  UpdateScrollBar(false);
  Invalidate;
end;

procedure TMessagesCtrl.SetSearchText(AValue: string);
begin
  if FSearchText=AValue then Exit;
  FSearchText:=AValue;
  IdleConnected:=true;
end;

procedure TMessagesCtrl.SetSourceMarks(AValue: TETMarks);
begin
  if FSourceMarks=AValue then Exit;
  FSourceMarks:=AValue;
  if SourceMarks<>nil then
    FreeNotification(SourceMarks);
end;

procedure TMessagesCtrl.SetTextColor(AValue: TColor);
begin
  if FTextColor=AValue then Exit;
  FTextColor:=AValue;
  Invalidate;
end;

procedure TMessagesCtrl.SetWordWrap(AValue: boolean);
begin
  if FWordWrap=AValue then Exit;
  FWordWrap:=AValue;
  InvalidateWrapCache;
  UpdateScrollBar(true);
  Invalidate;
end;

procedure TMessagesCtrl.SetUrgencyStyles(Urgency: TMessageLineUrgency;
  AValue: TMsgCtrlUrgencyStyle);
begin
  fUrgencyStyles[Urgency].Assign(AValue);
end;

function TMessagesCtrl.UrgencyToStr(Urgency: TMessageLineUrgency): string;
begin
  if (mcoShowTranslated in Options)
  and (fUrgencyStyles[Urgency].Translated<>'') then
    Result:=fUrgencyStyles[Urgency].Translated
  else
    Result:=MessageLineUrgencyNames[Urgency];
end;

procedure TMessagesCtrl.WMHScroll(var Msg: TLMScroll);
begin
  case Msg.ScrollCode of
      // Scrolls to start / end of the line
    SB_TOP: ScrollLeft := 1;
    SB_BOTTOM: ScrollLeft := ScrollLeftMax;
      // Scrolls one char left / right
    SB_LINEDOWN: ScrollLeft := ScrollLeft + 1;
    SB_LINEUP: ScrollLeft := ScrollLeft - 1;
      // Scrolls one page of chars left / right
    SB_PAGEDOWN: ScrollLeft := ScrollLeft + (ClientWidth div 2);
    SB_PAGEUP: ScrollLeft := ScrollLeft - (ClientHeight div 2);
      // Scrolls to the current scroll bar position
    SB_THUMBPOSITION,
    SB_THUMBTRACK: ScrollLeft := Msg.Pos;
  end;
end;

procedure TMessagesCtrl.WMVScroll(var Msg: TLMScroll);
begin
  case Msg.ScrollCode of
    // Scrolls to start / end of the text
    SB_TOP:        ScrollTop := 0;
    SB_BOTTOM:     ScrollTop := ScrollTopMax;
    // Scrolls one visual row up / down
    SB_LINEDOWN:   ScrollTop := ScrollTop + 1;
    SB_LINEUP:     ScrollTop := ScrollTop - 1;
    // Scrolls one page of lines up / down
    SB_PAGEDOWN:   ScrollTop := ScrollTop + GetPageScroll;
    SB_PAGEUP:     ScrollTop := ScrollTop - GetPageScroll;
    // Scrolls to the current scroll bar position
    SB_THUMBPOSITION,
    SB_THUMBTRACK: ScrollTop := Msg.Pos;
    // Ends scrolling
    SB_ENDSCROLL:  SetCaptureControl(nil); // release scrollbar capture
  end;
end;

procedure TMessagesCtrl.WMMouseWheel(var Message: TLMMouseEvent);
begin
  if Mouse.WheelScrollLines=-1 then
  begin
    // -1 : scroll by page
    ScrollTop := ScrollTop - (Message.WheelDelta * GetPageScroll) div 120;
  end else begin
    // scrolling by visual rows -> see SB_LINEDOWN and SB_LINEUP in WMVScroll
    ScrollTop := ScrollTop -
        (Message.WheelDelta * Mouse.WheelScrollLines) div 120;
  end;
  Message.Result := 1;
end;

procedure TMessagesCtrl.WMSetFocus(var Message: TLMSetFocus);
begin
  Invalidate;
  inherited;
end;

procedure TMessagesCtrl.WMKillFocus(var Message: TLMKillFocus);
begin
  Invalidate;
  inherited;
end;

procedure TMessagesCtrl.ImageListChange(Sender: TObject);
begin
  Invalidate;
end;

procedure TMessagesCtrl.OnIdle(Sender: TObject; var Done: Boolean);
var
  View: TLMsgWndView;
  FoundP: TMsgPoint;
  i: Integer;
  FilterHasChanged: Boolean;
begin
  //debugln(['TMessagesCtrl.OnIdle fLastLoSearchText=',fLastLoSearchText,' ',UTF8LowerCase(fSearchText)]);
  FilterHasChanged:=false;
  for i:=0 to ViewCount-1 do begin
    View:=Views[i];
    if not View.ViewFilter.IsEqual(ActiveFilter) then begin
      FilterHasChanged:=true;
      View.EnterCriticalSection;
      try
        View.ViewFilter:=ActiveFilter;
      finally
        View.LeaveCriticalSection;
      end;
      View.RebuildLines;
      CreateSourceMarks(View,0);
      UpdateScrollBar(true);
      Invalidate;
    end;
  end;
  if FilterHasChanged then
    NotifyMsgCountsChanged;

  if FCustomMarksPending then begin
    FCustomMarksPending:=false;
    if SourceMarks<>nil then
      for i:=0 to ViewCount-1 do
        CreateSourceMarks(Views[i],0);
  end;

  if fLastLoSearchText<>UTF8LowerCase(fSearchText) then begin
    fLastLoSearchText:=UTF8LowerCase(FSearchText);
    if SearchNext(FLastSearchStart,false,true,FoundP) then begin
      //debugln(['TMessagesCtrl.OnIdle search text found ',LineNumber]);
      SelectOne(FoundP);
    end else begin
      //debugln(['TMessagesCtrl.OnIdle search text not found']);
    end;
    Invalidate;
  end;
  IdleConnected:=false;
end;

procedure TMessagesCtrl.FilterChanged(Sender: TObject);
begin
  ClearSelections;
  IdleConnected:=true;
end;

function TMessagesCtrl.GetPageScroll: integer;
// one page in visual rows
begin
  if ItemHeight<=0 then
    Result:=1
  else
    Result:=Max(1,((ClientHeight-BorderWidth) div ItemHeight));
end;

procedure TMessagesCtrl.CreateSourceMark(MsgLine: TMessageLine;
  aSynEdit: TSynEdit);
var
  SourceMark: TETMark;
  Marks: TMsgMarkArray;
  Cols: TSynEditMarkColRangeArray;
  i, aLine, sy, sx, ey, ex: integer;
  Code: TCodeBuffer;
  Full: string;
begin
  if TLMsgViewLine(MsgLine).Mark<>nil then exit;
  if ord(MsgLine.Urgency)<ord(mluHint) then exit;

  // some messages want to underline several tokens (e.g. a dotted unit name).
  // Ask the quick fixes that provide multi markers.
  Cols:=nil;
  aLine:=0;
  Marks:=nil;
  if IDEQuickFixes<>nil then
    for i:=0 to IDEQuickFixes.MultiMarkerCount-1 do begin
      Marks:=IDEQuickFixes.MultiMarkerFixes[i].GetMultiMarkers(MsgLine);
      if Marks<>nil then break;
    end;
  if Marks<>nil then begin
    Full:=TrimFilename(MsgLine.GetFullFilename);
    for i:=0 to high(Marks) do begin
      Code:=TCodeBuffer(Marks[i].Code);
      if Code=nil then continue;
      // ignore ranges in another file
      if CompareFilenames(Code.Filename,Full)<>0 then continue;
      Code.AbsoluteToLineCol(Marks[i].StartPos,sy,sx);
      Code.AbsoluteToLineCol(Marks[i].EndPos,ey,ex);
      if (sy<1) or (sx<1) or (ey<>sy) or (ex<=sx) then continue;
      if aLine=0 then aLine:=sy;
      if sy<>aLine then continue; // a mark belongs to a single line
      SetLength(Cols,length(Cols)+1);
      Cols[high(Cols)].StartCol:=sx;
      Cols[high(Cols)].EndCol:=ex;
    end;
  end;

  if Cols<>nil then
    SourceMark:=SourceMarks.CreateMark(MsgLine,aSynEdit,aLine,Cols)
  else
    SourceMark:=SourceMarks.CreateMark(MsgLine,aSynEdit);
  if SourceMark=nil then exit;
  TLMsgViewLine(MsgLine).Mark:=SourceMark;
end;

procedure TMessagesCtrl.CreateSourceMarks(View: TLMsgWndView;
  StartLineNumber: Integer);
var
  i: Integer;
begin
  if SourceMarks=nil then exit;
  for i:=StartLineNumber to View.Lines.Count-1 do
    CreateSourceMark(View.Lines[i],nil);
end;

procedure TMessagesCtrl.CheckFirstFailedView;
// If a tool has stopped with an error, show its first error and stop auto scrolling.
// The other tools are still running and their messages must no
// longer scroll the error out of sight. The user can scroll themselves.
var
  i: Integer;
  View: TLMsgWndView;
  StartP, FoundP: TMsgPoint;
begin
  if fAutoScrollStopped then exit;
  for i:=0 to ViewCount-1 do begin
    View:=Views[i];
    if View.ToolState<>lmvtsFailed then continue;
    // search the first error of this view, prefer one with a source position
    StartP.View:=View;
    StartP.LineNumber:=-1;
    if (not SearchNextUrgent(StartP,false,true,mluError,true,FoundP))
    or (FoundP.View<>View) then
      if (not SearchNextUrgent(StartP,false,true,mluError,false,FoundP))
      or (FoundP.View<>View) then
        // no error message (e.g. the tool was aborted by the user) or the
        // messages have not yet been applied -> check again next time
        continue;
    fAutoScrollStopped:=true;
    fFailedView:=View;
    SelectOne(FoundP);
    fUserSelectedMsg:=false; // selected automatically, not by the user
    if mcoAutoOpenFirstError in Options then
      OpenSelection;
    exit;
  end;
end;

procedure TMessagesCtrl.NotifyMsgCountsChanged;
begin
  if csDestroying in ComponentState then exit;
  if Assigned(OnMsgCountsChanged) then
    OnMsgCountsChanged(Self);
end;

procedure TMessagesCtrl.DoAllViewsStopped;
{off $DEFINE VerboseMsgFrame}

  {$IFDEF VerboseMsgFrame}
  procedure DbgViews;
  var
    i, j: Integer;
    View: TLMsgWndView;
    Tool: TAbstractExternalTool;
    SrcMsg: TMessageLine;
  begin
    debugln(['TMessagesCtrl.DoAllViewsStopped ']);
    debugln(['DbgViews===START========================================']);
    for i:=0 to ViewCount-1 do
    begin
      View:=Views[i];
      View.RebuildLines;
      Tool:=View.Tool;
      if Tool=nil then continue;
      debugln(['DbgViews ',i,'/',ViewCount,' Tool.Title=',Tool.Title]);
      Tool.EnterCriticalSection; // lock Tool before View
      try
        View.EnterCriticalSection;
        try
          for j:=0 to Tool.WorkerMessages.Count-1 do begin
            SrcMsg:=Tool.WorkerMessages[j];
            debugln(['WorkerMsg ',SrcMsg.Filename,'(',SrcMsg.Line,',',SrcMsg.Column,') ',UrgencyToStr(SrcMsg.Urgency),'/',SrcMsg.SubTool,': ',SrcMsg.Msg]);
          end;
          for j:=0 to View.Lines.Count-1 do begin
            SrcMsg:=View.Lines[j];
            debugln(['ViewMsg ',SrcMsg.Filename,'(',SrcMsg.Line,',',SrcMsg.Column,') ',UrgencyToStr(SrcMsg.Urgency),'/',SrcMsg.SubTool,': ',SrcMsg.Msg]);
          end;
        finally
          View.LeaveCriticalSection;
        end;
      finally
        Tool.LeaveCriticalSection;
      end;
    end;
    debugln(['DbgViews===END==========================================']);
  end;
  {$ENDIF}

begin
  if Assigned(OnAllViewsStopped) then
    OnAllViewsStopped(Self);
  // scroll to and select the first error with source position,
  // except when the user has selected a message
  if not fUserSelectedMsg then
  begin
    if SelectFirstUrgentMessage(mluError,true) then
    begin
      fUserSelectedMsg:=false; // selected automatically, not by the user
      if mcoAutoOpenFirstError in Options then
        OpenSelection;
    end;
  end;
  {$IFDEF VerboseMsgFrame}
  DbgViews;
  {$ENDIF}
end;

function TMessagesCtrl.GetHeaderBackground(aToolState: TLMVToolState): TColor;
begin
  Result:=FHeaderBackground[aToolState];
end;

function TMessagesCtrl.GetUrgencyStyles(Urgency: TMessageLineUrgency): TMsgCtrlUrgencyStyle;
begin
  Result:=fUrgencyStyles[Urgency];
end;

procedure TMessagesCtrl.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if Operation=opRemove then
  begin
    if (AComponent is TLMsgWndView) and (FViews.IndexOf(AComponent)>=0) then
    begin
      if fLastSearchStart.View=AComponent then
        fLastSearchStart.View:=nil;
      if FTextCursorPoint.View=AComponent then begin
        FTextCursorPoint.View:=nil;
        fUserSelectedMsg:=false;
      end;
      if fFailedView=AComponent then begin
        fFailedView:=nil;
        fAutoScrollStopped:=false;
      end;
      if fHeaderHintView=AComponent then begin
        fHeaderHintView:=nil;
        fHasHeaderHint:=false;
      end;
      RemoveView(TLMsgWndView(AComponent));
    end
    else if AComponent=Images then
      Images:=nil
    else if AComponent=SourceMarks then
      SourceMarks:=nil;
  end;
end;

function TMessagesCtrl.VisiblePageRows: integer;
begin
  if ItemHeight<=0 then
    Result:=1
  else
    Result:=Max(1,ClientHeight div ItemHeight);
end;

function TMessagesCtrl.ViewShownRows(View: TLMsgWndView): integer;
begin
  Result:=View.GetShownLineCount(true,true);
end;

procedure TMessagesCtrl.MsgLineRowWidths(IconW: integer; out FirstRowWidth,
  ContRowWidth: integer);
// available text pixel width for the first row (with icon) and continuation rows
var
  Indent: integer;
begin
  Indent:=BorderWidth+2;
  FirstRowWidth:=ClientWidth-Indent-IconW-fArrowWidth;
  ContRowWidth:=ClientWidth-Indent-fIconWidth-fArrowWidth;
  if FirstRowWidth<1 then FirstRowWidth:=1;
  if ContRowWidth<1 then ContRowWidth:=1;
end;

function TMessagesCtrl.FindRowBreak(const aText: string; StartByte,
  RowWidth: integer): integer;
// aText is UTF8, StartByte is the 1-based byte index where this visual row
// starts. Returns the 1-based byte index where the NEXT row starts (i.e. one
// past this row's last byte). Canvas.TextWidth is expensive, so:
//  * first test whether the whole remainder fits (the common case: 1 call),
//  * otherwise binary search over word breaks (spaces/tabs) for the last one
//    that fits,
//  * if not even the first word fits, binary search over codepoints to hard
//    break inside it. Always advances by at least one codepoint.
var
  Len, p, cpLen, l, h, mid, best, ncps, nb: integer;
  cps: TIntegerDynArray;    // byte positions of codepoint starts
  breaks: TIntegerDynArray; // byte positions right after a space/tab (word breaks)

  function FitsTo(EndExcl: integer): boolean;
  begin
    Result:=Canvas.TextWidth(copy(aText,StartByte,EndExcl-StartByte))<=RowWidth;
  end;

begin
  Len:=length(aText);
  if StartByte>Len then exit(Len+1);
  // common case: the whole remainder fits on this row
  if FitsTo(Len+1) then exit(Len+1);

  // collect codepoint starts and word breaks (no TextWidth calls)
  cps:=[];
  SetLength(cps,length(aText));
  breaks:=[];
  SetLength(breaks,16);
  ncps:=0;
  nb:=0;
  p:=StartByte;
  while p<=Len do begin
    cps[ncps]:=p;
    inc(ncps);
    if (p>StartByte) and (aText[p-1] in [' ',#9]) then
    begin
      if nb>=length(breaks) then
        SetLength(breaks,nb*2);
      breaks[nb]:=p;   // a new row could start here (after the space/tab)
      inc(nb);
    end;
    cpLen:=UTF8CodepointSize(@aText[p]);
    if cpLen<1 then cpLen:=1;
    inc(p,cpLen);
  end;
  if ncps>=length(cps) then
    SetLength(cps,ncps+1);
  cps[ncps]:=Len+1;  // sentinel: end of text
  inc(ncps);

  // 1. binary search over word breaks for the last one that fits
  best:=-1;
  l:=0;
  h:=nb-1;
  while l<=h do
  begin
    mid:=(l+h) div 2;
    if FitsTo(breaks[mid]) then
    begin
      best:=breaks[mid];
      l:=mid+1;
    end else
      h:=mid-1;
  end;
  if best>StartByte then
    exit(best);

  // 2. not even the first word fits -> hard break inside it at a codepoint.
  // cps[0]=StartByte; cps[i] is the start of the i-th following codepoint.
  best:=cps[1];   // at least one codepoint, so wrapping always progresses
  l:=1;
  h:=ncps-1;
  while l<=h do
  begin
    mid:=(l+h) div 2;
    if FitsTo(cps[mid]) then
    begin
      best:=cps[mid];
      l:=mid+1;
    end else
      h:=mid-1;
  end;
  Result:=best;
end;

function TMessagesCtrl.ComputeRowBreaksUncached(const aText: string;
  FirstRowWidth, ContRowWidth: integer; out RowStarts: TIntegerDynArray
  ): integer;
// RowStarts[r] = 1-based byte index where visual row r starts. Returns row count.
var
  Len, p, w: integer;
begin
  SetLength(RowStarts,1);
  RowStarts[0]:=1;
  if not FWordWrap then exit(1); // one clipped row
  Len:=length(aText);
  Result:=0;
  p:=1;
  repeat
    if Result=0 then
      w:=FirstRowWidth
    else
      w:=ContRowWidth;
    if Result>=length(RowStarts) then
      SetLength(RowStarts,Max(4,Result*2));
    RowStarts[Result]:=p;
    inc(Result);
    p:=FindRowBreak(aText,p,w);
  until p>Len;
  SetLength(RowStarts,Result);
end;

function TMessagesCtrl.ComputeRowBreaks(const aText: string; HasIcon: boolean;
  out RowStarts: TIntegerDynArray): integer;
// Wraps aText into visual rows, HasIcon tells whether the first row is indented
// by a message icon. RowStarts[r] = 1-based byte index where visual row r
// starts. Returns the row count.
// The measuring needs many Canvas.TextWidth calls, so the results are cached in
// fRowBreaksCache. RowStarts belongs to the cache, the caller must only read it.
var
  IconW, FirstRowWidth, ContRowWidth: integer;
  Node: TAVLTreeNode;
  Item: TMsgRowBreaksCacheItem;
begin
  if not FWordWrap then begin
    // one clipped row, too cheap to cache
    SetLength(RowStarts,1);
    RowStarts[0]:=1;
    exit(1);
  end;

  if HasIcon then
    IconW:=fIconWidth
  else
    IconW:=0;
  MsgLineRowWidths(IconW,FirstRowWidth,ContRowWidth);

  // The widths are the same for all entries. When they change, e.g. because the
  // control was resized or the icons were switched off, all entries are invalid.
  if (FirstRowWidth+IconW<>fRowBreaksFirstWidth)
  or (ContRowWidth<>fRowBreaksContWidth) then begin
    ClearRowBreaksCache;
    fRowBreaksFirstWidth:=FirstRowWidth+IconW;
    fRowBreaksContWidth:=ContRowWidth;
  end;

  fRowBreaksSearchItem.Text:=aText;
  fRowBreaksSearchItem.HasIcon:=HasIcon;
  Node:=fRowBreaksCache.Find(fRowBreaksSearchItem);
  fRowBreaksSearchItem.Text:=''; // do not keep a reference to aText
  if Node<>nil then begin
    Item:=TMsgRowBreaksCacheItem(Node.Data);
    RowBreaksCacheTouch(Item);
    RowStarts:=Item.RowStarts;
    exit(Item.RowCount);
  end;

  Result:=ComputeRowBreaksUncached(aText,FirstRowWidth,ContRowWidth,RowStarts);

  Item:=TMsgRowBreaksCacheItem.Create;
  Item.Text:=aText;
  Item.HasIcon:=HasIcon;
  Item.RowStarts:=RowStarts;
  Item.RowCount:=Result;
  fRowBreaksCache.Add(Item);
  RowBreaksCacheTouch(Item);
  // when the cache is full, delete the oldest not used entry
  while (fRowBreaksCache.Count>MsgRowBreaksCacheMaxCount)
  and (fRowBreaksOldest<>nil) do begin
    Item:=fRowBreaksOldest;
    RowBreaksCacheUnlink(Item);
    fRowBreaksCache.Remove(Item);
    Item.Free;
  end;
end;

function TMessagesCtrl.MeasureRowCount(const aText: string; HasIcon: boolean
  ): integer;
var
  RowStarts: TIntegerDynArray;
begin
  Result:=ComputeRowBreaks(aText,HasIcon,RowStarts);
end;

procedure TMessagesCtrl.ClearRowBreaksCache;
begin
  if fRowBreaksCache<>nil then
    fRowBreaksCache.FreeAndClear;
  fRowBreaksOldest:=nil;
  fRowBreaksNewest:=nil;
end;

procedure TMessagesCtrl.RowBreaksCacheUnlink(Item: TMsgRowBreaksCacheItem);
begin
  if Item.Older<>nil then
    Item.Older.Newer:=Item.Newer
  else if fRowBreaksOldest=Item then
    fRowBreaksOldest:=Item.Newer;
  if Item.Newer<>nil then
    Item.Newer.Older:=Item.Older
  else if fRowBreaksNewest=Item then
    fRowBreaksNewest:=Item.Older;
  Item.Older:=nil;
  Item.Newer:=nil;
end;

procedure TMessagesCtrl.RowBreaksCacheTouch(Item: TMsgRowBreaksCacheItem);
begin
  if fRowBreaksNewest=Item then exit;
  RowBreaksCacheUnlink(Item);
  Item.Older:=fRowBreaksNewest;
  if fRowBreaksNewest<>nil then
    fRowBreaksNewest.Newer:=Item;
  fRowBreaksNewest:=Item;
  if fRowBreaksOldest=nil then
    fRowBreaksOldest:=Item;
end;

function TMessagesCtrl.FindWrapChunk(View: TLMsgWndView; MsgLine: integer): TWrapChunk;
// the chunk whose [FirstLine..LastLine] contains MsgLine of View, else nil
var
  Node: TAVLTreeNode;
  aChunk: TWrapChunk;
  aViewIndex: Integer;
begin
  Result:=nil;
  if (fWrapChunks=nil) or (fWrapChunks.Count=0) or (View=nil) then exit;

  aViewIndex:=View.Index;
  Node:=fWrapChunks.Root;
  while Node<>nil do
  begin
    aChunk:=TWrapChunk(Node.Data);
    if aViewIndex>aChunk.View.Index then
      Node:=Node.Right
    else if aViewIndex<aChunk.View.Index then
      Node:=Node.Left
    else begin
      // the tree is sorted ascending: smaller lines are left
      if MsgLine<aChunk.FirstLine then
        Node:=Node.Left
      else if MsgLine>aChunk.LastLine then
        Node:=Node.Right
      else
        exit(aChunk);
    end;
  end;
end;

function TMessagesCtrl.FirstWrapChunkNode(View: TLMsgWndView): TAVLTreeNode;
// node of the View's chunk with the lowest FirstLine, else nil
var
  Node: TAVLTreeNode;
  aChunk: TWrapChunk;
  aViewIndex: Integer;
begin
  Result:=nil;
  if (fWrapChunks=nil) or (fWrapChunks.Count=0) or (View=nil) then exit;

  aViewIndex:=View.Index;
  Node:=fWrapChunks.Root;
  while Node<>nil do
  begin
    aChunk:=TWrapChunk(Node.Data);
    if aViewIndex>aChunk.View.Index then
      Node:=Node.Right
    else if aViewIndex<aChunk.View.Index then
      Node:=Node.Left
    else begin
      Result:=Node;
      Node:=Node.Left;
    end;
  end;
end;

function TMessagesCtrl.LineRowCount(View: TLMsgWndView; MsgLine: integer): integer;
var
  c: TWrapChunk;
begin
  c:=FindWrapChunk(View,MsgLine);
  if c<>nil then
    Result:=c.RowCounts[MsgLine-c.FirstLine]
  else
    Result:=1;
end;

procedure TMessagesCtrl.InvalidateWrapCache;
begin
  if fWrapStamp=High(fWrapStamp) then
    fWrapStamp:=1
  else
    inc(fWrapStamp);
  if fWrapChunks<>nil then
    fWrapChunks.FreeAndClear;
end;

procedure TMessagesCtrl.RefreshWrapMetrics;
begin
  if not HandleAllocated then exit;
  fArrowWidth:=Canvas.TextWidth(MsgWndWrapArrow)+2;
  if (Images<>nil) and (mcoShowMsgIcons in Options) then
    fIconWidth:=Images.ResolutionForControl[0, Self].Width+2
  else
    fIconWidth:=0;
end;

function TMessagesCtrl.ViewApproxVisualRows(View: TLMsgWndView): integer;
// visual rows a view occupies = its logical rows + extra rows of measured lines
var
  j: integer;
  Node: TAVLTreeNode;
  aChunk: TWrapChunk;
begin
  Result:=ViewShownRows(View);
  Node:=FirstWrapChunkNode(View);
  while Node<>nil do
  begin
    aChunk:=TWrapChunk(Node.Data);
    if aChunk.View<>View then break;
    for j:=0 to length(aChunk.RowCounts)-1 do
      inc(Result,aChunk.RowCounts[j]-1);
    Node:=Node.Successor;
  end;
end;

function TMessagesCtrl.ApproxTotalVisualRows: integer;
var
  i, j: integer;
  Node: TAVLTreeNode;
  c: TWrapChunk;
begin
  Result:=0;
  for i:=0 to ViewCount-1 do
    inc(Result,ViewShownRows(Views[i]));
  if fWrapChunks<>nil then begin
    Node:=fWrapChunks.FindLowest;
    while Node<>nil do begin
      c:=TWrapChunk(Node.Data);
      for j:=0 to length(c.RowCounts)-1 do
        inc(Result,c.RowCounts[j]-1);
      Node:=Node.Successor;
    end;
  end;
end;

procedure TMessagesCtrl.VisualRowToPos(VisualRow: integer; out ViewIdx,
  InternalRow, SubRow: integer);
// Maps an approximate global visual-row index to a paint start position:
// the view, the internal row (0=header, 1..Count=message, Count+1=progress)
// and the visual sub-row offset within that logical line. O(views + measured).

  procedure LocalVisualToInternal(View: TLMsgWndView; LocalVis: integer;
    out AnInternal, ASub: integer);
  var
    shown, cnt, vis, msg, nextMeas, gap, rc: integer;
    Node: TAVLTreeNode;
    c: TWrapChunk;
  begin
    shown:=ViewShownRows(View);
    // header = internal 0, always 1 visual row
    if LocalVis<1 then
    begin
      AnInternal:=0;
      ASub:=0;
      exit;
    end;
    vis:=1;            // consumed the header row
    cnt:=View.Lines.Count;
    msg:=0;
    Node:=FirstWrapChunkNode(View); // view's chunks in ascending FirstLine order
    while msg<cnt do begin
      // advance past chunks that end before msg
      while (Node<>nil) and (TWrapChunk(Node.Data).View=View)
      and (TWrapChunk(Node.Data).LastLine<msg) do
        Node:=Node.Successor;
      if (Node<>nil) and (TWrapChunk(Node.Data).View=View) then
        c:=TWrapChunk(Node.Data)
      else
        c:=nil;
      if (c<>nil) and (msg>=c.FirstLine) then
      begin
        // msg is a measured (possibly multi-row) line
        rc:=c.RowCounts[msg-c.FirstLine];
        if LocalVis<vis+rc then
        begin
          AnInternal:=1+msg;
          ASub:=LocalVis-vis;
          exit;
        end;
        inc(vis,rc);
        inc(msg);
      end else
      begin
        // lines [msg..nextMeas-1] are all single-row -> jump
        if c<>nil then nextMeas:=c.FirstLine else nextMeas:=cnt;
        if nextMeas>cnt then nextMeas:=cnt;
        gap:=nextMeas-msg;
        if gap<1 then gap:=1;
        if LocalVis<vis+gap then
        begin
          AnInternal:=1+msg+(LocalVis-vis);
          ASub:=0;
          exit;
        end;
        inc(vis,gap); inc(msg,gap);
      end;
    end;
    // past the messages -> progress line (or clamp to the last row)
    if shown>0 then
      AnInternal:=Min(1+cnt,shown-1)
    else
      AnInternal:=0;
    ASub:=LocalVis-vis;
    if ASub<0 then ASub:=0;
  end;

var
  i, offVis, vr: integer;
begin
  ViewIdx:=-1; InternalRow:=0; SubRow:=0;
  if VisualRow<0 then VisualRow:=0;
  if ViewCount=0 then exit;
  offVis:=0;
  for i:=0 to ViewCount-1 do begin
    vr:=ViewApproxVisualRows(Views[i]);
    if vr=0 then continue;
    if VisualRow<offVis+vr then begin
      ViewIdx:=i;
      LocalVisualToInternal(Views[i],VisualRow-offVis,InternalRow,SubRow);
      exit;
    end;
    inc(offVis,vr);
  end;
  // past the end -> clamp to the last non-empty view's last row
  for i:=ViewCount-1 downto 0 do
    if ViewShownRows(Views[i])>0 then begin
      ViewIdx:=i;
      InternalRow:=ViewShownRows(Views[i])-1;
      SubRow:=0;
      exit;
    end;
end;

function TMessagesCtrl.EstimateLogicalAtVisual(VisualRow: integer): integer;
// global logical-row index (header/msg/progress counted as one each) at VisualRow
var
  vi, ir, sr, i: integer;
begin
  if VisualRow<=0 then exit(0);
  VisualRowToPos(VisualRow,vi,ir,sr);
  if vi<0 then exit(0);
  Result:=0;
  for i:=0 to vi-1 do
    inc(Result,ViewShownRows(Views[i]));
  inc(Result,ir);
end;

procedure TMessagesCtrl.EnsureWrapWindows;
// (Re)measures the wrapped row-counts of the heuristic windows and caches them.
var
  n, TotalLog, TopLog: integer;
  HasIcon: boolean;
  // desired (disjoint) per-view message-line ranges
  MViews: array of TLMsgWndView;
  MStarts, MEnds: array of integer;
  MCount: integer;

  procedure AddRange(View: TLMsgWndView; aStart, aEnd: integer);
  var
    i, j: integer;
  begin
    if View=nil then exit;
    if aStart<0 then aStart:=0;
    if aEnd>View.Lines.Count-1 then aEnd:=View.Lines.Count-1;
    if aEnd<aStart then exit;
    // merge with existing ranges of the same view that overlaps or touches
    // Note: MCount shrinks while removing => no for-loop
    i:=0;
    while i<MCount do
      if (MViews[i]=View) and (aEnd>=MStarts[i]-1) and (aStart<=MEnds[i]+1) then
      begin
        if aStart>MStarts[i] then aStart:=MStarts[i];
        if aEnd<MEnds[i] then aEnd:=MEnds[i];
        // remove this range; it is now folded into (aStart,aEnd) and re-added below
        for j:=i to MCount-2 do
        begin
          MViews[j]:=MViews[j+1];
          MStarts[j]:=MStarts[j+1];
          MEnds[j]:=MEnds[j+1];
        end;
        dec(MCount);
      end else
        inc(i);
    if MCount>=length(MViews) then
    begin
      SetLength(MViews,Max(8,MCount*2));
      SetLength(MStarts,length(MViews));
      SetLength(MEnds,length(MViews));
    end;
    MViews[MCount]:=View;
    MStarts[MCount]:=aStart;
    MEnds[MCount]:=aEnd;
    inc(MCount);
  end;

  procedure AddGlobalRange(gStart, gEnd: integer);
  var
    i, ShowCnt, Shown, ViewStart, ViewEnd, StartLine, EndLine, Cnt: integer;
    View: TLMsgWndView;
  begin
    if gStart<0 then gStart:=0;
    if gEnd>TotalLog then gEnd:=TotalLog;
    if gStart>=gEnd then exit;
    ShowCnt:=0;
    for i:=0 to ViewCount-1 do begin
      View:=Views[i];
      Shown:=ViewShownRows(View);
      if Shown>0 then begin
        Cnt:=View.Lines.Count;
        if Cnt>0 then begin
          ViewStart:=ShowCnt+1;         // header at ShowCnt, message line 0 at ShowCnt+1
          ViewEnd:=ViewStart+Cnt;     // exclusive
          StartLine:=Max(gStart,ViewStart);
          EndLine:=Min(gEnd,ViewEnd);
          if StartLine<EndLine then
            AddRange(View,StartLine-ViewStart,EndLine-1-ViewStart);
        end;
        inc(ShowCnt,Shown);
        if ShowCnt>=gEnd then break;
      end;
    end;
  end;

  function OldRowCount(View: TLMsgWndView; MsgLine: integer; out Found: boolean): integer;
  // reuse a still-valid measurement from the current tree (before it is rebuilt)
  var
    oc: TWrapChunk;
  begin
    oc:=FindWrapChunk(View,MsgLine);
    Found:=oc<>nil;
    if Found then
      Result:=oc.RowCounts[MsgLine-oc.FirstLine]
    else
      Result:=1;
  end;

var
  i, k, msg, KeptLines: integer;
  Found: boolean;
  Line: TMessageLine;
  NewChunks: TFPList; // of TWrapChunk, built before the old tree is cleared
  Chunk: TWrapChunk;
  Node: TAVLTreeNode;
begin
  if not HandleAllocated then exit;
  if ClientWidth<=0 then exit;
  if not FWordWrap then begin
    // every line occupies exactly one visual row -> nothing to measure
    fWrapChunks.FreeAndClear;
    exit;
  end;
  if fArrowWidth<=0 then
    RefreshWrapMetrics;
  // skip if the cache already matches the current state
  if (fWrapWinStamp=fWrapStamp) and (fWrapWinScrollTop=ScrollTop)
  and (fWrapWinWidth=ClientWidth) and (fWrapWinHeight=ClientHeight) then
    exit;
  if fWrapWinWidth<>ClientWidth then
    // wrapping depends on the width => all measurements are outdated
    InvalidateWrapCache;
  fWrapWinStamp:=fWrapStamp;
  fWrapWinScrollTop:=ScrollTop;
  fWrapWinWidth:=ClientWidth;
  fWrapWinHeight:=ClientHeight;

  n:=VisiblePageRows;
  TotalLog:=0;
  // O(#Views)
  for i:=0 to ViewCount-1 do
    inc(TotalLog,ViewShownRows(Views[i]));
  if TotalLog=0 then begin
    fWrapChunks.FreeAndClear;
    exit;
  end;

  // coarse position of the viewport using the currently cached chunks
  TopLog:=EstimateLogicalAtVisual(ScrollTop);

  MCount:=0;
  // Keep what was already measured. The window W2 below moves with ScrollTop,
  // so dropping the old measurements would shrink ApproxTotalVisualRows and
  // ScrollTop would point behind the last row (=> everything painted too high).
  // Measurements are only kept as long as they are valid: InvalidateWrapCache
  // drops them whenever the content, the width, the font or the options change.
  KeptLines:=0;
  Node:=fWrapChunks.FindLowest;
  while Node<>nil do begin
    Chunk:=TWrapChunk(Node.Data);
    inc(KeptLines,Chunk.LastLine-Chunk.FirstLine+1);
    if KeptLines>MsgWndMaxMeasuredLines then break; // keep time and memory bounded
    AddRange(Chunk.View,Chunk.FirstLine,Chunk.LastLine);
    Node:=Node.Successor;
  end;
  AddGlobalRange(0,Max(n,30));                         // W1: first lines
  AddGlobalRange(TopLog-Max(n,30),TopLog+Max(2*n,60)); // W2: lines above the viewport and below
  AddGlobalRange(TotalLog-Max(30,n),TotalLog);         // W3: last lines

  // Build the new chunks first (reusing still-valid measurements from the old
  // tree via OldRowCount), then swap the tree contents.
  NewChunks:=TFPList.Create;
  try
    for i:=0 to MCount-1 do
    begin
      Chunk:=TWrapChunk.Create;
      Chunk.View:=MViews[i];
      Chunk.FirstLine:=MStarts[i];
      Chunk.LastLine:=MEnds[i];
      SetLength(Chunk.RowCounts,MEnds[i]-MStarts[i]+1);
      for k:=0 to MEnds[i]-MStarts[i] do
      begin
        msg:=MStarts[i]+k;
        Chunk.RowCounts[k]:=OldRowCount(MViews[i],msg,Found);
        if not Found then begin
          Line:=MViews[i].Lines[msg];
          // same icon budget as the Paint would use for this line
          HasIcon:=(fIconWidth>0)
                   and (fUrgencyStyles[Line.Urgency].ImageIndex>=0)
                   and (fUrgencyStyles[Line.Urgency].ImageIndex<Images.Count);
          Chunk.RowCounts[k]:=MeasureRowCount(GetLineText(Line),HasIcon);
        end;
      end;
      NewChunks.Add(Chunk);
    end;
    fWrapChunks.FreeAndClear;
    for i:=0 to NewChunks.Count-1 do
      fWrapChunks.Add(NewChunks[i]);
  finally
    NewChunks.Free;
  end;
end;

procedure TMessagesCtrl.Paint;
var
  LoSearchText: string;
  OldBackgroundColor: TColor;

  procedure DrawText(ARect: TRect; aTxt: string; IsSelected: boolean;
    TxtColor: TColor);
  var
    Details: TThemedElementDetails;
    TextRect: TRect;
    p: SizeInt;
    LoTxt: String;
    aLeft: Integer;
    aRight: Integer;
    LastP: Integer;
  begin
    Canvas.Font.Color:=Font.Color;
    TextRect:=ARect;
    TextRect.Right:=TextRect.Left+Canvas.TextWidth(aTxt)+2;
    if IsSelected then begin
      if (mcsFocused in FStates) or (mcoAlwaysDrawFocused in Options) then
        Details:=ThemeServices.GetElementDetails(ttItemSelected)
      else
        Details:=ThemeServices.GetElementDetails(ttItemSelectedNotFocus);
      ThemeServices.DrawElement(Canvas.Handle, Details, TextRect, nil);
      TxtColor:=clDefault;
    end else
      Details:=ThemeServices.GetElementDetails(ttItemNormal);
    if LoSearchText<>'' then begin
      OldBackgroundColor:=Canvas.Brush.Color;
      LoTxt:=UTF8LowerCase(aTxt);
      p:=1;
      LastP:=1;
      while p<=length(LoTxt) do begin
        p:=PosEx(LoSearchText,LoTxt,LastP);
        if p<1 then break;
        Canvas.Brush.Color:=clHighlight;
        aLeft:=TextRect.Left+Canvas.TextWidth(copy(ATxt,1,p-1));
        aRight:=aLeft+Canvas.TextWidth(copy(ATxt,p,length(LoSearchText)));
        Canvas.FillRect(aLeft,TextRect.Top+1,aRight,TextRect.Bottom-1);
        LastP:=p+length(LoSearchText);
      end;
      Canvas.Brush.Color:=OldBackgroundColor;
    end;
    if TxtColor=clDefault then
      ThemeServices.DrawText(Canvas, Details, ATxt, TextRect,
        DT_CENTER or DT_VCENTER or DT_SINGLELINE or DT_NOPREFIX, 0)
    else begin
      p:=(TextRect.Top+TextRect.Bottom-Canvas.TextHeight('Mg')) div 2;
      Canvas.Font.Color:=TxtColor;
      Canvas.TextOut(TextRect.Left+2,p,ATxt);
    end;
  end;

  function HeaderTextColor(aBackground: TColor): TColor;
  // choose black text on light backgrounds, white text on dark backgrounds
  begin
    Result:=ContrastColor(aBackground);
  end;

  procedure DrawVisualRow(ARect: TRect; const aFullText: string;
    RowStart, RowEndExcl: integer; Continued, IsSelected: boolean;
    TxtColor: TColor);
  // Draws one visual row = the substring aFullText[RowStart..RowEndExcl-1].
  // When Continued, a wrap arrow is drawn at the right edge.
  var
    aTxt: string;
    Details: TThemedElementDetails;
    TextRect: TRect;
    p, LastP: SizeInt;
    aLeft, aRight, ay: integer;
    LoTxt: string;
  begin
    aTxt:=copy(aFullText,RowStart,RowEndExcl-RowStart);
    Canvas.Font.Color:=Font.Color;
    TextRect:=ARect;
    TextRect.Right:=TextRect.Left+Canvas.TextWidth(aTxt)+2;
    if IsSelected then begin
      if (mcsFocused in FStates) or (mcoAlwaysDrawFocused in Options) then
        Details:=ThemeServices.GetElementDetails(ttItemSelected)
      else
        Details:=ThemeServices.GetElementDetails(ttItemSelectedNotFocus);
      ThemeServices.DrawElement(Canvas.Handle, Details, TextRect, nil);
      TxtColor:=clDefault;
    end else
      Details:=ThemeServices.GetElementDetails(ttItemNormal);
    if LoSearchText<>'' then begin
      OldBackgroundColor:=Canvas.Brush.Color;
      LoTxt:=UTF8LowerCase(aTxt);
      p:=1;
      LastP:=1;
      while p<=length(LoTxt) do begin
        p:=PosEx(LoSearchText,LoTxt,LastP);
        if p<1 then break;
        Canvas.Brush.Color:=clHighlight;
        aLeft:=TextRect.Left+Canvas.TextWidth(copy(aTxt,1,p-1));
        aRight:=aLeft+Canvas.TextWidth(copy(aTxt,p,length(LoSearchText)));
        Canvas.FillRect(aLeft,TextRect.Top+1,aRight,TextRect.Bottom-1);
        LastP:=p+length(LoSearchText);
      end;
      Canvas.Brush.Color:=OldBackgroundColor;
    end;
    if TxtColor=clDefault then
      ThemeServices.DrawText(Canvas, Details, aTxt, TextRect,
        DT_CENTER or DT_VCENTER or DT_SINGLELINE or DT_NOPREFIX, 0)
    else begin
      p:=(TextRect.Top+TextRect.Bottom-Canvas.TextHeight('Mg')) div 2;
      Canvas.Font.Color:=TxtColor;
      Canvas.TextOut(TextRect.Left+2,p,aTxt);
    end;
    if Continued then begin
      // wrap arrow at the right margin
      if TxtColor=clDefault then
        Canvas.Font.Color:=Font.Color
      else
        Canvas.Font.Color:=TxtColor;
      ay:=(ARect.Top+ARect.Bottom-Canvas.TextHeight('Mg')) div 2;
      Canvas.TextOut(ClientWidth-fArrowWidth+1,ay,MsgWndWrapArrow);
    end;
  end;

  procedure DrawHeaderHintShadow;
  // The sticky header hint covers the topmost visual row. Draw a shadow below it,
  // onto the already painted background of the next message line, before its text.
  // There is no alpha => fade from a shadow color to the background color.
  var
    r: TRect;
    ShadowColor: TColor;
  begin
    r:=Rect(0,ItemHeight,ClientWidth,
            Min(ItemHeight+Max(2,ItemHeight div 4),ClientHeight));
    if r.Bottom<=r.Top then exit;
    if ColorIsDark(BackgroundColor) then
      ShadowColor:=GetHighLightColor(BackgroundColor,50) // light shadow on dark theme
    else
      ShadowColor:=GetShadowColor(BackgroundColor,-50);  // dark shadow on light theme
    Canvas.GradientFill(r,ShadowColor,BackgroundColor,gdVertical);
  end;

  procedure RecordPaintedLine(View: TLMsgWndView; LogLine, YTop, YBottom: integer);
  begin
    if View.fPaintedCount>=length(View.fPaintedLines) then
      SetLength(View.fPaintedLines,Max(16,View.fPaintedCount*2));
    View.fPaintedLines[View.fPaintedCount].LogLine:=LogLine;
    View.fPaintedLines[View.fPaintedCount].YTop:=YTop;
    View.fPaintedLines[View.fPaintedCount].YBottom:=YBottom;
    inc(View.fPaintedCount);
  end;

var
  i, y: Integer;
  MaxScrollTop, OldScrollTop: Integer;
  Indent, ImgIndex, IconW: Integer;
  FirstViewIdx, FirstInternal, FirstSub: Integer;
  Internal, Shown, Cnt, Msg, Rows, r, RowLeft, yTop, RowEnd: Integer;
  RowStarts: TIntegerDynArray;
  Txt: string;
  HasIcon: boolean;
  View: TLMsgWndView;
  Line: TMessageLine;
  NodeRect: TRect;
  IsSelected: Boolean;
  FirstLineIsNotSelectedMessage: Boolean;
  SecondLineIsNotSelectedMessage, Continued: Boolean;
  Col: TColor;
  ImgRes: TScaledImageListResolution;
begin
  if Focused then
    Include(FStates,mcsFocused)
  else
    Exclude(FStates,mcsFocused);
  //debugln(['TMessagesCtrl.Paint ',Focused,' CanFocus=',CanFocus,' TabStop=',TabStop]);
  LUIncreaseChangeStamp64(FPaintStamp);

  // paint background
  Canvas.Brush.Color:=BackgroundColor;
  Canvas.FillRect(0,0,ClientWidth,ClientHeight);
  Indent:=BorderWidth+2;
  LoSearchText:=fLastLoSearchText;
  fHasHeaderHint:=False;
  fHeaderHintView:=nil;

  // make sure the wrap metrics and the measured heuristic windows are current
  RefreshWrapMetrics;
  EnsureWrapWindows;

  // ScrollTop was clamped when it was set, but its maximum depends on
  // ClientHeight, ItemHeight and on which lines are measured - all of which can
  // have changed since. Without clamping again the viewport would start behind
  // the last row: everything would be painted too high and the last rows would
  // stay empty. Note: moving ScrollTop moves the measured window as well
  // => clamp until it fits, at most twice.
  OldScrollTop:=FScrollTop;
  for i:=1 to 2 do begin
    MaxScrollTop:=ScrollTopMax; // this updates the measured windows
    if FScrollTop<=MaxScrollTop then break;
    // set the field, not the property: no Invalidate while painting
    FScrollTop:=Max(0,MaxScrollTop);
  end;
  if OldScrollTop<>FScrollTop then
    UpdateScrollBar(false);

  // find the first visible logical line and the sub-row within it
  VisualRowToPos(ScrollTop,FirstViewIdx,FirstInternal,FirstSub);
  if FirstViewIdx<0 then FirstViewIdx:=ViewCount; // nothing to paint

  // paint from top to bottom, starting at the first visible view
  y:=-FirstSub*ItemHeight;
  for i:=FirstViewIdx to ViewCount-1 do begin
    if y>ClientHeight then break;
    View:=Views[i];
    if not View.HasContent then continue;

    View.FPaintStamp:=FPaintStamp;
    View.fPaintTop:=y;
    View.fPaintedCount:=0;

    Cnt:=View.Lines.Count;
    Shown:=ViewShownRows(View);
    if i=FirstViewIdx then
      Internal:=FirstInternal
    else
      Internal:=0;

    FirstLineIsNotSelectedMessage:=false;
    SecondLineIsNotSelectedMessage:=false;

    while (Internal<Shown) and (y<ClientHeight) do begin
      if Internal=0 then begin
        // header (single visual row)
        yTop:=y;
        if (y+ItemHeight>0) and (y<ClientHeight) then begin
          NodeRect:=Rect(0,y,ClientWidth,y+ItemHeight);
          Col:=HeaderBackground[View.ToolState];
          Canvas.Brush.Color:=Col;
          Canvas.FillRect(NodeRect);
          DrawText(NodeRect,View.GetHeaderText, View.FSelectedLines.IndexOf(-1)>=0, HeaderTextColor(Col));
          Canvas.Brush.Color:=BackgroundColor;
        end;
        RecordPaintedLine(View,-1,yTop,y+ItemHeight);
        inc(y,ItemHeight);
        inc(Internal);
      end else if Internal<=Cnt then begin
        // message line, may wrap into several visual Rows
        Msg:=Internal-1;
        Line:=View.Lines[Msg];
        IsSelected:=View.FSelectedLines.IndexOf(Msg)>=0;
        ImgIndex:=fUrgencyStyles[Line.Urgency].ImageIndex;
        HasIcon:=(Images<>nil) and (mcoShowMsgIcons in Options)
                 and (ImgIndex>=0) and (ImgIndex<Images.Count);
        if HasIcon then IconW:=fIconWidth else IconW:=0;
        Txt:=GetLineText(Line);
        Rows:=ComputeRowBreaks(Txt,HasIcon,RowStarts);
        Col:=UrgencyStyles[Line.Urgency].Color;
        if Col=clDefault then
          Col:=TextColor;
        yTop:=y;
        for r:=0 to Rows-1 do begin
          if not IsSelected then begin
            if (y>-ItemHeight) and (y<=0) then
              FirstLineIsNotSelectedMessage:=true
            else if (y>0) and (y<=ItemHeight) then begin
              SecondLineIsNotSelectedMessage:=true;
              if FirstLineIsNotSelectedMessage then
                // the view header hint will be painted at the top
                // => draw its shadow now: the background is already painted
                // and the text of this row follows below
                DrawHeaderHintShadow;
            end;
          end;
          RowLeft:=Indent;
          if r>0 then inc(RowLeft,fIconWidth);
          if (y+ItemHeight>0) and (y<ClientHeight) then begin
            if HasIcon and (r=0) then begin
              ImgRes := Images.ResolutionForControl[0, Self];
              ImgRes.Draw(Canvas,
                RowLeft + 1, (y + y + ItemHeight - Images.Height) div 2,
                ImgIndex, gdeNormal);
            end;
            if r=0 then
              inc(RowLeft,IconW);
            NodeRect:=Rect(RowLeft,y,ClientWidth,y+ItemHeight);
            Continued:=r<Rows-1;
            if Continued then
              RowEnd:=RowStarts[r+1]
            else
              RowEnd:=length(Txt)+1;
            DrawVisualRow(NodeRect,Txt,RowStarts[r],RowEnd,Continued,IsSelected,Col);
          end;
          inc(y,ItemHeight);
          if y>ClientHeight then break;
        end;
        // cursor focus rectangle around the whole logical line
        if (Msg=FTextCursorPoint.LineNumber)
        and (View=FTextCursorPoint.View) and (mcsFocused in FStates) then begin
          Canvas.Pen.Style:=psDot;
          Canvas.Pen.Color:=Font.Color;
          Canvas.Line(Indent,yTop,ClientWidth,yTop);
          Canvas.Line(Indent,y-1,ClientWidth,y-1);
          Canvas.Pen.Style:=psSolid;
        end;
        RecordPaintedLine(View,Msg,yTop,y);
        inc(Internal);
      end else begin
        // progress line (single visual row)
        yTop:=y;
        if (y+ItemHeight>0) and (y<ClientHeight) and (View.ProgressLine.Msg<>'') then begin
          NodeRect:=Rect(Indent,y,ClientWidth,y+ItemHeight);
          Col:=UrgencyStyles[View.ProgressLine.Urgency].Color;
          if Col=clDefault then
            Col:=TextColor;
          DrawText(NodeRect,View.ProgressLine.Msg,
                   View.FSelectedLines.IndexOf(Cnt)>=0, Col);
        end;
        RecordPaintedLine(View,Cnt,yTop,y+ItemHeight);
        inc(y,ItemHeight);
        inc(Internal);
      end;
    end;

    if FirstLineIsNotSelectedMessage and SecondLineIsNotSelectedMessage then begin
      // the first two visual Rows are normal messages, not selected
      // => paint view header hint (its shadow was already painted below)
      fHasHeaderHint:=True;
      fHeaderHintView:=View;
      NodeRect:=Rect(0,0,ClientWidth,ItemHeight);
      Canvas.Brush.Color:=HeaderBackground[View.ToolState];
      Canvas.Brush.Style:=bsSolid;
      Canvas.FillRect(NodeRect);
      DrawText(NodeRect,'...'+View.GetHeaderText,false,
        HeaderTextColor(HeaderBackground[View.ToolState]));
      Canvas.Brush.Color:=BackgroundColor;
    end;

    View.fPaintBottom:=y;
  end;

  // call OnPaint
  inherited Paint;
end;

procedure TMessagesCtrl.UpdateScrollBar(InvalidateScrollMax: boolean);
var
  ScrollInfo: TScrollInfo;
begin
  // the scrollbar counts in visual rows (each a regular ItemHeight high)
  if InvalidateScrollMax then
    InvalidateWrapCache;
  // the maximum depends on the content and on the client size
  // => clamp, even when there is no handle yet
  if ScrollTop > ScrollTopMax then
    ScrollTop := ScrollTopMax;
  if not HandleAllocated then exit;

  ScrollInfo.cbSize := SizeOf(ScrollInfo);
  ScrollInfo.fMask := SIF_ALL or SIF_DISABLENOSCROLL;
  ScrollInfo.nMin := 0;
  ScrollInfo.nTrackPos := 0;
  ScrollInfo.nMax := ScrollTopMax+VisiblePageRows-1;
  ScrollInfo.nPage := VisiblePageRows;
  ScrollInfo.nPos := ScrollTop;
  //debugln(['TMessagesCtrl.UpdateScrollBar ScrollTop=',ScrollTop,' ScrollTopMax=',ScrollTopMax]);
  ShowScrollBar(Handle, SB_VERT, True);
  SetScrollInfo(Handle, SB_VERT, ScrollInfo, false);
end;

procedure TMessagesCtrl.UpdateItemHeight;
var
  h: Integer;
begin
  if not HandleAllocated then exit;
  h:=Canvas.TextHeight('Mg')+2;
  if (Images<>nil) and (h<Images.Height+2) then
    h:=Images.Height+2;
  ItemHeight:=h;
end;

procedure TMessagesCtrl.CreateWnd;
begin
  inherited CreateWnd;
  UpdateItemHeight;
  RefreshWrapMetrics;
  InvalidateWrapCache;
  // measurements done before the handle existed used a provisional canvas font
  ClearRowBreaksCache;
  UpdateScrollBar(false);
end;

procedure TMessagesCtrl.DoSetBounds(ALeft, ATop, AWidth, AHeight: integer);
var
  WidthChanged: boolean;
begin
  WidthChanged:=AWidth<>Width;
  inherited DoSetBounds(ALeft, ATop, AWidth, AHeight);
  if WidthChanged then begin
    // wrapping depends on the width -> remeasure
    RefreshWrapMetrics;
    UpdateScrollBar(true);
  end else
    UpdateScrollBar(false);
end;

procedure TMessagesCtrl.Resize;
begin
  inherited Resize;
  if (FViews=nil) or (csDestroying in ComponentState) then exit;
  // The client area can change without DoSetBounds, e.g. when the widgetset
  // adjusts the border or a scrollbar appears. That changes VisiblePageRows and
  // therefore ScrollTopMax => clamp ScrollTop and update the scrollbar.
  UpdateScrollBar(false);
end;

procedure TMessagesCtrl.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  if (FViews=nil) or (csDestroying in ComponentState) then exit;
  // the row height and all text widths depend on the font
  UpdateItemHeight;
  RefreshWrapMetrics;
  // the glyph widths can change without changing the row widths
  ClearRowBreaksCache;
  UpdateScrollBar(true);
  Invalidate;
end;

procedure TMessagesCtrl.MsgCtrlMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: Integer);
var
  lLineFound: boolean;
  logLine: integer;
begin
  lLineFound := GetLineAt(Y,{out}FHintLast.View, logLine);
  if lLineFound then begin
    if logLine<>FHintLast.LineNumber then
      Application.CancelHint;
    FHintLast.LineNumber := logLine;
  end
  else begin
    if FHintLast.LineNumber>cNotALineHint then
      Application.CancelHint;
    FHintLast.LineNumber := cNotALineHint;
  end;
end;

procedure TMessagesCtrl.MsgCtrlShowHint(Sender: TObject; HintInfo: PHintInfo);
begin
  if fUpdateLock > 0 then
    exit;
  if (FHintLast.View=nil) or (FHintLast.LineNumber=cNotALineHint) then
    // No selected 'view' or not specified line
    Application.CancelHint
  else
    with HintInfo^ do begin
      HintStr := FHintLast.View.AsHintString(FHintLast.LineNumber);
      ReshowTimeout := 0;
      HideTimeout := 5000;
    end;
end;

procedure TMessagesCtrl.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  View: TLMsgWndView;
  LineNumber: integer;
begin
  if not Focused and CanFocus then
    SetFocus;
  inherited MouseDown(Button, Shift, X, Y);
  if GetLineAt(Y,View,LineNumber) then begin
    if not (Button in [mbLeft,mbRight]) then Exit;
    if (Button=mbLeft) and (ssCtrl in Shift) then
      ToggleSelectedLine(View, LineNumber)
    else if (Button=mbLeft) and (ssShift in Shift) then
      ExtendSelection(View, LineNumber)
    else if (Button=mbLeft) and (ssAlt in Shift) then
      ToggleSelectedLine(View, LineNumber)
    else begin
      if (Button=mbLeft) or (View.FSelectedLines.IndexOf(LineNumber)=-1) then
      begin
        // note: GetLineAt already returns the header line if the header is
        // drawn on top as a hint
        SelectOne(View,LineNumber);
        StoreSelectedAsSearchStart;
      end;
      if (Button=mbLeft) then begin
        if ((ssDouble in Shift) and (not (mcoSingleClickOpensFile in FOptions)))
        or ((mcoSingleClickOpensFile in FOptions) and ([ssDouble,ssTriple,ssQuad]*Shift=[]))
        then
          OpenSelection;
      end;
    end;
  end;
end;

procedure TMessagesCtrl.KeyDown(var Key: Word; Shift: TShiftState);
var
  View: TLMsgWndView;
  TheLine, PageLen: integer;
begin
  PageLen := Max(1, ClientHeight div ItemHeight);
  if (Key = VK_RETURN) and (Shift = []) then
  begin
    OpenSelection;
    Key := 0;
  end
  else if (Key = VK_P) and (Shift = [ssCtrl]) then
  begin
    case FilenameStyle of
      mwfsShort:    SetFileStyleByMenuCmd(MsgFileStyleRelativeMenuItem);
      mwfsRelative: SetFileStyleByMenuCmd(MsgFileStyleFullMenuItem);
      mwfsFull:     SetFileStyleByMenuCmd(MsgFileStyleShortMenuItem);
    end;
    Key := 0;
  end

  { Copy to Clipboard }
  else if (Key = VK_C) and (Shift = [ssAlt]) then
  begin
    // [Alt+C] - copy the displayed message hint
    if assigned(FHintLast.View) then
    begin
      Clipboard.AsText := FHintLast.View.AsHintString(FHintLast.LineNumber);
      Key := 0;
    end;
  end

  // --- Needed because menu shortcuts are initialized only at popup event. ---
  // ToDo: Find a way to define shortcuts earlier
  else if (Key = VK_C) and (Shift = [ssCtrl]) then           // Copy selected
  begin
    CopySelectedToClipboard(false);
    Key := 0;
  end
  else if (Key = VK_C) and (Shift = [ssCtrl,ssShift]) then   // Copy all
  begin
    CopyAllToClipboard(false);
    Key := 0;
  end
  else if (Key = VK_F) and (Shift = [ssCtrl]) then           // Search
  begin
    TMessagesFrame(Owner).FindMenuItemClick(nil);
    Key := 0;
  end
  else if (Key = VK_S) and (Shift = [ssCtrl,ssShift]) then   // Save
  begin
    SaveToFile(false);
    Key := 0;
  end
  else if (Key = VK_F1) and (Shift = []) then                // Help
  begin
    ExecuteIDECommand(Self, ecContextHelp);
    Key := 0;
  end
  // --------- End of menu shortcut duplicates --------

  { Selection }

  // [Ctrl-A]
  else if (Key = VK_A) and (Shift = [ssCtrl]) then
  begin
    SelectAll;
    Key := 0;
  end
  // [Ctrl-Space]
  else if (Key = VK_SPACE) and (Shift = [ssCtrl]) then
  begin
    ToggleCursorLine;
    Key := 0;
  end
  // [Up]
  else if (Key = VK_UP) and (Shift = []) then
  begin
    MoveByOffset(-1, mcSelect);
    Key := 0;
  end
  else if (Key = VK_UP) and (Shift = [ssShift]) then
  begin
    MoveByOffset(-1, mcExtendSel);
    Key := 0;
  end
  else if (Key = VK_UP) and (Shift = [ssCtrl]) then
  begin
    MoveByOffset(-1, mcCursorOnly);
    Key := 0;
  end
  // [Down]
  else if (Key = VK_DOWN) and (Shift = []) then
  begin
    MoveByOffset(+1, mcSelect);
    Key := 0;
  end
  else if (Key = VK_DOWN) and (Shift = [ssShift]) then
  begin
    MoveByOffset(+1, mcExtendSel);
    Key := 0;
  end
  else if (Key = VK_DOWN) and (Shift = [ssCtrl]) then
  begin
    MoveByOffset(+1, mcCursorOnly);
    Key := 0;
  end
  // [Home]
  else if (Key = VK_HOME) and (Shift = []) then
  begin
    View:=FirstViewWithContext(TheLine);
    SelectOne(View, TheLine);
    Key := 0;
  end
  else if (Key = VK_HOME) and (Shift = [ssShift]) then
  begin
    View:=FirstViewWithContext(TheLine);
    ExtendSelection(View, TheLine);
    Key := 0;
  end
  else if (Key = VK_HOME) and (Shift = [ssCtrl]) then
  begin
    View:=FirstViewWithContext(TheLine);
    MoveCursor(View, TheLine);
    Key := 0;
  end
  // [End]
  else if (Key = VK_END) and (Shift = []) then
  begin
    View:=LastViewWithContext(TheLine);
    SelectOne(View, TheLine);
    Key := 0;
  end
  else if (Key = VK_END) and (Shift = [ssShift]) then
  begin
    View:=LastViewWithContext(TheLine);
    ExtendSelection(View, TheLine);
    Key := 0;
  end
  else if (Key = VK_END) and (Shift = [ssCtrl]) then
  begin
    View:=LastViewWithContext(TheLine);
    MoveCursor(View, TheLine);
    Key := 0;
  end
  // [PageUp]
  else if (Key = VK_PRIOR) and (Shift = []) then
  begin
    MoveByOffset(-PageLen, mcSelect);
    Key := 0;
  end
  else if (Key = VK_PRIOR) and (Shift = [ssShift]) then
  begin
    MoveByOffset(-PageLen, mcExtendSel);
    Key := 0;
  end
  else if (Key = VK_PRIOR) and (Shift = [ssCtrl]) then
  begin
    MoveByOffset(-PageLen, mcCursorOnly);
    Key := 0;
  end
  // [PageDown]
  else if (Key = VK_NEXT) and (Shift = []) then
  begin
    MoveByOffset(+PageLen, mcSelect);
    Key := 0;
  end
  else if (Key = VK_NEXT) and (Shift = [ssShift]) then
  begin
    MoveByOffset(+PageLen, mcExtendSel);
    Key := 0;
  end
  else if (Key = VK_NEXT) and (Shift = [ssCtrl]) then
  begin
    MoveByOffset(+PageLen, mcCursorOnly);
    Key := 0;
  end

  { search }

  // hide search panel (handle shortcut only if visible)
  else if (Key = VK_ESCAPE) and (Shift = []) and
          (TMessagesFrame(Owner).SearchPanel.Visible) then
  begin
    TMessagesFrame(Owner).HideSearch;
    Key := 0;
  end
  // search next
  else if (Key = VK_F3) and (Shift = []) then
  begin
    NextSearchOccurrence(true);
    Key := 0;
  end
  else if (Key = VK_F3) and (Shift = [ssShift]) then
  begin
    NextSearchOccurrence(false);
    Key := 0;
  end;

  { Inherited }

  if Key <> 0 then
    inherited KeyDown(Key, Shift);
end;

procedure TMessagesCtrl.ClearSelections;
var
  i: Integer;
begin
  for i:=0 to ViewCount-1 do
    Views[i].ClearSelection;
  Invalidate;
end;

procedure TMessagesCtrl.ExtendSelection(View: TLMsgWndView; LineNumber: integer);
begin
  ExtendSelection(IndexOfView(View), LineNumber);
end;

procedure TMessagesCtrl.ExtendSelection(ViewInd, LineNumber: integer);
var
  i, StartViewInd: Integer;
  CurView: TLMsgWndView;

  procedure ExtendInView;
  begin
    CurView.ExtendSelection(LineNumber);
    FTextCursorPoint.View:=CurView;
    FTextCursorPoint.LineNumber:=LineNumber;
    fUserSelectedMsg:=true;
  end;

  procedure SelFromBeginningToLine;
  begin
    CurView.ClearSelection;
    CurView.SelLineFirst:=-1;
    ExtendInView;
  end;

  procedure SelFromEndToLine;
  begin
    CurView.ClearSelection;
    CurView.SelLineFirst:=CurView.Lines.Count-1;
    ExtendInView;
  end;

begin
  if ViewInd=-1 then exit;
  StartViewInd:=IndexOfView(FStartSelectionView);
  if (ViewInd>StartViewInd)
  or ((ViewInd=StartViewInd) and (LineNumber>FStartSelectionView.SelLineFirst)) then
  begin
    // Extend downwards
    for i:=0 to ViewCount-1 do begin
      //debugln(['ExtendSelection i=', i, ', ViewInd=', ViewInd, ', StartViewInd=', StartViewInd]);
      CurView:=Views[i];
      if (i<StartViewInd) or (i>ViewInd) then        // Outside of selection.
        CurView.ClearSelection
      else if (i>StartViewInd) and (i<ViewInd) then  // Inside selection.
        CurView.SelectAll(true)
      else if i=StartViewInd then begin              // At start View
        if i=ViewInd then                            // and also at end View
          ExtendInView
        else
          CurView.ExtendSelection(CurView.Lines.Count-1); // Till last line
      end
      else                                           // At end View
        SelFromBeginningToLine;
    end;
  end
  else begin
    // Extend upwards
    for i:=ViewCount-1 downto 0 do begin
      //debugln(['ExtendSelection i=', i, ', ViewInd=', ViewInd, ', StartViewInd=', StartViewInd]);
      CurView:=Views[i];
      if (i>StartViewInd) or (i<ViewInd) then        // Outside of selection.
        CurView.ClearSelection
      else if (i<StartViewInd) and (i>ViewInd) then  // Inside selection.
        CurView.SelectAll(true)
      else if i=StartViewInd then begin              // At start View
        if i=ViewInd then                            // and also at end View
          ExtendInView
        else
          CurView.ExtendSelection(-1);               // Till first line
      end
      else                                           // At end View
        SelFromEndToLine;
    end;
  end;
  ScrollToLine(FTextCursorPoint,true);
  Invalidate;
end;

function TMessagesCtrl.MoveByOffset(Offset: integer; CursorSel: TMsgCursorSelection): boolean;
// returns true if selection changed
var
  View: TLMsgWndView;
  ViewInd, TheLine, LastLine: Integer;

  function UltimateLine(aFirst: boolean): integer;
  begin
    if aFirst then
      Result:=-1                   // First line
    else
      Result:=View.Lines.Count-1;  // Last line
  end;

  procedure SelectView(aViewOffs: integer);
  // Move to previous or next View.
  var
    i: Integer;
  begin
    repeat
      i:=ViewInd+aViewOffs;
      //inc(i, aViewOffs);
      if (aViewOffs>0) and (i>=ViewCount)
      or (aViewOffs<0) and (i<0) then
      begin
        DebugLn(['TMessagesCtrl.MoveByOffset can not go further down/up']);
        Offset:=0;
        TheLine:=UltimateLine(aViewOffs<0);
        exit;
      end;
      ViewInd:=i;
      View:=Views[ViewInd];
    until View.HasContent;
    TheLine:=UltimateLine(aViewOffs>0);
  end;

begin
  Result:=false;
  Assert(Offset<>0, 'Offset=0');
  View:=FTextCursorPoint.View;
  if Assigned(View) then
    TheLine:=FTextCursorPoint.LineNumber
  else begin
    // No selection yet.
    if Offset>0 then begin
      View:=FirstViewWithContext(TheLine);
      if View=nil then exit;
      dec(Offset);
    end else begin
      View:=LastViewWithContext(TheLine);
      if View=nil then exit;
      Inc(Offset);
    end;
    FStartSelectionView:=View;
  end;
  ViewInd:=IndexOfView(View);
  while Offset<>0 do begin
    //DebugLn(['TMessagesCtrl.MoveByOffset LOOP Offset=',Offset, ' ViewIndex=',IndexOfView(View),
    //         ', LineCount=', View.GetShownLineCount(false,true), ', Line=', TheLine]);
    inc(TheLine,Offset);
    LastLine:=View.GetShownLineCount(false,true);
    if Offset>0 then begin
      if TheLine<LastLine then
        Offset:=0
      else begin
        Offset:=TheLine-LastLine;
        SelectView(+1);                // next view
      end;
    end else begin
      if TheLine>=-1 then
        Offset:=0
      else begin
        Offset:=TheLine+2;
        SelectView(-1);                // previous view
      end;
    end;
    //DebugLn(['TMessagesCtrl.MoveByOffset SELECT Offset=',Offset,
    //         ' ViewIndex=',IndexOfView(View),' Line=',TheLine]);
  end;  // while Offset<>0
  case CursorSel of
    mcSelect:     SelectOne(View, TheLine);
    mcExtendSel:  ExtendSelection(ViewInd, TheLine);
    mcCursorOnly: MoveCursor(View, TheLine);
  end;
  Result:=true;
  //DebugLn(['TMessagesCtrl.MoveByOffset END ViewIndex=',IndexOfView(SelectedView),
  //         ' Line=',TheLine]);
end;

procedure TMessagesCtrl.MoveCursor(View: TLMsgWndView; LineNumber: integer);
begin
  if View=nil then exit;
  FTextCursorPoint.View:=View;
  FTextCursorPoint.LineNumber:=LineNumber;
  fUserSelectedMsg:=true;
  ScrollToLine(FTextCursorPoint, True);
  Invalidate;
end;

procedure TMessagesCtrl.ToggleCursorLine;
begin
  if FTextCursorPoint.View=nil then exit;
  FTextCursorPoint.View.ToggleCursorLine(FTextCursorPoint.LineNumber);
  Invalidate;
end;

procedure TMessagesCtrl.ToggleSelectedLine(View: TLMsgWndView; LineNumber: integer);
begin
  if View=nil then exit;
  FTextCursorPoint.View:=View;
  fUserSelectedMsg:=true;
  View.ToggleSelectedLine(LineNumber);
  Invalidate;
end;

procedure TMessagesCtrl.SelectAll;
var
  i: Integer;
begin
  for i:=0 to ViewCount-1 do
    Views[i].SelectAll(true);
  Invalidate;
end;

procedure TMessagesCtrl.SelectOne(MsgPoint: TMsgPoint);
begin
  SelectOne(MsgPoint.View, MsgPoint.LineNumber);
end;

procedure TMessagesCtrl.SelectOne(View: TLMsgWndView; LineNumber: integer);
begin
  if View = nil then exit;
  ClearSelections;
  FTextCursorPoint.View:=View;
  FTextCursorPoint.LineNumber:=LineNumber;
  // the automatic callers reset this
  fUserSelectedMsg:=true;
  FStartSelectionView:=View;
  View.SelLineFirst:=LineNumber;
  ScrollToLine(FTextCursorPoint,true);
end;

procedure TMessagesCtrl.SelectMsgLine(Msg: TMessageLine);
begin
  if Assigned(Msg) and Assigned(Msg.Lines) and (Msg.Lines.Owner is TLMsgWndView) then
    SelectOne(TLMsgWndView(Msg.Lines.Owner), Msg.Index)
  else begin
    FTextCursorPoint.View:=nil;
    fUserSelectedMsg:=false;
    ClearSelections;
  end;
end;

function TMessagesCtrl.GetSelectedMsg: TMessageLine;
// Return the first selected message.
var
  View: TLMsgWndView;
  Line: Integer;
begin
  Result:=nil;
  View:=FTextCursorPoint.View;
  if View=nil then exit;
  Line:=View.SelLineFirst;
  if Line<0 then exit;
  if Line<View.Lines.Count then
    Result:=View.Lines[Line]
  else if View.ProgressLine.Msg<>'' then begin
    Assert(Line=View.Lines.Count, 'TMessagesCtrl.GetSelectedMsg: Line is too big.');
    Result:=View.ProgressLine;
  end;
end;

function TMessagesCtrl.FirstViewWithContext(out Line: integer): TLMsgWndView;
var
  i: Integer;
begin
  i:=0;
  while i<ViewCount do begin
    if Views[i].HasContent then begin
      Line:=-1;                   // First line
      exit(Views[i]);
    end;
    inc(i);
  end;
  Result:=nil;
end;

function TMessagesCtrl.LastViewWithContext(out Line: integer): TLMsgWndView;
var
  i: Integer;
begin
  i:=ViewCount-1;
  while i>=0 do begin
    if Views[i].HasContent then begin
      Line:=Views[i].Lines.Count-1;   // Last line
      exit(Views[i]);
    end;
    dec(i);
  end;
  Result:=nil;
end;

function TMessagesCtrl.ViewsHaveContent: Boolean;
var
  i: Integer;
begin
  i:=0;
  while i<ViewCount do begin
    if Views[i].HasContent then
      exit(True);
    inc(i);
  end;
  Result:=False;
end;

function TMessagesCtrl.ViewsAreRunning: Boolean;
var
  i: Integer;
begin
  i:=0;
  while i<ViewCount do begin
    if Views[i].Running then
      exit(True);
    inc(i);
  end;
  Result:=False;
end;

function TMessagesCtrl.NextSearchOccurrence(Downwards: boolean): boolean;
var
  FoundP: TMsgPoint;
begin
  StoreSelectedAsSearchStart;
  Result:=SearchNext(FTextCursorPoint,true,Downwards,FoundP);
  if not Result then exit;
  SelectOne(FoundP);
end;

function TMessagesCtrl.SearchNext(StartPoint: TMsgPoint;
  SkipStart, Downwards: boolean; out FoundPoint: TMsgPoint): boolean;
var
  CurView: TLMsgWndView;
  CurLine: Integer;
  CurViewLineCnt: integer;
  Txt: String;

  function Next: boolean;
  var
    i: Integer;
  begin
    if Downwards then begin
      inc(CurLine);
      if CurLine>=CurViewLineCnt then begin
        i:=IndexOfView(CurView);
        repeat
          inc(i);
          if i>=ViewCount then exit(false);
          CurView:=Views[i];
        until CurView.HasContent;
        CurLine:=-1;
        CurViewLineCnt:=CurView.GetShownLineCount(true,true);
      end;
    end else begin
      dec(CurLine);
      if CurLine<-1 then begin
        i:=IndexOfView(CurView);
        repeat
          dec(i);
          if i<0 then exit(false);
          CurView:=Views[i];
        until CurView.HasContent;
        CurViewLineCnt:=CurView.GetShownLineCount(true,true);
        CurLine:=CurViewLineCnt-1;
      end;
    end;
    Result:=true;
  end;

begin
  Result:=false;
  FoundPoint.View:=nil;
  FoundPoint.LineNumber:=-1;
  if ViewCount=0 then exit;
  if StartPoint.View=nil then begin
    // use default start
    if Downwards then begin
      StartPoint.View:=Views[0];
      StartPoint.LineNumber:=-1;
    end else begin
      StartPoint.View:=Views[ViewCount-1];
      StartPoint.LineNumber:=StartPoint.View.GetShownLineCount(true,true);
    end;
  end;
  CurView:=StartPoint.View;
  CurLine:=StartPoint.LineNumber;
  CurViewLineCnt:=CurView.GetShownLineCount(true,true);
  // skip invalid line numbers
  if CurLine<-1 then begin
    SkipStart:=false;
    if Downwards then
      CurLine:=-1
    else if not Next then
      exit;
  end else if CurLine>=CurViewLineCnt then begin
    SkipStart:=false;
    if Downwards then begin
      if not Next then exit;
    end else
      CurLine:=CurViewLineCnt-1;
  end;
  // skip invalid views
  if not CurView.HasContent then begin
    SkipStart:=false;
    if not Next then exit;
  end;
  // skip start
  if SkipStart then
    if not Next then exit;
  // search
  repeat
    if CurLine<0 then
      Txt:=CurView.GetHeaderText
    else if CurLine<CurView.Lines.Count then
      Txt:=GetLineText(CurView.Lines[CurLine])
    else
      Txt:=CurView.ProgressLine.Msg;
    Txt:=UTF8LowerCase(Txt);
    if Pos(fLastLoSearchText,Txt)>0 then begin
      FoundPoint.View:=CurView;
      FoundPoint.LineNumber:=CurLine;
      exit(true);
    end;
  until not Next;
end;

function TMessagesCtrl.SearchNextUrgent(StartPoint: TMsgPoint; SkipStart,
  Downwards: boolean; aMinUrgency: TMessageLineUrgency; WithSrcPos: boolean;
  out FoundPoint: TMsgPoint): boolean;
var
  CurView: TLMsgWndView;
  CurLine: Integer;
  CurViewLineCnt: integer;
  MsgLine: TMessageLine;

  function Next: boolean;
  var
    i: Integer;
  begin
    if Downwards then begin
      inc(CurLine);
      if CurLine>=CurViewLineCnt then begin
        i:=IndexOfView(CurView);
        repeat
          inc(i);
          if i>=ViewCount then exit(false);
          CurView:=Views[i];
        until CurView.HasContent;
        CurLine:=-1;
        CurViewLineCnt:=CurView.GetShownLineCount(true,true);
      end;
    end else begin
      dec(CurLine);
      if CurLine<-1 then begin
        i:=IndexOfView(CurView);
        repeat
          dec(i);
          if i<0 then exit(false);
          CurView:=Views[i];
        until CurView.HasContent;
        CurViewLineCnt:=CurView.GetShownLineCount(true,true);
        CurLine:=CurViewLineCnt-1;
      end;
    end;
    Result:=true;
  end;

begin
  Result:=false;
  FoundPoint.View:=nil;
  FoundPoint.LineNumber:=-1;
  if ViewCount=0 then exit;
  if StartPoint.View=nil then begin
    // use default start
    if Downwards then begin
      StartPoint.View:=Views[0];
      StartPoint.LineNumber:=-1;
    end else begin
      StartPoint.View:=Views[ViewCount-1];
      StartPoint.LineNumber:=StartPoint.View.GetShownLineCount(true,true);
    end;
  end;
  CurView:=StartPoint.View;
  CurLine:=StartPoint.LineNumber;
  CurViewLineCnt:=CurView.GetShownLineCount(true,true);
  // skip invalid line numbers
  if CurLine<-1 then begin
    SkipStart:=false;
    if Downwards then
      CurLine:=-1
    else if not Next then
      exit;
  end else if CurLine>=CurViewLineCnt then begin
    SkipStart:=false;
    if Downwards then begin
      if not Next then exit;
    end else
      CurLine:=CurViewLineCnt-1;
  end;
  // skip invalid views
  if not CurView.HasContent then begin
    SkipStart:=false;
    if not Next then exit;
  end;
  // skip start
  if SkipStart then
    if not Next then exit;
  // search
  repeat
    if (CurLine>=0) and (CurLine<CurView.Lines.Count) then begin
      MsgLine:=CurView.Lines[CurLine];
      if MsgLine.Urgency>=aMinUrgency then begin
        if (not WithSrcPos) or MsgLine.HasSourcePosition then begin
          FoundPoint.View:=CurView;
          FoundPoint.LineNumber:=CurLine;
          exit(true);
        end;
      end;
    end;
  until not Next;
end;

function TMessagesCtrl.SelectFirstUrgentMessage(
  aMinUrgency: TMessageLineUrgency; WithSrcPos: boolean): boolean;
var
  FoundP: TMsgPoint;
begin
  Result:=false;
  if ViewCount=0 then exit;
  if not SearchNextUrgent(MsgPointDefault,false,true,aMinUrgency,WithSrcPos,FoundP)
  then exit;
  SelectOne(FoundP);
  Result:=true;
end;

function TMessagesCtrl.SelectNextUrgentMessage(aMinUrgency: TMessageLineUrgency;
  WithSrcPos: boolean; Downwards: boolean): boolean;
var
  FoundP: TMsgPoint;
begin
  Result:=false;
  if not SearchNextUrgent(FTextCursorPoint,true,Downwards,aMinUrgency,WithSrcPos,FoundP)
  then exit;
  SelectOne(FoundP);
  Result:=true;
end;

function TMessagesCtrl.GetLineText(Line: TMessageLine): string;
begin
  // 'filename(line,column) '
  case FilenameStyle of
  mwfsShort: Result:=Line.GetShortFilename;
  mwfsRelative: Result:=Line.GetRelativeFilename
  else Result:=Line.GetFullFilename;
  end;
  if Line.Line>0 then begin
    Result+='('+IntToStr(Line.Line)+','+IntToStr(Line.Column)+')';
  end;
  if Result<>'' then
    Result+=' ';

  // 'error: '
  if Line.Urgency<>mluImportant then
    Result+=UrgencyToStr(Line.Urgency)+': ';

  // message id
  if (mcoShowMessageID in Options) and (Line.MsgID<>0) then
   Result+='('+IntToStr(Line.MsgID)+') ';

  // message
  if (mcoShowTranslated in Options) and (Line.TranslatedMsg<>'') then
    Result+=Line.TranslatedMsg
  else
    Result+=Line.Msg;
end;

function TMessagesCtrl.FindUnfinishedView: TLMsgWndView;
var
  i: Integer;
begin
  for i:=0 to ViewCount-1 do begin
    Result:=Views[i];
    //debugln(['TMessagesCtrl.FindUnfinishedView ',i,' ',ViewCount,' caption="',Result.Caption,'" Result.Tool=',dbgsname(Result.Tool)]);
    if not Result.HasFinished then exit;
  end;
  Result:=nil;
end;

function TMessagesCtrl.GetLastViewWithContent: TLMsgWndView;
var
  i: Integer;
begin
  i:=ViewCount-1;
  while i>=0 do begin
    Result:=Views[i];
    if Result.HasContent then exit;
    dec(i);
  end;
  Result:=nil;
end;

procedure TMessagesCtrl.ScrollToLine(MsgPoint: TMsgPoint; FullyVisible: boolean);
begin
  ScrollToLine(MsgPoint.View, MsgPoint.LineNumber, FullyVisible);
end;

procedure TMessagesCtrl.ScrollToLine(View: TLMsgWndView; LineNumber: integer;
  FullyVisible: boolean);
// ScrollTop counts in visual rows
var
  aRrow, aLineRows, n: Integer;
  MinScrollTop: integer;
  MaxScrollTop: Integer;
begin
  if View=nil then exit;
  // clamp to the last existing line: -1 is the header, Lines.Count-1 the last
  // message, Lines.Count the progress line. Scrolling to the row *behind* the
  // last one would move the viewport one row too far.
  if LineNumber>=View.GetShownLineCount(false,true) then
    LineNumber:=View.GetShownLineCount(false,true)-1;
  EnsureWrapWindows;
  aRrow:=GetLineTop(View,LineNumber,false);   // first visual aRrow of the line
  if LineNumber<0 then
    aLineRows:=1
  else if LineNumber<View.Lines.Count then
    aLineRows:=LineRowCount(View,LineNumber)
  else
    aLineRows:=1;
  n:=VisiblePageRows;
  if FullyVisible then begin
    MinScrollTop:=Max(0,aRrow+aLineRows-n);
    MaxScrollTop:=aRrow;
  end else begin
    MinScrollTop:=Max(0,aRrow-(n-1));
    MaxScrollTop:=aRrow+aLineRows-1;
  end;
  if MaxScrollTop<MinScrollTop then
    MaxScrollTop:=MinScrollTop;
  //debugln(['TMessagesCtrl.ScrollToLine ',LineNumber,' row=',aRrow,' Min=',MinScrollTop,' Max=',MaxScrollTop]);
  aRrow:=Max(Min(ScrollTop,MaxScrollTop),MinScrollTop);
  ScrollTop:=aRrow;
end;

function TMessagesCtrl.GetLineTop(View: TLMsgWndView; LineNumber: integer;
  Scrolled: boolean): integer;
// returns the global visual-row index of the first visual row of LineNumber
var
  i, k, minLN: Integer;
  CurView: TLMsgWndView;
  Node: TAVLTreeNode;
  c: TWrapChunk;
begin
  Result:=0;
  if View=nil then exit;
  for i:=0 to ViewCount-1 do begin
    CurView:=Views[i];
    if CurView=View then break;
    inc(Result,ViewApproxVisualRows(CurView));
  end;
  if LineNumber>=0 then begin
    inc(Result); // header row
    minLN:=LineNumber;
    if minLN>View.Lines.Count then
      minLN:=View.Lines.Count;
    inc(Result,minLN); // one row per preceding message line (baseline)
    // add the extra rows of measured (wrapped) preceding lines
    Node:=FirstWrapChunkNode(View);
    while Node<>nil do begin
      c:=TWrapChunk(Node.Data);
      if c.View<>View then break;
      for k:=0 to length(c.RowCounts)-1 do
        if c.FirstLine+k<minLN then
          inc(Result,c.RowCounts[k]-1);
      Node:=Node.Successor;
    end;
  end;
  if Scrolled then
    dec(Result,ScrollTop);
end;

procedure TMessagesCtrl.BeginUpdate;
begin
  inc(fUpdateLock);
end;

procedure TMessagesCtrl.EndUpdate;
begin
  if fUpdateLock=0 then
    raise Exception.Create('');
  dec(fUpdateLock);
end;

procedure TMessagesCtrl.EraseBackground(DC: HDC);
begin
  // everything is painted, so erasing the background is not needed
end;

procedure TMessagesCtrl.ApplyEnvironmentOptions;
var
  NewOptions: TMsgCtrlOptions;
  u: TMessageLineUrgency;

  procedure SetOption(Option: TMsgCtrlOption; State: boolean);
  begin
    if State then
      NewOptions:=NewOptions+[Option]
    else
      NewOptions:=NewOptions-[Option];
  end;

begin
  for u in TMessageLineUrgency do
    UrgencyStyles[u].Color:=EnvironmentGuiOpts.MsgColors[u];
  BackgroundColor:=EnvironmentGuiOpts.MsgViewColors[mwBackground];
  HeaderBackground[lmvtsRunning]:=EnvironmentGuiOpts.MsgViewColors[mwRunning];
  HeaderBackground[lmvtsSuccess]:=EnvironmentGuiOpts.MsgViewColors[mwSuccess];
  HeaderBackground[lmvtsFailed]:=EnvironmentGuiOpts.MsgViewColors[mwFailed];
  TextColor:=EnvironmentGuiOpts.MsgViewColors[mwTextColor];
  NewOptions:=Options;
  SetOption(mcoSingleClickOpensFile,not EnvironmentGuiOpts.PreferDoubleClick);
  SetOption(mcoShowMsgIcons,EnvironmentGuiOpts.ShowMessagesIcons);
  SetOption(mcoShowTranslated,EnvironmentGuiOpts.MsgViewShowTranslations);
  SetOption(mcoAlwaysDrawFocused,EnvironmentGuiOpts.MsgViewAlwaysDrawFocused);
  Options:=NewOptions;
  FilenameStyle:=EnvironmentGuiOpts.MsgViewFilenameStyle;
  WordWrap:=EnvironmentGuiOpts.MsgViewWordWrap;
end;

function TMessagesCtrl.IndexOfView(View: TLMsgWndView): integer;
begin
  if (View=nil) or (View.Control<>Self) then
    Result:=-1
  else
    Result:=View.Index;
end;

procedure TMessagesCtrl.ClearViews(OnlyFinished: boolean);
var
  i: Integer;
  View: TLMsgWndView;
begin
  // a new run starts -> auto scroll again
  fAutoScrollStopped:=false;
  fFailedView:=nil;
  fUserSelectedMsg:=false;
  if OnlyFinished then begin
    for i:=ViewCount-1 downto 0 do begin
      if i>=ViewCount then continue;
      View:=Views[i];
      if View.HasFinished then
        View.Free;
    end;
  end else begin
    while ViewCount>0 do
      Views[0].Free;
  end;
end;

procedure TMessagesCtrl.RemoveView(View: TLMsgWndView);
begin
  if FViews.IndexOf(View)<0 then exit;
  FViews.Remove(View);
  View.FControl:=nil;
  View.FIndex:=-1;
  UpdateViewIndices;
  View.OnChanged:=nil;
  if fLastSearchStart.View=View then
    fLastSearchStart.View:=nil;
  if FTextCursorPoint.View=View then begin
    FTextCursorPoint.View:=nil;
    fUserSelectedMsg:=false;
  end;
  if fFailedView=View then begin
    fFailedView:=nil;
    fAutoScrollStopped:=false;
  end;
  UpdateScrollBar(true);
  Invalidate;
  NotifyMsgCountsChanged;
end;

function TMessagesCtrl.GetUrgentMsgCount(aMinUrgency: TMessageLineUrgency): integer;
// (main thread) number of shown messages of this urgency or higher, over all views
var
  i: Integer;
  u: TMessageLineUrgency;
  Lines: TMessageLines;
begin
  Result:=0;
  for i:=0 to ViewCount-1 do begin
    Lines:=Views[i].Lines;
    for u:=aMinUrgency to high(TMessageLineUrgency) do
      inc(Result,Lines.UrgencyCounts[u]);
  end;
end;

function TMessagesCtrl.GetView(aCaption: string; CreateIfNotExist: boolean): TLMsgWndView;
var
  i: Integer;
  CheckingView: TLMsgWndView;
begin
  Result:=nil;
  for i:=0 to ViewCount-1 do begin
    Result:=Views[i];
    if UTF8CompareStr(aCaption,Result.Caption)=0 then exit;
  end;
  if not CreateIfNotExist then
    exit(nil);
  // a new item replaces the "Checking ..." placeholder
  CheckingView:=GetView(lisCheckingFiles,false);
  if CheckingView<>nil then
    CheckingView.Free;
  Result:=TLMsgWndView.Create(Self);
  Result.FControl:=Self;
  Result.Caption:=aCaption;
  Result.ViewFilter.Assign(ActiveFilter);
  Result.FIndex:=FViews.Add(Result);
  FreeNotification(Result);
  Result.OnChanged:=@ViewChanged;
  fSomeViewsRunning:=true;
end;

function TMessagesCtrl.GetLineAt(Y: integer; out View: TLMsgWndView;
  out Line: integer): boolean;
var
  i, k: Integer;
begin
  if fHasHeaderHint and (fHeaderHintView<>nil) and (Y>=0) and (Y<ItemHeight) then begin
    // the view header is painted on top of the first visual row, hiding the
    // message line below it => return the header line
    View:=fHeaderHintView;
    Line:=-1;
    exit(true);
  end;
  for i:=0 to ViewCount-1 do begin
    View:=Views[i];
    if View.FPaintStamp<>FPaintStamp then continue;
    if (View.fPaintTop>Y) or (View.fPaintBottom<Y) then continue;
    // a logical line can span several visual rows -> use the painted extents
    for k:=0 to View.fPaintedCount-1 do
      if (Y>=View.fPaintedLines[k].YTop) and (Y<View.fPaintedLines[k].YBottom) then begin
        Line:=View.fPaintedLines[k].LogLine;
        exit(true);
      end;
  end;
  View:=nil;
  Line:=-1;
  Result:=false;
end;

function TMessagesCtrl.ScrollLeftMax: integer;
begin
  Result:=0;
end;

function TMessagesCtrl.ScrollTopMax: integer;
// maximum ScrollTop as an approximate global visual-row index
begin
  EnsureWrapWindows;
  Result:=Max(0,ApproxTotalVisualRows-VisiblePageRows);
end;

procedure TMessagesCtrl.StoreSelectedAsSearchStart;
begin
  fLastLoSearchText:=UTF8LowerCase(FSearchText);
  fLastSearchStart:=FTextCursorPoint;
end;

function TMessagesCtrl.OpenSelection: boolean;
var
  Msg: TMessageLine;
begin
  Result:=false;
  if not Assigned(OnOpenMessage) then exit;
  Msg:=GetSelectedMsg;
  if Msg=nil then exit;
  Result:=OnOpenMessage(Self,Msg);
end;

procedure TMessagesCtrl.CreateMarksForFile(aSynEdit: TSynEdit;
  aFilename: string; DeleteOld: boolean);
var
  i: Integer;
  Lines: TMessageLines;
  Line: TMessageLine;
begin
  if DeleteOld then
    SourceMarks.RemoveMarks(aSynEdit);
  for i:=0 to ViewCount-1 do begin
    Lines:=Views[i].Lines;
    for Line in Lines.EnumerateFile(aFilename,0,High(Integer)) do begin
      //debugln(['TMessagesCtrl.CreateMarksForFile ',GetLineText(Line)]);
      CreateSourceMark(Line,aSynEdit);
    end;
  end;
end;

function TMessagesCtrl.ApplySrcChanges(Changes: TETSingleSrcChanges): boolean;
var
  i: Integer;
begin
  Result:=false;
  //debugln(['TMessagesCtrl.ApplySrcChanges ViewCount=',ViewCount]);
  for i:=0 to ViewCount-1 do
    if Views[i].ApplySrcChanges(Changes) then
      Result:=true;
  if Result then
    Invalidate;
end;

procedure UpdateQuickFixes(CurLine: TMessageLine);
begin
  // delete old
  MsgQuickFixMenuSection.Clear;
  // create items
  if CurLine<>nil then begin
    IDEQuickFixes.SetMsgLines(CurLine);
    IDEQuickFixes.OnPopupMenu(MsgQuickFixMenuSection);
  end;
  //MsgQuickFixMenuSection.Visible:=MsgQuickFixMenuSection.Count>0;
end;

{ TMessagesFrame }

procedure TMessagesFrame.UpdateRemoveCompOptHideMsgItems;
var
  i, Cnt: Integer;
  View: TLMsgWndView;
  ToolData: TIDEExternalToolData;
  IDETool: TObject;
  CompOpts: TBaseCompilerOptions;
  Flag: PCompilerMsgIdFlag;
  Pkg: TIDEPackage;
  Item: TIDEMenuCommand;
  ModuleName, Pattern: String;
begin
  // create one menuitem per compiler option
  Cnt:=0;
  for i:=0 to ViewCount-1 do begin
    View:=Views[i];
    if View.Tool=nil then continue;
    ToolData:=TIDEExternalToolData(View.Tool.Data);
    if not (ToolData is TIDEExternalToolData) then continue;
    IDETool:=ExternalToolList.GetIDEObject(ToolData);
    if IDETool=nil then continue;
    if IDETool is TLazProject then begin
      CompOpts:=TLazProject(IDETool).LazCompilerOptions as TBaseCompilerOptions;
      ModuleName:=lisProjectOption;
    end else if IDETool is TIDEPackage then begin
      Pkg:=TIDEPackage(IDETool);
      CompOpts:=Pkg.LazCompilerOptions as TBaseCompilerOptions;
      ModuleName:=Format(lisPackageOption, [Pkg.Name]);
    end else
      continue;
    for Flag in CompOpts.IDEMessageFlags do begin
      if Flag^.Flag<>cfvHide then continue;
      if Cnt>=MsgRemoveCompOptHideMenuSection.Count then begin
        Item:=RegisterIDEMenuCommand(MsgRemoveCompOptHideMenuSection,'RemoveCompOptHideMsg'+IntToStr(Cnt),'');
        Item.OnClick:=@RemoveCompOptHideMsgClick;
      end else begin
        Item:=MsgRemoveCompOptHideMenuSection.Items[Cnt] as TIDEMenuCommand;
      end;
      Item.Tag:=Flag^.MsgId;
      Item.UserTag:=PtrUInt(ToolData);
      Pattern:=GetMsgPattern(SubToolFPC,Flag^.MsgID,true,40);
      Item.Caption:=ModuleName+': '+Pattern;
      inc(Cnt);
    end;
  end;
  MsgRemoveCompOptHideMenuSection.Visible:=Cnt>0;
  // delete old menu items
  while MsgRemoveCompOptHideMenuSection.Count>Cnt do
    MsgRemoveCompOptHideMenuSection[Cnt].Free;
end;

procedure TMessagesFrame.UpdateRemoveMsgTypeFilterItems;
var
  i, Cnt: Integer;
  FilterItem: TLMVFilterMsgType;
  Item: TIDEMenuCommand;
begin
  // create one menuitem per filter item
  Cnt:=FMessagesCtrl.ActiveFilter.FilterMsgTypeCount;
  MsgRemoveMsgTypeFilterMenuSection.Visible:=Cnt>0;
  for i:=0 to Cnt-1 do begin
    if i>=MsgRemoveFilterMsgOneTypeMenuSection.Count then begin
      Item:=RegisterIDEMenuCommand(MsgRemoveFilterMsgOneTypeMenuSection,'MsgRemoveMsgOfTypeFilter'+IntToStr(i),'');
      Item.Tag:=i;
      Item.OnClick:=@RemoveFilterMsgTypeClick;
    end else
      Item:=MsgRemoveFilterMsgOneTypeMenuSection.Items[i] as TIDEMenuCommand;
    FilterItem:=FMessagesCtrl.ActiveFilter.FilterMsgTypes[i];
    Item.Caption:=GetMsgPattern(FilterItem.SubTool,FilterItem.MsgID,true,40);
  end;
  // delete old menu items
  while MsgRemoveFilterMsgOneTypeMenuSection.Count>Cnt do
    MsgRemoveFilterMsgOneTypeMenuSection[Cnt].Free;
  MsgRemoveFilterAllMsgTypesMenuItem.OnClick:=@ClearFilterMsgTypesMenuItemClick;
end;

procedure TMessagesFrame.UpdateFilterItems;
var
  i, Cnt: Integer;
  Filter: TLMsgViewFilter;
  Item: TIDEMenuCommand;
begin
  Cnt:=FMessagesCtrl.Filters.Count;
  for i:=0 to Cnt-1 do begin
    Filter:=FMessagesCtrl.Filters[i];
    if i>=MsgSelectFilterMenuSection.Count then begin
      Item:=RegisterIDEMenuCommand(MsgSelectFilterMenuSection,'MsgSelectFilter'+IntToStr(i),'');
      Item.Tag:=i;
      Item.OnClick:=@SelectFilterClick;
    end else
      Item:=MsgSelectFilterMenuSection[i] as TIDEMenuCommand;
    Item.Caption:=Filter.Caption;
    Item.Checked:=Filter=FMessagesCtrl.ActiveFilter;
  end;
  // delete old menu items
  while MsgSelectFilterMenuSection.Count>Cnt do
    MsgSelectFilterMenuSection[Cnt].Free;
  MsgAddFilterMenuItem.OnClick:=@AddFilterMenuItemClick;
end;

procedure TMessagesFrame.ShowHideFpcMenuItems(aShow: Boolean);
begin
  MsgQuickFixMenuSection.Visible:=aShow;
  MsgFilterMsgOfTypeMenuItem.Visible:=aShow;
  MsgRemoveCompOptHideMenuSection.Visible:=aShow;
  MsgRemoveMsgTypeFilterMenuSection.Visible:=aShow;
  MsgFilterBelowMenuSection.Visible:=aShow;
  MsgFilterHintsWithoutPosMenuItem.Visible:=aShow;
  MsgCustomFilterMenuSection.Visible:=aShow;
  MsgAboutSection.Visible:=aShow;
end;

procedure TMessagesFrame.MsgCtrlPopupMenuPopup(Sender: TObject);
var
  View: TLMsgWndView;
  MinUrgency: TMessageLineUrgency;
  ToolData: TIDEExternalToolData;
  Line: TMessageLine;
  i, LineNumber: Integer;
  HasText, HasFilename, HasContent, Running, CanFilterMsgType, FpcMsg: Boolean;
  MsgType, ToolCaption: String;
begin
  MessagesMenuRoot.MenuItem:=MsgCtrlPopupMenu.Items;
  HasText:=false;
  HasFilename:=false;
  MsgType:='';
  CanFilterMsgType:=false;
  FpcMsg:=false;
  Line:=nil;
  HasContent:=FMessagesCtrl.ViewsHaveContent;
  Running:=FMessagesCtrl.ViewsAreRunning;
  // Find
  MsgFindMenuItem.OnClick:=@FindMenuItemClick;
  MsgFindMenuItem.MenuItem.ShortCut:=ShortCut(VK_F, [ssCtrl]);
  // check selection
  View:=FMessagesCtrl.FTextCursorPoint.View;
  if View=nil then                  // no line selected => use last visible View
    View:=FMessagesCtrl.GetLastViewWithContent;
  if View<>nil then begin
    for i:=0 to View.FSelectedLines.Count-1 do begin
      LineNumber:=View.FSelectedLines[i];
      if LineNumber=-1 then begin                // header line
        if StartsStr('Compile', View.Caption)
        or StartsStr('Build', View.Caption) then
          FpcMsg:=True;
      end
      else begin
        if LineNumber=View.Lines.Count then
          Line:=View.ProgressLine                // progress line
        else
          Line:=View.Lines[LineNumber];          // normal messages
        if Line.Filename<>'' then
          HasFilename:=True;
        if Line.Msg<>'' then
          HasText:=True;
        if (Line.SubTool<>'') and (Line.MsgID<>0) then begin
          FpcMsg:=True;
          MsgType:=GetMsgPattern(Line.SubTool,Line.MsgID,true,40);
          CanFilterMsgType:=ord(Line.Urgency)<ord(mluError);
        end;
      end;
    end;
  end;
  // Copying
  MsgCopyMsgMenuItem.Enabled := HasText;
  MsgCopyMsgMenuItem.OnClick := @CopyMsgMenuItemClick;
  MsgCopyMsgMenuItem.MenuItem.ShortCut := ShortCut(VK_C, [ssCtrl]);
  MsgCopyFilenameMenuItem.Enabled := HasFilename;
  MsgCopyFilenameMenuItem.OnClick := @CopyFilenameMenuItemClick;
  MsgCopyAllMenuItem.Enabled := not Running;
  MsgCopyAllMenuItem.OnClick := @CopyAllMenuItemClick;
  MsgCopyAllMenuItem.MenuItem.ShortCut := ShortCut(VK_C, [ssCtrl, ssShift]);
  MsgCopyShownMenuItem.Enabled := HasContent;
  MsgCopyShownMenuItem.OnClick := @CopyShownMenuItemClick;
  // Save, clear, options
  MsgSaveAllToFileMenuItem.Enabled := not Running;
  MsgSaveAllToFileMenuItem.OnClick := @SaveAllToFileMenuItemClick;
  MsgSaveAllToFileMenuItem.MenuItem.ShortCut := ShortCut(VK_S, [ssCtrl, ssShift]);
  MsgSaveShownToFileMenuItem.Enabled := HasContent;
  MsgSaveShownToFileMenuItem.OnClick := @SaveShownToFileMenuItemClick;
  MsgClearMenuItem.Enabled := View <> nil;
  MsgClearMenuItem.OnClick := @ClearMenuItemClick;
  MsgOptionsMenuItem.OnClick := @MoreOptionsMenuItemClick;

  // FPC Options
  MsgFileStyleShortMenuItem   .Checked := FMessagesCtrl.FilenameStyle = mwfsShort;
  MsgFileStyleRelativeMenuItem.Checked := FMessagesCtrl.FilenameStyle = mwfsRelative;
  MsgFileStyleFullMenuItem    .Checked := FMessagesCtrl.FilenameStyle = mwfsFull;
  MsgFileStyleShortMenuItem   .OnClick := @FileStyleMenuItemClick;
  MsgFileStyleRelativeMenuItem.OnClick := @FileStyleMenuItemClick;
  MsgFileStyleFullMenuItem    .OnClick := @FileStyleMenuItemClick;
  MsgShowIDMenuItem.Checked := mcoShowMessageID  in FMessagesCtrl.Options;
  MsgShowIDMenuItem.OnClick := @ShowIDMenuItemClick;
  MsgTranslateMenuItem.Checked := mcoShowTranslated in FMessagesCtrl.Options;
  // Update Translation Caption based on the selected messages file.
  ToolCaption := EnvironmentOptions.CompilerMessagesFilename;
  if ToolCaption <> '' then
    MsgTranslateMenuItem.Caption := Format(dlgTranslateUsing,[ExtractFileName(ToolCaption)])
  else begin
    MsgTranslateMenuItem.Checked := false;
    MsgTranslateMenuItem.Enabled := false;
    MsgTranslateMenuItem.Caption := dlgTranslateWithHint;
  end;
  MsgTranslateMenuItem.OnClick := @TranslateMenuItemClick;

  // FPC specific menu items.
  ShowHideFpcMenuItems(FpcMsg);
  if not FpcMsg then             // This is a user defined external tool.
    Exit;                        // Don't process FPC compilation specific stuff.

  // Filtering
  if CanFilterMsgType then begin
    MsgFilterMsgOfTypeMenuItem.Caption:=Format(lisFilterAllMessagesOfType, [MsgType]);
    MsgFilterMsgOfTypeMenuItem.Visible:=true;
  end else begin
    //assign default caption if item is not visible (needed for EditorToolBar)
    MsgFilterMsgOfTypeMenuItem.Caption:=lisFilterAllMessagesOfCertainType;
    MsgFilterMsgOfTypeMenuItem.Visible:=false;
  end;
  MsgFilterMsgOfTypeMenuItem.OnClick:=@FilterMsgOfTypeMenuItemClick;
  MsgFilterHintsWithoutPosMenuItem.Checked:=FMessagesCtrl.ActiveFilter.FilterNotesWithoutPos;
  MsgFilterHintsWithoutPosMenuItem.OnClick:=@FilterHintsWithoutPosMenuItemClick;

  // Urgency
  MinUrgency:=FMessagesCtrl.ActiveFilter.MinUrgency;
  MsgFilterNoneMenuItem    .Checked := MinUrgency in [mluNone..mluDebug];
  MsgFilterDebugMenuItem   .Checked := MinUrgency in [mluVerbose3..mluVerbose];
  MsgFilterVerboseMenuItem .Checked := MinUrgency = mluHint;
  MsgFilterHintsMenuItem   .Checked := MinUrgency = mluNote;
  MsgFilterNotesMenuItem   .Checked := MinUrgency in [mluWarning..mluImportant];
  MsgFilterWarningsMenuItem.Checked := MinUrgency >= mluError;
  MsgFilterNoneMenuItem    .OnClick := @FilterUrgencyMenuItemClick;
  MsgFilterDebugMenuItem   .OnClick := @FilterUrgencyMenuItemClick;
  MsgFilterVerboseMenuItem .OnClick := @FilterUrgencyMenuItemClick;
  MsgFilterHintsMenuItem   .OnClick := @FilterUrgencyMenuItemClick;
  MsgFilterNotesMenuItem   .OnClick := @FilterUrgencyMenuItemClick;
  MsgFilterWarningsMenuItem.OnClick := @FilterUrgencyMenuItemClick;
  MsgFilterNoneMenuItem    .MenuItem.ShortCut := ShortCut(VK_0, [ssCtrl]);
  MsgFilterDebugMenuItem   .MenuItem.ShortCut := ShortCut(VK_1, [ssCtrl]);
  MsgFilterVerboseMenuItem .MenuItem.ShortCut := ShortCut(VK_2, [ssCtrl]);
  MsgFilterHintsMenuItem   .MenuItem.ShortCut := ShortCut(VK_3, [ssCtrl]);
  MsgFilterNotesMenuItem   .MenuItem.ShortCut := ShortCut(VK_4, [ssCtrl]);
  MsgFilterWarningsMenuItem.MenuItem.ShortCut := ShortCut(VK_5, [ssCtrl]);

  // FPC Help
  MsgEditFpcHelpMenuItem.Enabled := HasText;
  MsgEditFpcHelpMenuItem.OnClick := @EditHelpMenuItemClick;
  MsgFpcHelpMenuItem.Enabled := HasText;
  MsgFpcHelpMenuItem.OnClick := @HelpMenuItemClick;
  MsgFpcHelpMenuItem.MenuItem.ShortCut := ShortCut(VK_F1, []);

  // About
  ToolCaption:='';
  if View<>nil then
  begin
    MsgAboutToolMenuItem.Caption:=Format(lisAbout2, [View.Caption]);
    MsgAboutSection.Visible:=true;
    if (View.Tool<>nil) and (View.Tool.Data is TIDEExternalToolData) then begin
      ToolData:=TIDEExternalToolData(View.Tool.Data);
      if ToolData.Kind=IDEToolCompilePackage then
        ToolCaption:=Format(lisCPOpenPackage, [ToolData.ModuleName]);
    end;
  end else
    MsgAboutSection.Visible:=false;
  MsgAboutToolMenuItem.OnClick:=@AboutToolMenuItemClick;
  MsgOpenToolOptionsMenuItem.Visible:=ToolCaption<>'';
  if MsgOpenToolOptionsMenuItem.Visible then
    //only assign caption if it is not empty to avoid its "unlocalizing",
    //this is visible e.g. in EditorToolBar menu tree
    MsgOpenToolOptionsMenuItem.Caption:=ToolCaption
  else
    //assign default caption if item is not visible (needed for EditorToolBar)
    MsgOpenToolOptionsMenuItem.Caption:=lisOpenToolOptions;
  MsgOpenToolOptionsMenuItem.OnClick:=@OpenToolsOptionsMenuItemClick;

  UpdateRemoveCompOptHideMsgItems;
  UpdateRemoveMsgTypeFilterItems;
  UpdateFilterItems;
  UpdateQuickFixes(Line);
end;

procedure TMessagesFrame.SelectFilterClick(Sender: TObject);
var
  Filter: TLMsgViewFilter;
  Item: TIDEMenuCommand;
begin
  Item:=Sender as TIDEMenuCommand;
  Filter:=FMessagesCtrl.Filters.GetFilter(Item.Caption,false);
  if Filter=nil then exit;
  FMessagesCtrl.ActiveFilter:=Filter;
end;

procedure TMessagesFrame.OpenToolsOptionsMenuItemClick(Sender: TObject);
var
  View: TLMsgWndView;
  ToolData: TIDEExternalToolData;
begin
  View:=GetAboutView;
  if (View=nil) or (View.Tool=nil) then exit;
  ToolData:=TIDEExternalToolData(View.Tool.Data);
  if not (ToolData is TIDEExternalToolData) then exit;
  if ToolData.Kind=IDEToolCompilePackage then begin
    PackageEditingInterface.DoOpenPackageFile(ToolData.Filename,
                                              [pofAddToRecent],false);
  end;
end;

procedure TMessagesFrame.RemoveCompOptHideMsgClick(Sender: TObject);
var
  Item: TIDEMenuCommand;
  MsgId: Integer;
  ToolData: TIDEExternalToolData;
  IDETool: TObject;
  CompOpts: TLazCompilerOptions;
  Pkg: TIDEPackage;
begin
  if not (Sender is TIDEMenuCommand) then exit;
  Item:=TIDEMenuCommand(Sender);
  MsgId:=Item.Tag;
  ToolData:=TIDEExternalToolData(Item.UserTag);
  IDETool:=ExternalToolList.GetIDEObject(ToolData);
  if IDETool=nil then exit;
  if IDETool is TLazProject then begin
    CompOpts:=TLazProject(IDETool).LazCompilerOptions;
    CompOpts.MessageFlags[MsgID]:=cfvNone;
  end else if IDETool is TIDEPackage then begin
    if PackageEditingInterface.DoOpenPackageFile(ToolData.Filename,
                                        [pofAddToRecent],false)<>mrOk then exit;
    Pkg:=PackageEditingInterface.FindPackageWithName(ToolData.ModuleName);
    if Pkg=nil then exit;
    CompOpts:=Pkg.LazCompilerOptions;
    CompOpts.MessageFlags[MsgID]:=cfvNone;
  end;
end;

procedure TMessagesFrame.SaveAllToFileMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.SaveToFile(false);
end;

procedure TMessagesFrame.SaveShownToFileMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.SaveToFile(true);
end;

procedure TMessagesFrame.SearchEditChange(Sender: TObject);
begin
  FMessagesCtrl.SearchText:=SearchEdit.Text;
end;

procedure TMessagesFrame.SearchEditKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = VK_ESCAPE) and (Shift = []) then
  begin
    HideSearch;
    Key := 0;
  end
  else if (Key in [VK_RETURN, VK_F3]) and (Shift = []) then
  begin
    FMessagesCtrl.NextSearchOccurrence(true);
    Key := 0;
  end
  else if (Key in [VK_RETURN, VK_F3]) and (Shift = [ssShift]) then
  begin
    FMessagesCtrl.NextSearchOccurrence(false);
    Key := 0;
  end
  // Eat Ctrl-F
  else if (Key = VK_F) and (Shift = [ssCtrl]) then
    Key := 0;
end;

procedure TMessagesFrame.SearchNextSpeedButtonClick(Sender: TObject);
begin
  FMessagesCtrl.NextSearchOccurrence(true);
end;

procedure TMessagesFrame.SearchPrevSpeedButtonClick(Sender: TObject);
begin
  FMessagesCtrl.NextSearchOccurrence(false);
end;

procedure TMessagesFrame.ShowIDMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.OptionToggle(mcoShowMessageID);
end;

procedure TMessagesFrame.SrcEditLinesChanged(Sender: TObject);
begin
  //debugln(['TMessagesFrame.SrcEditLinesChanged ',DbgSName(Sender)]);
  if Sender is TETSynPlugin then
    ApplySrcChanges(TETSynPlugin(Sender).Changes);
end;

procedure TMessagesFrame.RemoveFilterMsgTypeClick(Sender: TObject);
var
  i: PtrInt;
begin
  i:=TIDEMenuCommand(Sender).Tag;
  if i<FMessagesCtrl.ActiveFilter.FilterMsgTypeCount then
    FMessagesCtrl.ActiveFilter.DeleteFilterMsgType(i);
end;

procedure TMessagesFrame.TranslateMenuItemClick(Sender: TObject);
begin
  EnvironmentGuiOpts.MsgViewShowTranslations:=FMessagesCtrl.OptionToggle(mcoShowTranslated);
end;

function TMessagesFrame.GetAboutView: TLMsgWndView;
begin
  Result:=FMessagesCtrl.FTextCursorPoint.View;
  if Result=nil then
    Result:=FMessagesCtrl.GetLastViewWithContent;
end;

procedure TMessagesFrame.CopyFilenameMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.CopySelectedToClipboard(true);
end;

procedure TMessagesFrame.CopyMsgMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.CopySelectedToClipboard(false);
end;

procedure TMessagesFrame.CopyAllMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.CopyAllToClipboard(false);
end;

procedure TMessagesFrame.CopyShownMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.CopyAllToClipboard(true);
end;

procedure TMessagesFrame.EditHelpMenuItemClick(Sender: TObject);
begin
  ShowMessageHelpEditor;
end;

procedure TMessagesFrame.FileStyleMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.SetFileStyleByMenuCmd(Sender as TIDEMenuCommand);
end;

procedure TMessagesFrame.FindMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.StoreSelectedAsSearchStart;
  SearchPanel.Visible:=true;
  UpdateErrorsPanel; // move the error buttons into the search panel
  SearchEditChange(Sender);
  SearchEdit.SetFocus;
end;

procedure TMessagesFrame.HelpMenuItemClick(Sender: TObject);
begin
  ExecuteIDECommand(Self, ecContextHelp);
end;

procedure TMessagesFrame.FilterHintsWithoutPosMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.ActiveFilter.FilterNotesWithoutPos:=not FMessagesCtrl.ActiveFilter.FilterNotesWithoutPos;
end;

procedure TMessagesFrame.FilterMsgOfTypeMenuItemClick(Sender: TObject);
var
  Line: TMessageLine;
begin
  Line:=FMessagesCtrl.GetSelectedMsg;
  if (Line=nil) or (ord(Line.Urgency)>=ord(mluError)) then exit;
  FMessagesCtrl.ActiveFilter.AddFilterMsgType(Line.SubTool,Line.MsgID);
end;

procedure TMessagesFrame.FilterUrgencyMenuItemClick(Sender: TObject);
var
  MinUrgency: TMessageLineUrgency;
begin
  //debugln(['TMessagesFrame.FilterUrgencyMenuItemClick ',DbgSName(Sender),' ',(Sender as TIDEMenuCommand).Caption,' ',(Sender as TIDEMenuCommand).Checked]);
  if Sender=MsgFilterWarningsMenuItem then
    MinUrgency:=mluError
  else if Sender=MsgFilterNotesMenuItem then
    MinUrgency:=mluWarning
  else if Sender=MsgFilterHintsMenuItem then
    MinUrgency:=mluNote
  else if Sender=MsgFilterVerboseMenuItem then
    MinUrgency:=mluHint
  else if Sender=MsgFilterDebugMenuItem then
    MinUrgency:=mluVerbose3
  else {if Sender=MsgFilterNoneMenuItem then}
    MinUrgency:=mluNone;
  FMessagesCtrl.ActiveFilter.MinUrgency:=MinUrgency;
  //debugln(['TMessagesFrame.FilterUrgencyMenuItemClick ',MessageLineUrgencyNames[MinUrgency]]);
end;

procedure TMessagesFrame.HideSearchSpeedButtonClick(Sender: TObject);
begin
  HideSearch;
end;

procedure TMessagesFrame.ImagesGetWidthForPPI(Sender: TCustomImageList;
  AImageWidth, APPI: Integer; var AResultWidth: Integer);
begin
  if (16<=AResultWidth) and (AResultWidth<=20) then
    AResultWidth := 16;
end;

procedure TMessagesFrame.MoreOptionsMenuItemClick(Sender: TObject);
begin
  LazarusIDE.DoOpenIDEOptions(TMsgWndOptionsFrame);
end;

procedure TMessagesFrame.AboutToolMenuItemClick(Sender: TObject);
var
  View: TLMsgWndView;
  Form: TForm;
  s: String;
  Tool: TAbstractExternalTool;
  Proc: TProcessUTF8;
  Memo: TMemo;
  i: Integer;
begin
  View:=GetAboutView;
  if View=nil then exit;
  s:=View.Caption+LineEnding;
  s+=LineEnding;
  Tool:=View.Tool;
  if Tool<>nil then begin
    if Tool.Hint<>'' then
      s+=Tool.Hint+LineEnding+LineEnding;
    Proc:=Tool.Process;
    if Proc<>nil then begin
      if Proc.Executable<>'' then
        s+='Executable: '+LineEnding+Proc.Executable+LineEnding+LineEnding;
      if Proc.CurrentDirectory<>'' then begin
        if Tool.CurrentDirectoryIsTestDir then
          s+='CurrentDirectory is test build directory:'
        else
          s+='CurrentDirectory:';
        s+=LineEnding+Proc.CurrentDirectory+LineEnding+LineEnding;
      end;
      if Proc.Desktop<>'' then
        s+='Desktop: '+Proc.Desktop+LineEnding;
      if Tool.EnvironmentOverrides.Text<>'' then
        s+='Environment Overrides:'+LineEnding
          +Tool.EnvironmentOverrides.Text+LineEnding;
      s+='Parameters:'+LineEnding;
      s+=Proc.Parameters.Text+LineEnding;
      s+='Command Line:'+LineEnding;
      s+=StrToCmdLineParam(Tool.Process.Executable)+' '+MergeCmdLineParams(Tool.Process.Parameters)+LineEnding+LineEnding;
      s+='Parsers: ';
      if Tool.ParserCount=0 then
        s+='none'
      else begin
        for i:=0 to Tool.ParserCount-1 do begin
          if i>0 then s+=', ';
          s+=Tool.Parsers[i].GetLocalizedParserName;
        end;
      end;
      s+=LineEnding+LineEnding;

      s+='ProcessID:'+LineEnding+IntToStr(Proc.ProcessID)+LineEnding+LineEnding;
      if Tool.Terminated then
        s+='Terminated'+LineEnding+LineEnding
      else begin
        s+='ExitCode:'+LineEnding+IntToStr(Proc.ExitCode)+LineEnding;
        s+='ExitStatus:'+LineEnding+IntToStr(Proc.ExitStatus)+LineEnding+LineEnding;
      end;
    end;
    if Tool.ErrorMessage<>'' then
      s+=lisError+Tool.ErrorMessage+LineEnding+LineEnding;
  end;

  Form:=TForm.CreateNew(Self);
  try
    with Form do begin
      Name:='AboutExtToolDlg';
      Width:=500;
      Height:=300;
      Position:=poScreenCenter;
      Caption:=Format(lisAbout2, [View.Caption]);
    end;

    Memo:=TMemo.Create(Form);
    with Memo do begin
      Name:='Memo';
      Lines.Text:=s;
      Align:=alClient;
      WordWrap:=true; // carbon requires this and it is a good idea in general
      ScrollBars:=ssVertical;
      ReadOnly:=true;
      Parent:=Form;
    end;
    Form.ShowModal;
  finally
    Form.Free;
  end;
end;

procedure TMessagesFrame.AddFilterMenuItemClick(Sender: TObject);
var
  aCaption: String;
  i: Integer;
  NewFilter: TLMsgViewFilter;
  Filters: TLMsgViewFilters;
begin
  i:=0;
  Filters:=FMessagesCtrl.Filters;
  repeat
    inc(i);
    aCaption:=lisFilter+IntToStr(i);
  until Filters.GetFilter(aCaption,false)=nil;
  if not InputQuery(lisCreateFilter, lisCodeToolsDefsName, aCaption) then exit;
  aCaption:=UTF8Trim(aCaption,[]);
  if aCaption='' then exit;
  if Filters.GetFilter(aCaption,false)<>nil then begin
    IDEMessageDialog(lisFilterAlreadyExists, Format(
      lisAFilterWithTheNameAlreadyExists, [aCaption]), mtError, [mbCancel], '');
    exit;
  end;
  NewFilter:=Filters.GetFilter(aCaption,true);
  NewFilter.Assign(FMessagesCtrl.ActiveFilter);
  FMessagesCtrl.ActiveFilter:=NewFilter;
end;

procedure TMessagesFrame.ClearFilterMsgTypesMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.ActiveFilter.ClearFilterMsgTypes;
end;

procedure TMessagesFrame.ClearMenuItemClick(Sender: TObject);
begin
  FMessagesCtrl.ClearViews(true);
end;

function TMessagesFrame.GetViews(Index: integer): TLMsgWndView;
begin
  Result:=FMessagesCtrl.Views[Index];
end;

procedure TMessagesFrame.HideSearch;
begin
  FMessagesCtrl.SetFocus;
  SearchPanel.Visible:=false;
  UpdateErrorsPanel; // move the error buttons back onto the messages
  FMessagesCtrl.SearchText:='';
end;

function TMessagesFrame.GetMsgPattern(SubTool: string; MsgId: integer;
  WithUrgency: boolean; MaxLen: integer): string;
var
  Pattern: String;
  Urgency: TMessageLineUrgency;
begin
  Result:=SubTool;
  if Result=SubToolFPC then
    Result:='';
  if MsgID<>0 then
    Result+='('+IntToStr(MsgID)+')';
  Pattern:=ExternalToolList.GetMsgPattern(SubTool,MsgID,Urgency);
  if Pattern<>'' then
    Result+=' '+Pattern;
  if WithUrgency and not (Urgency in [mluNone,mluImportant]) then
    Result:=FMessagesCtrl.UrgencyToStr(Urgency)+': '+Result;
  if UTF8Length(Result)>MaxLen then
    Result:=UTF8Copy(Result,1,MaxLen)+'...';
end;

procedure TMessagesFrame.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if Operation=opRemove then begin
    if AComponent=FMessagesCtrl then
      FMessagesCtrl:=nil;
  end;
end;

constructor TMessagesFrame.Create(TheOwner: TComponent);
var
  ImgIDInfo: Integer;
  ImgIDHint: Integer;
  ImgIDNote: Integer;
  ImgIDWarning: Integer;
  ImgIDError: Integer;
  ImgIDFatal: Integer;
begin
  inherited Create(TheOwner);

  FMessagesCtrl:=TMessagesCtrl.Create(Self);
  FImages := TLCLGlyphs.Create(Self);
  FImages.Width := 12;
  FImages.Height := 12;
  FImages.RegisterResolutions([12, 16, 24]);
  FImages.SetWidth100Suffix(16);
  FImages.OnGetWidthForPPI := @ImagesGetWidthForPPI;
  ImgIDInfo:=FImages.GetImageIndex('state_information');
  ImgIDHint:=FImages.GetImageIndex('state_hint');
  ImgIDNote:=FImages.GetImageIndex('state_note');
  ImgIDWarning:=FImages.GetImageIndex('state_warning');
  ImgIDError:=FImages.GetImageIndex('state_error');
  ImgIDFatal:=FImages.GetImageIndex('state_fatal');
  with FMessagesCtrl do begin
    Name:='MessagesCtrl';
    Align:=alClient;
    Parent:=Self;

    UrgencyStyles[mluNone].SetValues('?',ImgIDInfo,EnvironmentGuiOpts.MsgColors[mluNone]);
    UrgencyStyles[mluProgress].SetValues(lisPDProgress, ImgIDInfo,
      EnvironmentGuiOpts.MsgColors[mluProgress]);
    UrgencyStyles[mluDebug].SetValues(lisDebug, ImgIDInfo,
      EnvironmentGuiOpts.MsgColors[mluDebug]);
    UrgencyStyles[mluVerbose3].SetValues(lisExtremelyVerbose, ImgIDInfo,
      EnvironmentGuiOpts.MsgColors[mluVerbose3]);
    UrgencyStyles[mluVerbose2].SetValues(lisVeryVerbose, ImgIDInfo,
      EnvironmentGuiOpts.MsgColors[mluVerbose2]);
    UrgencyStyles[mluVerbose].SetValues(lisVerbose, ImgIDInfo,
      EnvironmentGuiOpts.MsgColors[mluVerbose]);
    UrgencyStyles[mluHint].SetValues(lisHint, ImgIDHint,
      EnvironmentGuiOpts.MsgColors[mluHint]);
    UrgencyStyles[mluNote].SetValues(lisNote, ImgIDNote,
      EnvironmentGuiOpts.MsgColors[mluNote]);
    UrgencyStyles[mluWarning].SetValues(lisCCOWarningCaption, ImgIDWarning,
      EnvironmentGuiOpts.MsgColors[mluWarning]);
    UrgencyStyles[mluImportant].SetValues(lisImportant, ImgIDInfo,
      EnvironmentGuiOpts.MsgColors[mluImportant]);
    UrgencyStyles[mluError].SetValues(lisCCOErrorCaption, ImgIDError,
      EnvironmentGuiOpts.MsgColors[mluError]);
    UrgencyStyles[mluFatal].SetValues(lisFatal, ImgIDFatal,
      EnvironmentGuiOpts.MsgColors[mluFatal]);
    UrgencyStyles[mluPanic].SetValues(lisPanic, ImgIDFatal,
      EnvironmentGuiOpts.MsgColors[mluPanic]);
    Images:=Self.FImages;
    PopupMenu:=MsgCtrlPopupMenu;
  end;
  FMessagesCtrl.SourceMarks:=ExtToolsMarks;

  // search
  SearchPanel.Visible:=false; // by default the search is hidden
  HideSearchSpeedButton.Hint:=lisHideSearch;
  IDEImages.AssignImage(HideSearchSpeedButton, 'debugger_power');
  SearchNextSpeedButton.Hint:=lisUDSearchNextOccurrenceOfThisPhrase + ' [F3]';
  IDEImages.AssignImage(SearchNextSpeedButton, 'callstack_bottom');
  SearchPrevSpeedButton.Hint:=lisUDSearchPreviousOccurrenceOfThisPhrase + ' [Shift+F3]';
  IDEImages.AssignImage(SearchPrevSpeedButton, 'callstack_top');
  SearchEdit.TextHint:=lisUDSearch;

  // jump to error
  CreateErrorsPanel;
  FMessagesCtrl.OnMsgCountsChanged:=@MsgCountsChanged;
  UpdateErrorsPanel;
end;

procedure TMessagesFrame.CreateErrorsPanel;

  function AddButton(const aName, aImage, aHint: string;
    aOnClick: TNotifyEvent; LeftOf: TControl): TSpeedButton;
  begin
    Result:=TSpeedButton.Create(Self);
    with Result do begin
      Name:=aName;
      Flat:=true;
      ShowHint:=true;
      ParentShowHint:=false;
      Hint:=aHint;
      SetBounds(0,0,23,23);
      AnchorToNeighbour(akLeft,0,LeftOf);
      Anchors:=[akLeft,akTop];
      OnClick:=aOnClick;
      Parent:=FErrorsPanel;
    end;
    IDEImages.AssignImage(Result, aImage);
  end;

begin
  // the panel in the top right corner, used when the search panel is hidden
  FErrorsPanel:=TPanel.Create(Self);
  with FErrorsPanel do begin
    Name:='ErrorsPanel';
    BevelOuter:=bvNone;
    AutoSize:=true;
    Visible:=false;
    Anchors:=[akTop,akRight];
    AnchorParallel(akTop,0,Self);
    AnchorParallel(akRight,0,Self);
    // Parent and position are set by UpdateErrorsPanel
  end;

  FErrorsLabel:=TLabel.Create(Self);
  with FErrorsLabel do begin
    Name:='ErrorsLabel';
    Parent:=FErrorsPanel;
    Caption:=Format(lisErrorsCount,['0']);
    BorderSpacing.Left:=3;
    BorderSpacing.Right:=3;
    AnchorParallel(akLeft,0,FErrorsPanel);
  end;

  // the buttons define the height of the panel, the label is centered on them
  FPrevErrorSpeedButton:=AddButton('PrevErrorSpeedButton',
    'menu_search_previous_error',lisMenuJumpToPrevError,
    @PrevErrorSpeedButtonClick,FErrorsLabel);
  FNextErrorSpeedButton:=AddButton('NextErrorSpeedButton',
    'menu_search_next_error',lisMenuJumpToNextError,
    @NextErrorSpeedButtonClick,FPrevErrorSpeedButton);
  FErrorsLabel.AnchorVerticalCenterTo(FPrevErrorSpeedButton);
end;

procedure TMessagesFrame.UpdateErrorsPanel;
var
  Cnt: Integer;
  NewParent: TWinControl;
begin
  if FErrorsPanel=nil then exit;
  if csDestroying in ComponentState then exit;
  Cnt:=FMessagesCtrl.GetUrgentMsgCount(mluError);
  if (Cnt<=1) then begin
    FErrorsPanel.Visible:=false;
    exit;
  end;

  if SearchPanel.Visible then
    // show inside search panel
    NewParent:=SearchPanel // no extra bar needed, the search panel has room
  else begin
    // original idea was to show it as an overlay, but that confused some people or displeased aesthetically
    FErrorsPanel.Visible:=false;
    exit;
  end;

  FErrorsLabel.Caption:=Format(lisErrorsCount,[IntToStr(Cnt)]);
  if FErrorsPanel.Parent<>NewParent then begin
    // clear the old position, its anchors point to controls of the old parent
    FErrorsPanel.Parent:=NewParent;
    FErrorsPanel.Anchors:=[akTop,akRight];
    if NewParent=SearchPanel then begin
      FErrorsPanel.AnchorParallel(akRight,6,SearchPanel);
      FErrorsPanel.AnchorVerticalCenterTo(SearchPanel);
    end else begin
      FErrorsPanel.AnchorParallel(akTop,0,NewParent);
      FErrorsPanel.AnchorParallel(akRight,6,NewParent);
    end;
  end;
  FErrorsPanel.Visible:=true;
end;

procedure TMessagesFrame.MsgCountsChanged(Sender: TObject);
begin
  UpdateErrorsPanel;
end;

procedure TMessagesFrame.NextErrorSpeedButtonClick(Sender: TObject);
begin
  if LazarusIDE<>nil then
    LazarusIDE.DoJumpToNextError(true);
end;

procedure TMessagesFrame.PrevErrorSpeedButtonClick(Sender: TObject);
begin
  if LazarusIDE<>nil then
    LazarusIDE.DoJumpToNextError(false);
end;

destructor TMessagesFrame.Destroy;
begin
  FMessagesCtrl.BeginUpdate;
  ClearViews(false);
  inherited Destroy;
end;

procedure TMessagesFrame.ApplyIDEOptions;
begin
  FMessagesCtrl.ApplyEnvironmentOptions;
end;

function TMessagesFrame.ViewCount: integer;
begin
  Result:=FMessagesCtrl.ViewCount;
end;

function TMessagesFrame.GetView(aCaption: string; CreateIfNotExist: boolean): TLMsgWndView;
begin
  Result:=FMessagesCtrl.GetView(aCaption,CreateIfNotExist);
end;

function TMessagesFrame.FindUnfinishedView: TLMsgWndView;
begin
  Result:=FMessagesCtrl.FindUnfinishedView;
end;

procedure TMessagesFrame.DeleteView(View: TLMsgWndView);
begin
  View.Free;
end;

function TMessagesFrame.IndexOfView(View: TLMsgWndView): integer;
begin
  Result:=FMessagesCtrl.IndexOfView(View);
end;

procedure TMessagesFrame.ClearViews(OnlyFinished: boolean);
begin
  FMessagesCtrl.ClearViews(OnlyFinished);
end;

procedure TMessagesFrame.CreateMarksForFile(aSynEdit: TSynEdit;
  aFilename: string; DeleteOld: boolean);
begin
  FMessagesCtrl.CreateMarksForFile(aSynEdit,aFilename,DeleteOld);
end;

procedure TMessagesFrame.ApplySrcChanges(Changes: TETSingleSrcChanges);
begin
  FMessagesCtrl.ApplySrcChanges(Changes);
end;

procedure TMessagesFrame.ApplyMultiSrcChanges(Changes: TETMultiSrcChanges);
var
  Node: TAvlTreeNode;
begin
  for Node in Changes.PendingChanges do
    ApplySrcChanges(TETSingleSrcChanges(Node.Data));
end;

procedure TMessagesFrame.SourceEditorPopup(MarkLine: TSynEditMarkLine;
  const LogicalCaretXY: TPoint);
var
  i: Integer;
  CurMark: TETMark;
  BestMark: TETMark;
begin
  //debugln(['TMessagesFrame.SourceEditorPopup ']);
  // show quickfixes for the first TETMark in editor line
  if MarkLine=nil then exit;
  IDEQuickFixes.ClearLines;
  BestMark:=nil;
  for i:=0 to MarkLine.Count-1 do begin
    CurMark:=TETMark(MarkLine[i]);
    if not (CurMark is TETMark) then continue;
    //debugln(['TMessagesFrame.SourceEditorPopup ',CurMark.Line,',',CurMark.Column,' ID=',CurMark.MsgLine.MsgID,' Msg=',CurMark.MsgLine.Msg,' EditorXY=',dbgs(LogicalCaretXY)]);
    if (BestMark=nil) then
      BestMark:=CurMark
    else begin
      // there are multiple marks in the line
      if (LogicalCaretXY.Y=MarkLine.LineNum)
      and (LogicalCaretXY.X=CurMark.Column) then begin
        // mark at cursor position
        BestMark:=CurMark;
        break;
      end else begin
        // default: use first in line
        if CurMark.Column<BestMark.Column then
          BestMark:=CurMark;
      end;
    end;
  end;
  if BestMark=nil then
    exit;
  IDEQuickFixes.AddMsgLine(BestMark.MsgLine);
  // create items
  if IDEQuickFixes.Count>0 then begin
    IDEQuickFixes.OnPopupMenu(SrcEditMenuSectionFirstDynamic);
    if mcoSrcEditPopupSelect in FMessagesCtrl.Options then
      FMessagesCtrl.SelectMsgLine(BestMark.MsgLine);
  end;
end;

procedure TMessagesFrame.SourceEditorHint(MarkLine: TSynEditMarkLine;
  var HintStr: string);
var
  i: Integer;
  CurMark: TETMark;
  Msg: TMessageLine;
  CurHint: String;
begin
  if MarkLine=nil then exit;
  for i:=0 to MarkLine.Count-1 do begin
    CurMark:=TETMark(MarkLine[i]);
    if not (CurMark is TETMark) then continue;
    Msg:=CurMark.MsgLine;
    CurHint:=FMessagesCtrl.UrgencyToStr(Msg.Urgency)+': '+Msg.Msg;
    if HintStr<>'' then
      HintStr:=HintStr+LineEnding;
    HintStr:=HintStr+CurHint;
  end;
end;

procedure TMessagesFrame.SelectMsgLine(Msg: TMessageLine);
begin
  FMessagesCtrl.SelectMsgLine(Msg);
end;

function TMessagesFrame.SelectFirstUrgentMessage(
  aMinUrgency: TMessageLineUrgency; WithSrcPos: boolean): boolean;
begin
  Result:=FMessagesCtrl.SelectFirstUrgentMessage(aMinUrgency,WithSrcPos);
end;

function TMessagesFrame.SelectNextUrgentMessage(
  aMinUrgency: TMessageLineUrgency; WithSrcPos, Downwards: boolean): boolean;
begin
  Result:=FMessagesCtrl.SelectNextUrgentMessage(aMinUrgency,WithSrcPos,Downwards);
end;

procedure TMessagesFrame.ClearCustomMessages(const ViewCaption: string; const aSrcFilename: string);

var
  View: TLMsgWndView;
  lLine: TMessageLine;
  lDelete: TFPList;
  i: integer;

begin
  View:=GetView(ViewCaption,false);
  if (View=nil) or (View.Lines.Count=0) then exit;
  if aSrcFilename='' then
    View.Lines.Clear
  else begin
    lDelete:=TFPList.Create;
    try
      for lLine in View.Lines.EnumerateFile(aSrcFilename,0,High(Integer)) do
        lDelete.Add(lLine);
      if lDelete.Count=0 then exit;
      for i:=0 to lDelete.Count-1 do
        View.Lines.Delete(TMessageLine(lDelete[i]));
    finally
      lDelete.Free;
    end;
  end;
  FMessagesCtrl.UpdateScrollBar(true);
  FMessagesCtrl.Invalidate;
end;

function TMessagesFrame.AddCustomMessage(TheUrgency: TMessageLineUrgency;
  Msg: string; aFilename: string; LineNumber: integer; Column: integer;
  const ViewCaption: string): TMessageLine;
var
  View: TLMsgWndView;
begin
  Result:=nil;
  View:=GetView(ViewCaption,true);
  View.Running:=false;
  Result:=View.Lines.CreateLine(-1);
  Result.Msg:=Msg;
  Result.Urgency:=TheUrgency;
  Result.SetSourcePosition(aFilename,LineNumber,Column);
  View.Lines.Add(Result);
  if (aFilename<>'') and (LineNumber>0) and (FMessagesCtrl.SourceMarks<>nil) then begin
    FMessagesCtrl.FCustomMarksPending:=true;
    FMessagesCtrl.IdleConnected:=true;
  end;
  FMessagesCtrl.UpdateScrollBar(true);
  FMessagesCtrl.Invalidate;
end;

end.

