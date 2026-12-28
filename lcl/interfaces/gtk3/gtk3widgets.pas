{
 *****************************************************************************
 *                               gtk3widgets.pas                             *
 *                               -------------                               *
 *                                                                           *
 *                                                                           *
 *****************************************************************************

 *****************************************************************************
  This file is part of the Lazarus Component Library (LCL)

  See the file COPYING.modifiedLGPL.txt, included in this distribution,
  for details about the license.
 *****************************************************************************
}

unit Gtk3Widgets;

{$mode objfpc}{$H+}
{$i gtk3defines.inc}

interface

uses
  Classes, SysUtils, Types, Math, System.UITypes,
  // LCL
  Controls, StdCtrls, ExtCtrls, Buttons, ComCtrls, Graphics, Dialogs, Forms, Menus, ExtDlgs,
  Spin, CheckLst, PairSplitter, LCLType, LMessages, LCLMessageGlue, LCLIntf,
  // LazUtils
  GraphType, LazUTF8,
  // GTK3
  LazGtk3, LazGdk3, LazGObject2, LazGLib2, LazCairo1, LazPango1, LazPangoCairo1, LazGdkPixbuf2,
  gtk3objects, gtk3procs, gtk3private, Gtk3CellRenderer, gtk3mdiemulator;

type
  TByteSet = set of byte;

  // records
  TPaintData = record
    PaintWidget: PGtkWidget;
    ClipRect: PRect;
    ClipRegion: Pcairo_region_t;
  end;

  TDefaultRGBA = record
    R: Double;
    G: Double;
    B: Double;
    Alpha: Double;
  end;

  TGtk3WidgetType = (wtWidget, wtStaticText, wtProgressBar, wtLayout,
    wtContainer, wtMenuBar, wtMenu, wtMenuItem, wtEntry, wtSpinEdit,
    wtNotebook, wtTabControl, wtComboBox, wtPanel,
    wtGroupBox, wtCalendar, wtTrackBar, wtScrollBar,
    wtScrollingWin, wtListBox, wtListView, wtCheckListBox, wtMemo, wtTreeModel,
    wtCustomControl, wtToolbar, wtScrollingWinControl,
    wtWindow, wtDialog, wtHintWindow, wtGLArea,
    wtMDIForm, wtMDIChild);
  TGtk3WidgetTypes = set of TGtk3WidgetType;

  TGtk3GroupBoxType = (gbtGroupBox, gbtCheckGroup, gbtRadioGroup);

  TGtk3MDIArea = class;

  { TGtk3MenuItemHelper }

  TGtk3MenuItemHelper = class helper for TMenuItem
  public
    function GTK3DrawItem(ACanvas: TCanvas; ARect: TRect; AState: TOwnerDrawState): Boolean;
    function GTK3MeasureItem(ACanvas: TCanvas; var AWidth, AHeight: Integer): Boolean;
  end;

  { LCLSpinEdit data record, used by TGtk3SpinEdit and gtk3lclspinedit.inc }
  PLCLSpinEditData = ^TLCLSpinEditData;
  TLCLSpinEditData = record
    Entry: PGtkEntry;
    BtnUp: PGtkButton;
    BtnDown: PGtkButton;
    BtnBox: PGtkBox;
    Adjustment: PGtkAdjustment;
    Digits: guint;
    Numeric: gboolean;
    UpdatingEntry: Boolean;
    IsReadOnly: Boolean;     //ReadOnly=True, no changes at all
    EditorEnabled: Boolean;  //EditorEnabled=False, no typing, updown/scroll still works
    MouseInside: Boolean;    //Tracks mouse inside whole composite widget.
    LastBtnW: gint; //last set_size_request width for BtnBox. -1 = not set
  end;

  { TGtk3Widget }

  TGtk3Widget = class(TGtk3Object, IUnknown)
  private
    FCairoContext: Pcairo_t;
    FShape: PGdkPixbuf;
    FContext: HDC;
    FPaintData: TPaintData;
    FDrawSignal: GULong; // needed by designer
    FFont: PPangoFontDescription;
    FHasLastMove: Boolean;
    FLastMoveKeys: PtrInt;
    FLastMovePos: TPoint;
    class function MoveTabFocus(aWidget: PGtkWidget;
      aDirection: TGtkDirectionType; aData: gPointer): gBoolean; cdecl; static;
    class function WidgetEvent(widget: PGtkWidget; event: PGdkEvent; data: GPointer): gboolean; cdecl; static; {main event filter of widget}
    class procedure GrabNotify({%H-}widget: PGtkWidget; was_grabbed: gboolean; {%H-}data: GPointer); cdecl; static;
    class procedure DestroyWidgetEvent({%H-}w: PGtkWidget;{%H-}data:gpointer); cdecl; static;
  strict private
    FCentralWidgetRGBA: array [0{GTK_STATE_NORMAL}..4{GTK_STATE_INSENSITIVE}] of TDefaultRGBA;
    FEnterLeaveTime: Cardinal;
    FFocusableByMouse: Boolean; {shell we call SetFocus on mouse down. Default = False}
    FHasCaret: boolean;
    FOwner: PGtkWidget;
    FProps: TStringList;
    FPostMessages: TThreadList;
    FSmoothScrollNative: Boolean; {last smooth scroll was not handled by LCL, let gtk scroll}
    FSmoothScrollX: Double;
    FSmoothScrollY: Double;
    FSzAllocPrevH: Integer;
    FSzAllocPrevW: Integer;
    FWidgetMapped: boolean;
    FWidgetRGBA: array [0{GTK_STATE_NORMAL}..4{GTK_STATE_INSENSITIVE}] of TDefaultRGBA;
    function CanSendLCLMessage: Boolean;
    function ClipCoveredByOpaqueChild(ASender: PGtkWidget; const AClip: TRect): Boolean;
    function GetCairoContext: Pcairo_t;
    function GetEnabled: Boolean;
    function GetFont: PPangoFontDescription;
    function GetPostMessages: TThreadList;
    function GetStyleContext: PGtkStyleContext;
    function GetVisible: Boolean;
    procedure SetEnabled(AValue: Boolean);
    procedure SetFont(AValue: PPangoFontDescription);
    procedure SetShape(AValue: PGdkPixbuf);
    procedure SetStyleContext({%H-}AValue: PGtkStyleContext);
    class function DrawWidget(AWidget: PGtkWidget; AContext: Pcairo_t; Data: gpointer): gboolean; cdecl; static;
    class procedure MapWidget(AWidget: PGtkWidget; Data: gPointer); cdecl; static; {GtkWindow never sends this signal !}
    class procedure UnMapWidget(AWidget: PGtkWidget; Data: gPointer); cdecl; static;
    class function MouseEnterNotify(aWidget: PGtkWidget; aEvent: PGdkEventCrossing; aData: gpointer): gboolean; cdecl; static;
    class function MouseLeaveNotify(aWidget: PGtkWidget; aEvent: PGdkEventCrossing; aData: gpointer): gboolean; cdecl; static;
    class function Gtk3PopupMenuCB(AWidget: PGtkWidget; AData: gpointer): gboolean; cdecl; static;
    class function ScrollEvent(AWidget: PGtkWidget; AEvent: PGdkEvent; AData: GPointer): GBoolean; cdecl; static;
    class procedure SizeAllocate(AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
    class procedure WidgetHide({%H-}AWidget:PGtkWidget; AData:gpointer); cdecl; static;
    class procedure WidgetShow({%H-}AWidget:PGtkWidget; AData:gpointer); cdecl; static;

    class procedure DragDataReceived(aWidget: PGtkWidget;
      aContext: PGdkDragContext; x: gint; y: gint;
      selection_data: PGtkSelectionData; info: guint; time: guint;
      aData: gPointer); cdecl; static;

  protected
    FCentralWidget: PGtkWidget;
    FHasPaint: Boolean;
    FInHWEvent: Boolean;
    FKeysToEat: TByteSet;
    FParams: TCreateParams;
    fText: string;
    FOwnWidget: Boolean;
    FWidget: PGtkWidget;
    FWidgetType: TGtk3WidgetTypes;
    // IUnknown implementation
    function QueryInterface(constref iid: TGuid; out obj): LongInt; {$IFDEF WINDOWS}stdcall{$ELSE}cdecl{$ENDIF};
    function _AddRef: LongInt; {$IFDEF WINDOWS}stdcall{$ELSE}cdecl{$ENDIF};
    function _Release: LongInt; {$IFDEF WINDOWS}stdcall{$ELSE}cdecl{$ENDIF};
    function IsDesigning: boolean; virtual;
    function EatArrowKeys(const AKey: Word): Boolean; virtual;
    function getText: String; virtual;
    procedure setText(const AValue: String); virtual;
    function GetContext: HDC; virtual;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; virtual;
    procedure DestroyWidget; virtual;
    procedure DoBeforeLCLPaint; virtual;

    function GetColor: TColor; virtual;
    procedure SetColor(AValue: TColor); virtual;
    function GetFontColor: TColor; virtual;
    procedure SetFontColor(AValue: TColor); virtual;
    function GetWidget:PGtkWidget;
    procedure ConnectSizeAllocateSignal(ToWidget: PGtkWidget); virtual;
    procedure SetVisible(AValue: Boolean); virtual;
  public
    LCLObject: TWinControl;
    LCLWidth: integer; {setted up only TWSControl.SetBounds}
    LCLHeight: integer; {setted up only TWSControl.SetBounds}
    LCLLeft: integer;  {last position passed to Move; guards repeated Move calls}
    LCLTop: integer;
  public
    constructor Create(const AWinControl: TWinControl; const AParams: TCreateParams); virtual; overload;
    constructor CreateFrom(const AWinControl: TWinControl; AWidget: PGtkWidget); virtual;

    procedure InitializeWidget; virtual;

    procedure DeInitializeWidget;
    procedure RecreateWidget;
    procedure DestroyNotify({%H-}AWidget: PGtkWidget); virtual;
    destructor Destroy; override;
    procedure Release; override;

    function CanFocus: Boolean; virtual;
    function GetFocusableByMouse: Boolean;
    function getClientOffset: TPoint; virtual;
    function getWidgetPos: TPoint; virtual;

    procedure OffsetMousePos(const aGlobalX, aGlobalY: double; APoint: PPoint); virtual;

    function ClientToScreen(var P:TPoint):boolean; virtual;
    function ScreenToClient(var P: TPoint): Integer; virtual;

    function DeliverMessage(var Msg; const AIsInputEvent: Boolean = False): LRESULT; virtual;
    function GtkEventKey(Sender: PGtkWidget; Event: PGdkEvent; AKeyPress: Boolean): Boolean; virtual; cdecl;
    procedure DeliverIMCommit(const AStr: string);
    function GtkEventMouse(Sender: PGtkWidget; Event: PGdkEvent): Boolean; virtual; cdecl;
    function GtkEventMouseMove(Sender: PGtkWidget; Event: PGdkEvent): Boolean; virtual; cdecl;
    function GtkEventPaint(Sender: PGtkWidget; AContext: Pcairo_t): Boolean; virtual; cdecl;
    procedure GtkEventFocus(Sender: PGtkWidget; Event: PGdkEvent); cdecl;
    procedure GtkEventDestroy; cdecl;

    function IsValidHandle: Boolean;
    function IsWidgetOk: Boolean; virtual;
    function IsIconic: Boolean; virtual;

    function getType: TGType;
    function getTypeName: PgChar;

    procedure lowerWidget; virtual;
    procedure raiseWidget; virtual;
    procedure stackUnder(AWidget: PGtkWidget); virtual;

    function GetCapture: TGtk3Widget; virtual;
    function SetCapture: HWND; virtual;

    function getClientRect: TRect; virtual;
    function getClientBounds: TRect; virtual;

    procedure SetBounds(ALeft,ATop,AWidth,AHeight:integer); virtual;
    procedure SetLclFont(const AFont:TFont); virtual;
    procedure SetWindowShape(AShape: PGdkPixBuf; AWindow: PGdkWindow); virtual;
    procedure UpdateShape; virtual;

    function GetContainerWidget: PGtkWidget; virtual;
    function GetPosition(out APoint: TPoint): Boolean; virtual;
    procedure Hide; virtual;
    function getParent: TGtk3Widget;
    function GetWindow: PGdkWindow; virtual;
    procedure Move(ALeft, ATop: Integer);
    procedure Activate; virtual;
    procedure preferredSize(var PreferredWidth, PreferredHeight: integer; {%H-}WithThemeSpace: Boolean); virtual;
    function PaintWidget: PGtkWidget;
    function PaintWindow: PGdkWindow;
    procedure Repaint(const ARect: PRect = nil); virtual;
    procedure SetCursor(ACursor: HCURSOR);
    procedure SetFocus; virtual;
    procedure SetParent(AParent: TGtk3Widget; const ALeft, ATop: Integer); virtual;
    procedure Show; virtual;
    procedure ShowAll; virtual;
    procedure Update(ARect: PRect); virtual;
    property CairoContext: Pcairo_t read GetCairoContext;
    property Color: TColor read GetColor write SetColor;
    property Context: HDC read GetContext;
    property Enabled: Boolean read GetEnabled write SetEnabled;
    property Font: PPangoFontDescription read GetFont write SetFont;
    property FontColor: TColor read GetFontColor write SetFontColor;
    property HasCaret: boolean read FHasCaret write FHasCaret;
    property KeysToEat: TByteSet read FKeysToEat write FKeysToEat;
    property PaintData: TPaintData read FPaintData write FPaintData;
    property PostMessages: TThreadList read GetPostMessages;
    property Shape: PGdkPixbuf read FShape write SetShape;
    property StyleContext: PGtkStyleContext read GetStyleContext write SetStyleContext;
    property Text: String read getText write setText;
    property Visible: Boolean read GetVisible write SetVisible;
    property Widget: PGtkWidget read GetWidget;
    property WidgetMapped: boolean read FWidgetMapped write FWidgetMapped; {very important. Gtk3 does not give us reliable informations about this state get_mapped returns true, but actually map event isn't arrived yet.}
    property WidgetType: TGtk3WidgetTypes read FWidgetType;
  end;

  { TGtk3Editable }

  TGtk3Editable = class(TGtk3Widget)
  private
    function GetReadOnly: Boolean; virtual;
    procedure SetReadOnly(AValue: Boolean); virtual;
  protected
    PrivateCursorPos: Integer; // used only for delayed selStart and selLength
    PrivateSelection: Integer;
    function getCaretPos: TPoint; virtual;
    procedure SetCaretPos(AValue: TPoint); virtual;
  public
    function getSelStart: Integer; virtual;
    function getSelLength: Integer; virtual;
    procedure setSelStart(AValue: Integer); virtual;
    procedure setSelLength(AValue: Integer); virtual;
    property CaretPos: TPoint read GetCaretPos write SetCaretPos;
    property ReadOnly: Boolean read GetReadOnly write SetReadOnly;
  end;

  { TGtk3Entry }

  TGtk3Entry = class(TGtk3Editable)
  private
    function GetAlignment: TAlignment; virtual;
    procedure SetAlignment(AValue: TAlignment); virtual;
    class procedure EntryChanged({%H-}AEntry: PGtkEntryBuffer; AData: GPointer); cdecl; static;
    class procedure InsertText(editable: PGtkEditable; aNewText: PgChar; anewtextlen: gint;
      var pos:Pgint; data: gpointer);cdecl; static;
    class procedure EntrySizeAllocate(AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
  protected
    procedure ConnectSizeAllocateSignal(ToWidget: PGtkWidget); override;
    function EatArrowKeys(const AKey: Word): Boolean; override;
    function getText: String; override;
    procedure setText(const AValue: String); override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure preferredSize(var PreferredWidth, PreferredHeight: integer; {%H-}WithThemeSpace: Boolean); override;
    procedure InitializeWidget; override;
    procedure SetEchoMode(AVisible: Boolean); virtual;
    procedure SetMaxLength(AMaxLength: Integer); virtual;
    procedure SetPasswordChar(APasswordChar: Char); virtual;
    procedure SetNumbersOnly(ANumbersOnly:boolean);
    procedure SetTextHint(const AHint:string);
    procedure SetFrame(const aborder:boolean); virtual;
    procedure SetSelText(const ASelText: string); virtual;
    function GetTextHint:string;
    function IsWidgetOk: Boolean; override;
    property Alignment: TAlignment read GetAlignment write SetAlignment;
    property TextHint:string read GetTextHint write SetTextHint;
  end;

  { TGtk3SpinEdit }

  TGtk3SpinEdit = class(TGtk3Entry)
  strict private
    class procedure SpinValueChanged({%H-}AAdj: PGtkAdjustment; AData: gpointer); cdecl; static;
  private
    function GetAdjustment: PGtkAdjustment;
    function GetSpinData: PLCLSpinEditData;
    function GetMaximum: Double;
    function GetMinimum: Double;
    function GetNumDigits: Integer;
    function GetNumeric: Boolean;
    function GetStep: Double;
    function GetValue: Double;
    procedure SetNumDigits(AValue: Integer);
    procedure SetNumeric(AValue: Boolean);
    procedure SetStep(AValue: Double);
    procedure SetValue(AValue: Double);
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    function EatArrowKeys(const {%H-}AKey: Word): Boolean; override;
    function getText: String; override;
    procedure setText(const AValue: String); override;
    function getCaretPos: TPoint; override;
    procedure SetCaretPos(AValue: TPoint); override;
    function GetReadOnly: Boolean; override;
    procedure SetReadOnly(AValue: Boolean); override;
  public
    function GetInternalEntry: PGtkEntry;
    function getSelStart: Integer; override;
    function getSelLength: Integer; override;
    procedure setSelStart(AValue: Integer); override;
    procedure setSelLength(AValue: Integer); override;
    procedure InitializeWidget; override;
    procedure DestroyWidget; override;
    function CanFocus: Boolean; override;
    function IsWidgetOk: Boolean; override;
    procedure SetEchoMode(AVisible: Boolean); override;
    procedure SetMaxLength(AMaxLength: Integer); override;
    procedure SetPasswordChar(APasswordChar: Char); override;
    procedure SetFrame(const aborder: boolean); override;
    procedure SetSelText(const ASelText: string); override;
    function GetAlignment: TAlignment; override;
    procedure SetAlignment(AValue: TAlignment); override;
    procedure SetRange(AMin, AMax: Double);
    procedure SetEditorEnabled(AValue: Boolean);
    property Minimum: Double read GetMinimum;
    property Maximum: Double read GetMaximum;
    property Numeric: Boolean read GetNumeric write SetNumeric;
    property NumDigits: Integer read GetNumDigits write SetNumDigits;
    property Step: Double read GetStep write SetStep;
    property Value: Double read GetValue write SetValue;
  end;

  { TGtk3Range }

  TGtk3Range = class(TGtk3Widget)
  strict private
    class procedure RangeChanged(ARange:PGtkRange;AData:gPointer); cdecl; static;
  private
    function GetPosition: Integer; reintroduce;
    function GetRange: TPoint;
    procedure SetPosition(AValue: Integer);
    procedure SetRange(AValue: TPoint);
  public
    procedure InitializeWidget; override;
    procedure SetStep(AStep: Integer; APageSize: Integer);
    property Range: TPoint read GetRange write SetRange;
    property Position: Integer read GetPosition write SetPosition;
  end;

  { TGtk3TrackBar }

  TGtk3TrackBar = class(TGtk3Range)
  private
    FOrientation: TTrackBarOrientation;
    function GetReversed: Boolean;
    procedure SetReversed(AValue: Boolean);
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure SetBounds(ALeft,ATop,AWidth,AHeight:integer); override;
    function GetTrackBarOrientation: TTrackBarOrientation;
    procedure SetScalePos(AValue: TTrackBarScalePos);
    procedure SetTickMarks(AValue: TTickMark; ATickStyle: TTickStyle);
    procedure SetShowSelRange(AValue: Boolean);
    property Reversed: Boolean read GetReversed write SetReversed;
  end;

  { TGtk3ScrollBar }

  TGtk3ScrollBar = class(TGtk3Range)
  protected
    class procedure ScrollBarValueChanged(adjustment: PGtkAdjustment; data:gpointer);cdecl; static;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure SetParams;
  end;

  { TGtk3ProgressBar }

  TGtk3ProgressBar = class(TGtk3Widget)
  private
    function GetOrientation: TProgressBarOrientation;
    function GetPosition: Integer; reintroduce;
    function GetShowText: Boolean;
    function GetStyle: TProgressBarStyle;
    procedure SetOrientation(AValue: TProgressBarOrientation);
    procedure SetPosition(AValue: Integer);
    procedure SetShowText(AValue: Boolean);
    procedure SetStyle(AValue: TProgressBarStyle);
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure InitializeWidget; override;
    property Orientation: TProgressBarOrientation read GetOrientation write SetOrientation;
    property Position: Integer read GetPosition write SetPosition;
    property ShowText: Boolean read GetShowText write SetShowText;
    property Style: TProgressBarStyle read GetStyle write SetStyle;
  end;

  { TGtk3Calendar }

  TGtk3Calendar = class(TGtk3Widget)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    class procedure Gtk3CalendarDaySelected({%H-}AWidget: PGtkWidget;
      AData: gpointer); cdecl; static;
    procedure InitializeWidget; override;
    procedure OffsetMousePos(const aGlobalX, aGlobalY: double; APoint: PPoint); override;
    procedure GetDate(out AYear, AMonth, ADay: LongWord);
    procedure SetDate(const AYear, AMonth, ADay: LongWord);
    procedure SetDisplayOptions(const ADisplayOptions: TGtkCalendarDisplayOptions);
  end;

  { TGtk3StaticText }

  TGtk3StaticText = class(TGtk3Widget)
  private
    function GetAlignment: TAlignment;
    function GetLabelWidget: PGtkLabel;
    function GetStaticBorderStyle: TStaticBorderStyle;
    procedure SetAlignment(AValue: TAlignment);
    procedure SetStaticBorderStyle(AValue: TStaticBorderStyle);
    class function Gtk3StaticTextDrawBackground(aWidget: PGtkWidget; cr: Pcairo_t; data: gpointer): gboolean; cdecl; static;
  protected
    function getText: String; override;
    procedure setText(const AValue: String); override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure InitializeWidget; override;
    procedure OffsetMousePos(const aGlobalX, aGlobalY: double; APoint: PPoint); override;
    property Alignment: TAlignment read GetAlignment write SetAlignment;
    property StaticBorderStyle: TStaticBorderStyle read GetStaticBorderStyle write SetStaticBorderStyle;
  end;

  { TGtk3Container }

  TGtk3Container = class(TGtk3Widget)
  protected
    procedure SetVisible(AValue: Boolean); override;
  public
    procedure InitializeWidget; override;
  end;

  { TGtk3Page }

  TGtk3Page = class(TGtk3Container)
  private
    FPageBox: PGtkBox;
    FImageWidget: PGtkImage;
    FPageLabel: PGtkLabel;
    FCloseButton: PGtkWidget;
    function GetCloseButtonVisible: boolean;
    procedure SetCloseButtonVisible(AValue: boolean);
    procedure EnsureCloseButton;
    procedure EnsureImageWidget;
  strict private
    class procedure TabSheetLayoutSizeAllocate(AWidget: PGtkWidget;
      AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
    class procedure CentralWidgetMapped(AWidget: PGtkWidget;
      Data: gpointer); cdecl; static;
    class function TabCloseClicked(aWidget: PGtkWidget; aEvent: PGdkEvent;
      aData: gPointer): gboolean; cdecl; static;
    class function TabCloseEnter(aWidget: PGtkWidget; aEvent: PGdkEventCrossing;
      aData: gPointer): gboolean; cdecl; static;
    class function TabCloseLeave(aWidget: PGtkWidget; aEvent: PGdkEventCrossing;
      aData: gPointer): gboolean; cdecl; static;
  protected
    procedure ConnectSizeAllocateSignal(ToWidget: PGtkWidget); override;
    procedure DoBeforeLCLPaint; override;
    procedure setText(const AValue: String); override;
    function CreateWidget(const Params: TCreateParams):PGtkWidget; override;
    procedure DestroyWidget; override;
  public
    destructor Destroy; override;
    function ClientToScreen(var P:TPoint):boolean; override;
    function getClientOffset:TPoint; override;
    function getClientRect: TRect; override;
    procedure setTabImage(aBitmap: TBitmap);
    procedure SetLabelAngle(const ATabPosition: TTabPosition);
    property CloseButtonVisible: boolean read GetCloseButtonVisible write SetCloseButtonVisible;
  end;

  { TGtk3NoteBook }

  TGtk3NoteBook = class (TGtk3Container)
  private
    FDefaultClientRect:TRect;
    FRightClickUpPending: Boolean;
    class function NotebookMouseScroll(AWidget: PGtkWidget;
      AEvent: PGdkEventScroll; AData: gpointer): gboolean; cdecl; static;
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure OffsetMousePos(const aGlobalX, aGlobalY: double; APoint: PPoint); override;
    function ClientToScreen(var P: TPoint): Boolean; override;
    function ScreenToClient(var P: TPoint): Integer; override;
    function GtkEventMouse(Sender: PGtkWidget; Event: PGdkEvent): Boolean; override; cdecl;
    function GtkEventMouseMove(Sender: PGtkWidget; Event: PGdkEvent): Boolean; override; cdecl;
    procedure InitializeWidget; override;
    function GetTabSize(AWinControl: TWinControl): integer; {returns size of tab. Height if orientation is top/bottom, width if orientation is left/right}
    function getClientRect: TRect; override;
    function getPagesCount: integer;
    function GetTabIndexAtPos(const AWidgetPos: TPoint; out APageIndex: integer
      ): TWinControl;
    procedure InsertPage(ACustomPage: TCustomPage; AIndex: Integer);
    procedure MovePage(ACustomPage: TCustomPage; ANewIndex: Integer);
    procedure RemovePage(AIndex: Integer);
    procedure SetPageIndex(AIndex: Integer);
    procedure SetShowTabs(const AShowTabs: Boolean);
    procedure SetTabPosition(const ATabPosition: TTabPosition);
    procedure SetTabLabelText(AChild: TCustomPage; const AText: String);
    function GetTabLabelText(AChild: TCustomPage): String;
    property DefaultClientRect: TRect read FDefaultClientRect write FDefaultClientRect; //measured in gtk3wscomctrls.getDefaultClientRect
    property RightClickUpPending: Boolean read FRightClickUpPending;
  end;

  { TGtk3Bin }

  TGtk3Bin = class(TGtk3Container)
  end;


  { TGtk3Paned }

  TGtk3Paned = class(TGtk3Container)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  end;

  { TGtk3SplitterSide }

  TGtk3SplitterSide = class(TGtk3Container)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  end;


  { TGtk3MenuShell }

  TGtk3MenuShell = class(TGtk3Container)
  public
    MenuObject: TMenu;
    constructor Create(const AMenu: TMenu; AMenuBar: PGtkMenuBar); virtual; overload;
    procedure Insert(AMenuShell: PGtkMenuShell; APosition: Integer);
    procedure InitializeWidget; override;
    procedure DestroyWidget; override;
  end;

  { TGtk3MenuBar }

  TGtk3MenuBar = class(TGtk3MenuShell)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  end;

  { TGtk3Menu }

  TGtk3Menu = class(TGtk3MenuShell)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    PopupPoint: TPoint;
    constructor CreateFromMenuItem(const AMenuItem: TMenuItem); virtual; overload;
  end;

  { TGtk3MenuItem }

  TGtk3MenuItem = class(TGtk3Bin)
  private
    FImage: TBitmap;
    function GetCaption: string;
    procedure SetCaption(const AValue: string);
  strict private
    class procedure MenuItemActivated(AItem:PGtkMenuItem;AData:GPointer); cdecl; static;
    class procedure MenuItemToggled(AItem:PGtkCheckMenuItem;AData:GPointer); cdecl; static;
    class procedure MenuItemSelect(AItem:PGtkMenuItem;AData:GPointer); cdecl; static;
    class procedure MenuItemDeselect(AItem:PGtkMenuItem;AData:GPointer); cdecl; static;
    class function MenuItemEvent(AWidget:PGtkWidget;event:PGdkEvent; data:GPointer):gboolean; cdecl; static;
    class function MenuItemDraw(AWidget:PGtkWidget;cr:Pcairo_t;AData:GPointer):gboolean; cdecl; static;
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    procedure ConnectMenuSignals; // connect all menu item signals to FWidget
  public
    Lock:integer;
    MenuItem: TMenuItem;
    constructor Create(const AMenuItem: TMenuItem); virtual; overload;
    destructor Destroy; override;
    procedure InitializeWidget; override;
    procedure ReplaceWidget;
    procedure SetCheck(ACheck:boolean);
    procedure SetShortCut(AShortCut, AShortCutKey2: TShortCut);
    property Caption: string read GetCaption write SetCaption;
  end;

  { TGtk3ScrollableWin }

  TGtk3ScrollableWin = class(TGtk3Container)
  private
    FBorderStyle: TBorderStyle;
    FHBarInitialized, FVBarInitialized: boolean;
    FHThumbTracking, FVThumbTracking: Boolean;
    FHThumbPosition, FVThumbPosition: Integer;
    function GetHScrollBarPolicy: TGtkPolicyType;
    function GetVScrollBarPolicy: TGtkPolicyType;
    procedure SetBorderStyle(AValue: TBorderStyle);
    procedure SetHScrollBarPolicy(AValue: TGtkPolicyType); virtual;
    procedure SetVScrollBarPolicy(AValue: TGtkPolicyType); virtual;
  protected
    class procedure ScrolledLayoutSizeAllocate(AWidget: PGtkWidget;
      AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static; {very important, see note inside method}

    class function RangeChangeValue(ARange: PGtkRange; AScrollType: TGtkScrollType;
      AValue: gdouble; AData: gPointer): gboolean; cdecl; static;
    class procedure RangeValueChanged(range: PGtkRange; data: gpointer); cdecl; static;
    class procedure RangeEventAfter(AWidget: PGtkWidget; AEvent: PGdkEvent; AData: gpointer); cdecl; static;

    procedure SetColor(AValue: TColor); override;
  public
    LCLVAdj: PGtkAdjustment; // used to keep LCL values
    LCLHAdj: PGtkAdjustment; // used to keep LCL values
    function ClientToScreen(var P:TPoint):boolean; override;
    function ScreenToClient(var P: TPoint): Integer; override;
    procedure DestroyWidget; override;
    {result = true if scrollbar is pressed by mouse, AMouseOver if mouse is over scrollbar pressed or not.}
    class function CheckIfScrollbarPressed(scrollbar: PGtkWidget; out AMouseOver:
       boolean; const ACheckModifier: TGdkModifierTypeIdx): boolean;
    procedure InitializeWidget; override;
    procedure OffsetMousePos(const aGlobalX, aGlobalY: double; APoint: PPoint); override;
    procedure Update(ARect: PRect); override;
    procedure SetScrollBarsSignalHandlers(const AIsHorizontalScrollBar: boolean);
    function getClientBounds: TRect; override;
    function getViewport: PGtkViewport; virtual;
    function getHorizontalScrollbar: PGtkScrollbar; virtual; abstract;
    function getVerticalScrollbar: PGtkScrollbar; virtual; abstract;
    function getScrolledWindow: PGtkScrolledWindow; virtual; abstract;
    property BorderStyle: TBorderStyle read FBorderStyle write SetBorderStyle;
    property HScrollBarPolicy: TGtkPolicyType read GetHScrollBarPolicy write SetHScrollBarPolicy;
    property VScrollBarPolicy: TGtkPolicyType read GetVScrollBarPolicy write SetVScrollBarPolicy;
  end;

  { TGtk3Memo }

  TGtk3Memo = class(TGtk3ScrollableWin)
  strict private
    class procedure MemoTextChanged(aBuffer: PGtkTextBuffer; aData: gPointer); cdecl; static;
  private
    function GetAlignment: TAlignment;
    function GetCaretPos: TPoint;
    function GetReadOnly: Boolean;
    function GetWantTabs: Boolean;
    function GetWordWrap: Boolean;
    procedure SetAlignment(AValue: TAlignment);
    procedure SetCaretPos(AValue: TPoint);
    procedure SetReadOnly(AValue: Boolean);
    procedure SetWantTabs(AValue: Boolean);
    procedure SetWordWrap(AValue: Boolean);
  protected
    function getText: String; override;
    procedure setText(const AValue: String); override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    function EatArrowKeys(const {%H-}AKey: Word): Boolean; override;
  public
    function getHorizontalScrollbar: PGtkScrollbar; override;
    function getVerticalScrollbar: PGtkScrollbar; override;
    function GetScrolledWindow: PGtkScrolledWindow; override;
  public
    function getSelStart: Integer; virtual;
    function getSelLength: Integer; virtual;
    procedure InitializeWidget; override;
    procedure setSelStart(AValue: Integer); virtual;
    procedure setSelLength(AValue: Integer); virtual;
    procedure setSelText(const ANewSelText: string); virtual;

    property Alignment: TAlignment read GetAlignment write SetAlignment;
    property CaretPos: TPoint read GetCaretPos write SetCaretPos;
    property ReadOnly: Boolean read GetReadOnly write SetReadOnly;
    property WantTabs: Boolean read GetWantTabs write SetWantTabs;
    property WordWrap: Boolean read GetWordWrap write SetWordWrap;
  end;

  { TGtk3ListBox }

  TGtk3ListBox = class(TGtk3ScrollableWin)
  strict private
    class procedure ListBoxSelectionChanged(ASelection: PGtkTreeSelection;
      AData: GPointer); cdecl; static;
  private
    FListBoxStyle: TListBoxStyle;
    function GetItemIndex: Integer;
    function GetMultiSelect: Boolean;
    procedure SetItemIndex(AValue: Integer);
    procedure SetListBoxStyle(AValue: TListBoxStyle);
    procedure SetMultiSelect(AValue: Boolean);
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    function EatArrowKeys(const {%H-}AKey: Word): Boolean; override;
  public
    procedure InitializeWidget; override;
    procedure SetFocus; override;
    function getHorizontalScrollbar: PGtkScrollbar; override;
    function getVerticalScrollbar: PGtkScrollbar; override;
    function GetScrolledWindow: PGtkScrolledWindow; override;
  public
    function GetSelCount: Integer;
    function GetSelection: PGtkTreeSelection;
    function GetItemRect(const AIndex: integer): TRect;
    function GetIndexAtXY(const X, Y: integer): integer;
    function GetItemSelected(const AIndex: Integer): Boolean;
    function GetScrollWidth: integer;
    procedure SetScrollWidth(const AValue: integer);
    procedure SelectItem(const AIndex: Integer; ASelected: Boolean);
    procedure SetTopIndex(const AIndex: Integer);
    property ItemIndex: Integer read GetItemIndex write SetItemIndex;
    property MultiSelect: Boolean read GetMultiSelect write SetMultiSelect;
    property ListBoxStyle: TListBoxStyle read FListBoxStyle write SetListBoxStyle;
  end;

  { TGtk3CheckListBox }

  TGtk3CheckListBox = class(TGtk3ListBox)
  strict private
    class procedure CheckListBoxDataFunc(tree_column: PGtkTreeViewColumn;
      cell: PGtkCellRenderer; tree_model: PGtkTreeModel; iter: PGtkTreeIter;
      data: gPointer); cdecl; static;
    class procedure CheckListBoxToggle(
      cellrenderertoggle: PGtkCellRendererToggle; arg1: PGChar; AData: GPointer
      ); cdecl; static;
  protected
    function CreateWidget(const {%H-}Params: TCreateParams): PGtkWidget; override;
  end;

  { TGtk3ListView }

  TGtk3ListView = class(TGtk3ScrollableWin)
  strict private
    class procedure ListViewColumnClicked(column: PGtkTreeViewColumn;
      AData: GPointer); cdecl; static;
    class procedure ListViewGetPixbufDataFuncForColumn(
      tree_column: PGtkTreeViewColumn; cell: PGtkCellRenderer;
      tree_model: PGtkTreeModel; iter: PGtkTreeIter; AData: GPointer); cdecl; static;
    class function ListViewItemPreSelected(selection: PGtkTreeSelection;
      model: PGtkTreeModel; path: PGtkTreePath;
      path_is_currently_selected: GBoolean; AData: GPointer): GBoolean; cdecl; static;
    class procedure ListViewItemSelected(ASelection: PGtkTreeSelection;
      AData: GPointer); cdecl; static;
    class procedure ListViewCursorChanged(ATreeView: PGtkTreeView;
      AData: GPointer); cdecl; static;
  private
    FPreselectedIndices: TFPList;
    FIconViewSelOld: array of Boolean;
    FImages: TFPList;
    FIsTreeView: Boolean;
    FViewStyle: TViewStyle;
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    function EatArrowKeys(const {%H-}AKey: Word): Boolean; override;
    class function selection_changed(AIconView: PGtkIconView; aData: gPointer):gboolean; cdecl; static;
  public
    destructor Destroy; override;
    {interface implementation}
    function getHorizontalScrollbar: PGtkScrollbar; override;
    function getVerticalScrollbar: PGtkScrollbar; override;
    function GetScrolledWindow: PGtkScrolledWindow; override;
    procedure ClearImages;
    procedure SyncImages;
    procedure ColumnDelete(AIndex: Integer);
    function ColumnGetWidth(AIndex: Integer): Integer;
    procedure ColumnInsert(AIndex: Integer; AColumn: TListColumn);
    procedure SetAlignment(AIndex: Integer; {%H-}AColumn: TListColumn; AAlignment: TAlignment);
    procedure SetColumnAutoSize(AIndex: Integer; {%H-}AColumn: TListColumn; AAutoSize: Boolean);
    procedure SetColumnCaption(AIndex: Integer; {%H-}AColumn: TListColumn; const ACaption: String);
    procedure SetColumnMaxWidth(AIndex: Integer; {%H-}AColumn: TListColumn; AMaxWidth: Integer);
    procedure SetColumnMinWidth(AIndex: Integer; {%H-}AColumn: TListColumn; AMinWidth: Integer);
    procedure SetColumnWidth(AIndex: Integer; {%H-}AColumn: TListColumn; AWidth: Integer);
    procedure SetColumnVisible(AIndex: Integer; {%H-}AColumn: TListColumn; AVisible: Boolean);
    procedure ColumnSetSortIndicator(const AIndex: Integer; const {%H-}AColumn: TListColumn; const ASortIndicator: TSortIndicator);

    procedure UpdateItem(AIndex:integer;AItem: TListItem);
    procedure ItemDelete(AIndex: Integer);
    function  ItemDisplayRect(AIndex: Integer; ASubItem: integer; ACode: TDisplayCode): TRect;
    procedure ItemInsert(AIndex: Integer; AItem: TListItem);
    function ItemPosition(AIndex: integer): TPoint;
    procedure ItemSetText(AIndex, ASubIndex: Integer; AItem: TListItem; const AText: String);
    procedure ItemSetImage(AIndex, ASubIndex: Integer; AItem: TListItem);
    procedure ItemSetState(const AIndex: Integer; const {%H-}AItem: TListItem; const AState: TListItemState;
      const AIsSet: Boolean);
    function ItemGetState(const AIndex: Integer; const {%H-}AItem: TListItem; const AState: TListItemState;
      out AIsSet: Boolean): Boolean;
    procedure setItemWidth(const AImageListWidth: integer=0); //calculates width of vsIcon item. Param aWidth is imageList.Width
    procedure ScrollToRow(const ARow: integer);
    procedure UpdateImageCellsSize;

    property Images: TFPList read FImages write FImages;
    property IsTreeView: Boolean read FIsTreeView;
    property ViewStyle: TViewStyle read FViewStyle;
  end;

  { TGtk3Box }

  TGtk3Box = class(TGtk3Container)

  end;

  { TGtk3StatusBarPanel }

  TGtk3StatusBarPanel = class(TCollectionItem)
  private
    FLabel: PGtkLabel;
    function GetPanelText: string;
    function GetPanelWidth: integer;
    procedure SetPanelText(AValue: string);
    procedure SetPanelWidth(AValue: integer);
  public
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
    property PanelText: string read GetPanelText write SetPanelText;
    property PanelWidth: integer read GetPanelWidth write SetPanelWidth;
  end;

  { TGtk3StatusBarPanels }

  TGtk3StatusBarPanels = class(TCollection)
  private
    function GetPanel(AIndex: integer): TGtk3StatusBarPanel;
  protected
    FStatusBar: TGtk3Widget;
  public
    constructor Create(AStatusBar: TGtk3Widget);
    function Add: TGtk3StatusBarPanel;
    function AddPanel(APanel: TStatusPanel; ABox: PGtkBox): TGtk3StatusBarPanel;
    property Panels[AIndex: integer]: TGtk3StatusBarPanel read GetPanel;
  end;

  { TGtk3Panel }

  TGtk3Panel = class(TGtk3Bin)
  strict private
    class procedure PanelLayoutSizeAllocate(AWidget: PGtkWidget;
      AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
  private
    FBorderStyle: TBorderStyle;
    procedure SetBorderStyle(AValue: TBorderStyle);
  protected
    procedure ConnectSizeAllocateSignal(ToWidget: PGtkWidget); override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    procedure DoBeforeLCLPaint; override;
    procedure setText(const AValue: String); override;
  public
    procedure preferredSize(var PreferredWidth, PreferredHeight: integer;
      WithThemeSpace: Boolean); override;
    property BorderStyle: TBorderStyle read FBorderStyle write SetBorderStyle;
  end;

  { TGtk3WinControlPanel }
  // A lightweight GtkLayout-based container for pure TWinControl subclasses
  // that act as transparent structural containers without custom painting.
  // Unlike TGtk3CustomControl, this has no GtkScrolledWindow overhead,
  // no wtScrollingWin flag (so ShowHide immediately realizes the GtkLayout),
  // and uses TGtk3Widget.getClientRect (get_allocation based) for reliable
  // client-rect queries at any point after SetBounds.
  TGtk3WinControlPanel = class(TGtk3Panel)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams): PGtkWidget; override;
  end;

  { TGtk3StatusBar }

  TGtk3StatusBar = class(TGtk3Panel)
  strict private
    class function StatusBarPanelDraw(AWidget: PGtkWidget; ACairo: PCairo_t;
      AData: GPointer): GBoolean; cdecl; static;
    class procedure StatusBarLayoutSizeAllocate(AWidget: PGtkWidget;
      AGdkRect: PGdkRectangle; AData: gpointer); cdecl; static;
    class function SizeGripDraw(AWidget: PGtkWidget; ACairo: PCairo_t;
      AData: gpointer): GBoolean; cdecl; static;
    class function SizeGripButtonPress(AWidget: PGtkWidget;
      AEvent: PGdkEventButton; AData: gpointer): GBoolean; cdecl; static;
    class procedure SizeGripRealize(AWidget: PGtkWidget;
      AData: gpointer); cdecl; static;
  private
    FBox: PGtkWidget;
    FSizeGrip: PGtkWidget; //GtkDrawingArea at right end, mimics SizeGrip, nil when SizeGrip=False
    procedure ConnectPanelEvents(ALabel: PGtkLabel; APanelIndex: Integer);
    procedure FixLastPanelExpand;
  protected
    FPanels: TGtk3StatusBarPanels;
    FSimplePanel: PGtkLabel;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    destructor Destroy; override;
    function getClientOffset: TPoint; override;
    function GetBox: PGtkWidget;
    procedure InitializeWidget; override;
    procedure PanelUpdate(AStatusBar: TStatusBar; APanelIndex: Integer);
    procedure SetPanelText(const AText: string; const APanelIndex: integer);
    procedure SetSimpleText(const AText: string);
    procedure SetSizeGrip(AValue: Boolean);
    procedure UpdateStatusBar(AStatusBar: TStatusBar);
  end;

  { TGtk3GroupBox }

  TGtk3GroupBox = class(TGtk3Bin)
  strict private
    class procedure GroupBoxLayoutSizeAllocate(AWidget: PGtkWidget;
      AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
    class procedure GroupBoxSizeAllocate(AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
  private
    FGroupBoxType:TGtk3GroupBoxType;
    function GetInnerClientRect(Frame:PGtkWidget):TRect;
  protected
    procedure DoBeforeLCLPaint; override;
    procedure ConnectSizeAllocateSignal(ToWidget: PGtkWidget); override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    function getText: String; override;
    procedure setText(const AValue: String); override;
  public
    function getClientOffset:TPoint; override;
    function getClientRect:TRect; override;
    property GroupBoxType: TGtk3GroupBoxType read FGroupBoxType write FGroupBoxType;
  end;

  { TGtk3ComboBox }

  TGtk3ComboBox = class(TGtk3Bin)
  private
    FCellView: PGtkCellView;
    FDropDownRePopup: Boolean;
    FDropDownModelChanged: Boolean;
    function GetItemIndex: Integer;
    procedure SetDroppedDown(AValue: boolean);
    procedure SetItemIndex(AValue: Integer);
    function GetDroppedDown: boolean;
  strict private
    class procedure ComboSizeAllocate(AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
    class procedure ComboBoxChanged({%H-}ACombo: PGtkComboBox; AData: gpointer); cdecl; static;
    class procedure EntryChanged({%H-}AEntry: PGtkEntry; AData: gpointer); cdecl; static;
    class function EntryFocusIn(AEntry: PGtkWidget; Event: PGdkEventFocus; AData: gpointer): gboolean; cdecl; static;
    class procedure NotifySignal(AObject: PGObject; pspec: PGParamSpec; AData: GPointer); cdecl; static;
    class procedure ModelChangedSignal(AData: GPointer); cdecl; static;
  protected
    procedure ConnectSizeAllocateSignal(ToWidget:PGtkWidget);override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    procedure DestroyWidget; override;
    function EatArrowKeys(const AKey: Word): Boolean; override;
    function getText: String; override;
    procedure setText(const AValue: String); override;
  public
    procedure DumpPrivateStructValues(const ADbgEvent: String);
  public
    function CanFocus: Boolean; override;
    procedure SetBounds(ALeft,ATop,AWidth,AHeight:integer); override;
    procedure SetFocus; override;
    function GetCellView: PGtkCellView;
    function GetPopupWidget: PGtkWidget;
    function GetButtonWidget: PGtkWidget;
    function GetArrowWidget: PGtkWidget;
    function getSelStart: integer;
    function getSelLength: integer;
    function getMaxLength: integer;
    procedure SetMaxLength(const AMaxLength: integer);
    procedure SetSelStart(const ANewStart: integer);
    procedure SetSelLength(const ANewLength: integer);
    procedure InitializeWidget; override;
    procedure SetTextHint(const AHint: string);
    property DroppedDown: boolean read GetDroppedDown write SetDroppedDown;
    property ItemIndex: Integer read GetItemIndex write SetItemIndex;
  end;

  { TGtk3Button }

  TGtk3Button = class(TGtk3Bin)
  private
    FMargin: Integer;
    FLayout: Integer;
    FSpacing: Integer;
    FImage: TBitmap;
    function getLayout: Integer;
    function getMargin: Integer;
    procedure SetLayout(AValue: Integer);
    procedure SetMargin(AValue: Integer);
    procedure SetSpacing(AValue: Integer);
  strict private
    class function ButtonMouseEvent(aWidget: PGtkWidget; aEvent: PGdkEvent;
      aData: gpointer): gboolean; cdecl; static;
  protected
    function GetDefaultTextJustification: TGtkJustification; virtual;
    procedure SetImage(AImage:TBitmap);
    function getText: String; override;
    procedure setText(const AValue: String); override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    destructor Destroy; override;
    procedure InitializeWidget; override;
    function IsWidgetOk: Boolean; override;
    procedure SetDefault(const ADefault: Boolean);
    procedure ApplyChildAlignment;
    procedure preferredSize(var PreferredWidth, PreferredHeight: integer; {%H-}WithThemeSpace: Boolean); override;
    property Layout: Integer read getLayout write SetLayout;
    property Margin: Integer read getMargin write SetMargin;
    property Spacing: Integer read FSpacing write SetSpacing;
    property Image:TBitmap read fImage write SetImage;
  end;

  { TGtk3ToggleButton }

  TGtk3ToggleButton = class(TGtk3Button)
  strict private
    class procedure ButtonToggled(AWidget: PGtkToggleButton; AData: gPointer);
      cdecl; static;
  protected
    FSetState: TCheckBoxState;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure InitializeWidget; override;
  end;

  { TGtk3CheckBox }

  TGtk3CheckBox = class(TGtk3ToggleButton)
  private
    function GetState: TCheckBoxState;
    procedure SetState(AValue: TCheckBoxState);
  protected
    function GetDefaultTextJustification: TGtkJustification; override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    procedure SetBounds(ALeft,ATop,AWidth,AHeight:integer); override;
    property State: TCheckBoxState read GetState write SetState;
  end;

  { TGtk3RadioButton }

  TGtk3RadioButton = class(TGtk3CheckBox)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    function getClientRect:TRect; override;
    procedure SetParent(AParent: TGtk3Widget; const ALeft, ATop: Integer); override;
  end;

  { TGtk3CustomControl }

  TGtk3CustomControl = class(TGtk3ScrollableWin)
    strict private
      class procedure ScrollbarVisibilityChanged(AWidget: PGtkWidget; Data: gpointer); cdecl; static;
      class procedure ScrollbarSizeAllocateChanged(AWidget: PGtkWidget; Allocation: PGtkAllocation; Data: gpointer); cdecl; static;
    protected
      procedure ConnectSizeAllocateSignal(ToWidget: PGtkWidget); override;
      function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
      function EatArrowKeys(const {%H-}AKey: Word): Boolean; override;
    public
      procedure DoBeforeLCLPaint; override;
      procedure InitializeWidget; override;
      function getViewport: PGtkViewport; override;
      procedure preferredSize(var PreferredWidth, PreferredHeight: integer; {%H-}WithThemeSpace: Boolean); override;
      procedure SetBounds(ALeft, ATop, AWidth, AHeight: integer); override;
      function getClientRect: TRect; override;
      function getHorizontalScrollbar: PGtkScrollbar; override;
      function getVerticalScrollbar: PGtkScrollbar; override;
      function GetScrolledWindow: PGtkScrolledWindow; override;
  end;

  { TGtk3ToolBar }

  TGtk3ToolBar = class(TGtk3CustomControl)
  public
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  end;

  { TGtk3ScrollingWinControl }

  TGtk3ScrollingWinControl = class(TGtk3CustomControl)
  strict private
    class procedure ScrollingWinControlFixedSizeAllocate(AWidget: PGtkWidget;
      AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
    protected
      function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  end;

  { TGtk3Splitter }

  TGtk3Splitter = class(TGtk3Panel)
  public
  end;


  { TGtk3WindowResizeState }

  TGtk3WindowResizeState = record
    InWindowSizeAllocate: Boolean;
    PendingResizeSource: guint;
    PendingResizeW: gint;
    PendingResizeH: gint;
    LastResizeW: gint;
    LastResizeH: gint;
    LastWSATime: Int64;
    PrevWSATime: Int64;
    // CSD shadow margin = get_allocation - get_size (0 on X11 with SSD).
    // Stored here so SetBounds and DeferredResizeCB can convert from
    // allocation-space (what LCL tracks) to content-space (what resize() takes).
    ShadowW: gint;
    ShadowH: gint;
    WaylandChromeTries: gint;
    HaveLastMove: Boolean;
    LastMoveX: gint;
    LastMoveY: gint;
  end;

  { TGtk3Window }

  TGtk3Window = class(TGtk3ScrollingWinControl) {we are TGtk3Bin actually, but it won't hurt since we need scroll}
  private
    FIcon: PGdkPixBuf;
    FScrollWin: PGtkScrolledWindow;
    FMenuBar: PGtkMenuBar;
    FBox: PGtkBox;

    FMDIArea: TGtk3MDIArea; //available only when LCLObject is fsMDIForm
    FWaylandIconified: Boolean;
    FWasActive: Boolean;
    FInitialBackground: Boolean;

    {Deferred resize: when SetBounds is called from within the synchronous
     WindowSizeAllocate delivery, resize() is deferred to a g_idle_add callback
     that fires once the GDK event queue is empty  - no echo loop. }
    FResizeState: TGtk3WindowResizeState;
    function GetCSDShadowW: gint;
    function GetCSDShadowH: gint;
    function GetSkipTaskBarHint: Boolean;
    function GetTitle: String;
    procedure SetIcon(AValue: PGdkPixBuf);
    procedure SetSkipTaskBarHint(AValue: Boolean);
    procedure SetTitle(const AValue: String);
    class procedure TrackWindowActivate(AObject: PGObject; APSpec: PGParamSpec;
      Data: gpointer); cdecl; static;
    class function WindowFocusIn(AWidget: PGtkWidget; AEvent: PGdkEventFocus; AData: gpointer): gboolean; cdecl; static;
    class function WindowFocusOut(AWidget: PGtkWidget; AEvent: PGdkEventFocus; AData: gpointer): gboolean; cdecl; static;
    class procedure WindowHideSignal(AWidget: PGtkWidget; AData: gpointer); cdecl; static;
    class procedure MDILayoutSizeAllocate(AWidget: PGtkWidget; AAlloc: PGdkRectangle; AData: gpointer); cdecl; static;
  strict private
    class function WindowMapEvent(awidget:PGtkWindow;AEvent: PGdkEventAny; adata: gpointer): gboolean; cdecl; static; //uses lcl-window-first-map data.
    class function WindowUnMapEvent(awidget:PGtkWindow;AEvent: PGdkEventAny; adata: gpointer): gboolean; cdecl; static;
    class function WindowMoveEvent(awidget: PGtkWindow; AEvent: PGdkEventConfigure; adata: gpointer): gboolean; cdecl; static;
    class procedure WindowSizeAllocate(AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
    {$IFDEF GTK3USEDEFERREDRESIZING}
    class procedure WindowSizeAllocateAfter(AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl; static;
    {$ENDIF}
    class function WindowStateSignal(AWidget: PGtkWidget; AEvent: PGdkEvent; AData: gPointer): gboolean; cdecl; static;
    class procedure WaylandPopupSetFocus(AWindow: PGtkWindow; AWidget: PGtkWidget;
      AData: gpointer); cdecl; static;
    class procedure WaylandAnnounceCSD(AWidget: PGtkWidget; AData: gpointer); cdecl; static;
    class procedure WindowRealizeBackground(AWidget: PGtkWidget; AData: gpointer); cdecl; static;
    class function DeferredResizeCB(data: gpointer): gboolean; cdecl; static;
    class function MenuBarEnterNotify(AWidget: PGtkWidget; AEvent: PGdkEventCrossing; AData: gpointer): gboolean; cdecl; static;
  protected
    FFirstMapRect: TRect;
    FStateFlags: TGtk3WindowStateFlags;
    procedure ConnectSizeAllocateSignal(ToWidget: PGtkWidget); override;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
    function EatArrowKeys(const {%H-}AKey: Word): Boolean; override;
    function GetWindowFunction(AForm: TCustomForm): TGdkWMFunction;
    function getText: String; override;
    procedure setText(const AValue: String); override;
  public
    // function getClientBounds: TRect; override;
    function getViewport: PGtkViewport; override;
    function getClientRect: TRect; override;
    function getHorizontalScrollbar: PGtkScrollbar; override;
    function getVerticalScrollbar: PGtkScrollbar; override;
    function GetScrolledWindow: PGtkScrolledWindow; override;
    procedure InitializeWidget; override;
    function ShowState(nstate:integer):boolean; // winapi ShowWindow
    procedure UpdateWindowFunctions; virtual;
    procedure UpdateWindowState; // LCL WindowState
    class function decoration_flags(Aform: TCustomForm): TGdkWMDecoration;
  public
    procedure DoBeforeLCLPaint; override;
    procedure SetBounds(ALeft,ATop,AWidth,AHeight:integer); override;
    destructor Destroy; override;
    procedure Activate; override;
    function CloseQuery: Boolean;
    function GetWindow: PGdkWindow; override;
    function GetMenuBar: PGtkMenuBar;
    function GetMenuBarHeight: gint;
    function GetBox: PGtkBox;
    function GetWindowState: TGdkWindowState;
    property StateFlags: TGtk3WindowStateFlags read FStateFlags write FStateFlags;
    property Icon: PGdkPixBuf read FIcon write SetIcon;
    property SkipTaskBarHint: Boolean read GetSkipTaskBarHint write SetSkipTaskBarHint;
    property Title: String read GetTitle write SetTitle;
    property CSDShadowW: gint read GetCSDShadowW;
    property CSDShadowH: gint read GetCSDShadowH;

    // MDI support
    function IsMdiForm: Boolean;
    function IsMdiChild: Boolean;
    property MDIArea: TGtk3MDIArea read FMDIArea;
    function MDIWorkspace: TGtk3MDIWorkspace;
    procedure MDIChildActivated(AFrame: TGtk3MDIChildFrame);
    procedure MDIChildDeactivated(AFrame: TGtk3MDIChildFrame);
    function MDIChildCloseQuery(AFrame: TGtk3MDIChildFrame): Boolean;
    procedure MDIChildStateChanged(AFrame: TGtk3MDIChildFrame);
    procedure MDINoActiveChild(Sender: TObject);
  end;

  { TGtk3HintWindow }

  TGtk3HintWindow = class(TGtk3Window)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  end;

  { TGtk3MDIChildWindow }

  TGtk3MDIChildWindow = class(TGtk3Window)
  private
    FMDIFrame: TGtk3MDIChildFrame;
    procedure ApplyMDIPosition(AForm: TCustomForm);
  protected
    function CreateWidget(const {%H-}Params: TCreateParams): PGtkWidget; override;
    procedure setText(const AValue: String); override;
  public
    procedure InitializeWidget; override;
    destructor Destroy; override;
    procedure SetBounds(ALeft, ATop, AWidth, AHeight: Integer); override;
    procedure Activate; override;
    property MDIFrame: TGtk3MDIChildFrame read FMDIFrame;
  end;

  { TGtk3MDIArea }

  TGtk3MDIArea = class(TGtk3Widget)
  private
    FWorkspace: TGtk3MDIWorkspace;
    FAppliedX, FAppliedY: Integer;
    FAppliedW, FAppliedH: Integer;
  public
    constructor Create(const AMDIForm: TWinControl); reintroduce;
    destructor Destroy; override;
    function getClientRect: TRect; override;
    property Workspace: TGtk3MDIWorkspace read FWorkspace;
  end;

  { TGtk3Dialog }

  TGtk3Dialog = class(TGtk3Widget)
  private
    class function CloseCB(dlg:TGtk3Dialog): GBoolean; cdecl;
    class function CloseQueryCB(w:PGtkWidget;dlg:TGtk3Dialog): GBoolean; cdecl;
    class function DestroyCB(dlg:TGtk3Dialog): GBoolean; cdecl;
    class function ResponseCB(response_id:gint; dlg: TGtk3Dialog): GBoolean; cdecl;
    class function RealizeCB(dlg:TGtk3Dialog): GBoolean; cdecl;
  protected
    function response_handler(response_id:TGtkResponseType):boolean; virtual;
    function close_handler():boolean; virtual;
    procedure SetCallbacks; virtual;
    function CreateWidget(const {%H-}Params: TCreateParams):PGtkWidget; override;
  public
    CommonDialog: TCommonDialog;
    procedure InitializeWidget; override;
    procedure CloseDialog; virtual;
  end;

  { TGtk3FileDialog }

  TGtk3FileDialog = class(TGtk3Dialog)
  private
  protected
    function CreateWidget(const {%H-}Params: TCreateParams): PGtkWidget; override;
  public
    constructor Create(const ACommonDialog: TCommonDialog); virtual; overload;
  end;

  { TGtk3FontSelectionDialog }

  TGtk3FontSelectionDialog = class(TGtk3Dialog)
  protected
    function response_handler(resp_id:TGtkResponseType):boolean; override;
  public
    procedure InitializeWidget; override;
    constructor Create(const ACommonDialog: TCommonDialog); virtual; overload;
  end;

  { TGtk3ColorSelectionDialog }

  TGtk3ColorSelectionDialog = class(TGtk3Dialog)
  public
    procedure InitializeWidget; override;
    constructor Create(const ACommonDialog: TCommonDialog); virtual; overload;
  end;

  { TGtk3newColorSelectionDialog }

  TGtk3newColorSelectionDialog = class(TGtk3Dialog)
  protected
    function response_handler(resp_id:TGtkResponseType):boolean; override;
  public
    constructor Create(const ACommonDialog: TCommonDialog); virtual; overload;
    procedure InitializeWidget; override;
    class procedure color_to_rgba(clr:TColor;out rgba:TgdkRGBA);
    class function rgba_to_color(const rgba:TgdkRGBA):TColor;
  end;

  { TGtk3GLArea }
  TGtk3GLArea = class(TGtk3Widget)
  protected
    function CreateWidget(const {%H-}Params: TCreateParams): PGtkWidget; override;
  public
    procedure Update({%H-}ARect: PRect); override;
  end;

  { TGtk3DesignWidget }

  TGtk3DesignWidget = class(TGtk3Window)
  private
    class function Gtk3DrawDesignerBg(AWidget: PGtkWidget; AContext: Pcairo_t;
      AData: gpointer): gboolean; cdecl; static;
    class function Gtk3DrawDesigner(AWidget: PGtkWidget; AContext: Pcairo_t;
      Data: gpointer): gboolean; cdecl; static;
  protected
    FDesignContext: HDC;
    procedure BringDesignerToFront;
    procedure ResizeDesigner;
    function CreateWidget(const {%H-}Params: TCreateParams): PGtkWidget; override;
    function GetContext: HDC; override;
  public
    procedure InitializeWidget; override;
    function GtkEventPaint(Sender: PGtkWidget; AContext: Pcairo_t): Boolean; override; cdecl;
    procedure lowerWidget; override;
    procedure raiseWidget; override;
    property DesignContext: HDC read FDesignContext;
  end;

const
  LISTVIEW_DEFAULT_COLUMN = 1;
  GTKMINIMUMSIZE = 16;

//gdb callable debug resolver. PGtkWidget -> LCL name/bounds/parent.
// Usage in gdb:  call eg (void) Gtk3DbgWidget((void*)0xfbe920)
procedure Gtk3DbgWidget(AWidget: PGtkWidget); cdecl;
procedure Gtk3UpdateNonModalOverModal(const AModalLevel: Integer; const AFocused: PGtkWidget);
// On Wayland a borderless popup with a transient parent maps as wl_subsurface,
// clipped to the parent. A device grab makes GDK create an unclipped
// xdg_popup with an xdg_popup.grab instead (e.g. the TDateTimePicker calendar). (#42799)
procedure Gtk3WaylandShowPopupForm(AWindow: PGtkWindow);
// Release the pointer grab taken for a popup when the popup closes. (#42799)
procedure Gtk3WaylandReleasePopupGrab(AWindow: PGtkWindow);
// Show the popup later, when LCL has set the final position of the form. (#42799)
procedure Gtk3WaylandScheduleShowPopupForm(AWindow: PGtkWindow);

// Helper `(F.PopupMode <> pmNone) or (F.FormStyle in fsAllStayOnTop)`
function IsPopupForm(F: TCustomForm): Boolean;

implementation

uses {$IFDEF GTK3DEBUGKEYPRESS}TypInfo,{$ENDIF}gtk3int, gtk3caret, imglist,
  uriparser, lclproc, LazLogger, WSControls;

procedure gdk_window_set_background_rgba(window: PGdkWindow; rgba: PGdkRGBA); cdecl; external LazGdk3_library name 'gdk_window_set_background_rgba';
procedure gdk_window_set_background_pattern(window: PGdkWindow; pattern: Pcairo_pattern_t); cdecl; external LazGdk3_library name 'gdk_window_set_background_pattern';

var
  // The popup window that currently holds the pointer grab, see Gtk3WaylandGrabPointer. (#42799)
  Gtk3WaylandPopupGrabWindow: PGtkWindow = nil;

procedure Gtk3WaylandPopupGrabLost(AWidget: PGtkWidget; AData: gpointer); cdecl;
begin
  // The popup window was hidden or destroyed without TGtk3WSCustomForm.ShowHide
  // (closed by Close/Release, e.g. the calendar on ESC): release the pointer
  // grab; a delayed hide of an older popup must not release a newer grab. (#42799)
  Gtk3WaylandReleasePopupGrab(PGtkWindow(AWidget));
end;

// The pointer grab is needed before the window is shown and only through
// gdk_device_grab: gdk_seat_grab() does not set grab_input_seat, which GDK
// checks in should_map_as_popup().
procedure Gtk3WaylandGrabPointer(AWindow: PGtkWindow);
var
  ASeat: PGdkSeat;
  APointer: PGdkDevice;
begin
  ASeat := gdk_display_get_default_seat(gdk_window_get_display(AWindow^.window));
  if not Assigned(ASeat) then
    Exit;
  APointer := gdk_seat_get_pointer(ASeat);
  if Assigned(APointer) then
  begin
    if Gtk3WaylandPopupGrabWindow <> nil then
      Gtk3WaylandReleasePopupGrab(Gtk3WaylandPopupGrabWindow);
    gdk_device_grab(APointer, AWindow^.window, GDK_OWNERSHIP_NONE, True,
      GDK_ALL_EVENTS_MASK, nil, GDK_CURRENT_TIME);
    Gtk3WaylandPopupGrabWindow := AWindow;
    if g_object_get_data(PGObject(AWindow), 'lcl-wayland-popup-grab') = nil then
    begin
      g_object_set_data(PGObject(AWindow), 'lcl-wayland-popup-grab', {%H-}Pointer(1));
      // A popup form may be closed with Close/Release and never get
      // ShowHide(False); release the grab on the window's own signals. (#42799)
      g_signal_connect_data(PGObject(AWindow), 'hide',    TGCallback(@Gtk3WaylandPopupGrabLost), nil, nil, G_CONNECT_DEFAULT);
      g_signal_connect_data(PGObject(AWindow), 'destroy', TGCallback(@Gtk3WaylandPopupGrabLost), nil, nil, G_CONNECT_DEFAULT);
    end;
  end;
end;

procedure Gtk3WaylandReleasePopupGrab(AWindow: PGtkWindow);
var
  ASeat: PGdkSeat;
  APointer: PGdkDevice;
  ADisplay: PGdkDisplay;
begin
  if (Gtk3WaylandPopupGrabWindow = nil) or
     // Only the window that owns the grab may release it: a delayed hide of an
     // older popup must not cancel the grab of a newer one.
     ((AWindow <> nil) and (Gtk3WaylandPopupGrabWindow <> AWindow)) then
    Exit;
  // The stored window may be destroyed already: prefer the display of the
  // given window, fall back to the default one.
  if (AWindow <> nil) and Gtk3IsGtkWindow(AWindow) and Gtk3IsGdkWindow(AWindow^.window) then
    ADisplay := gdk_window_get_display(AWindow^.window)
  else
    ADisplay := gdk_display_get_default();
  if ADisplay = nil then
  begin
    Gtk3WaylandPopupGrabWindow := nil;
    Exit;
  end;
  ASeat := gdk_display_get_default_seat(ADisplay);
  if Assigned(ASeat) then
  begin
    APointer := gdk_seat_get_pointer(ASeat);
    if Assigned(APointer) then
      gdk_device_ungrab(APointer, GDK_CURRENT_TIME);
  end;
  Gtk3WaylandPopupGrabWindow := nil;
end;

function Gtk3WaylandPopupLCLForm(AWindow: PGtkWindow): TCustomForm;
var
  AWidget: TGtk3Widget;
begin
  Result := nil;
  if (AWindow = nil) or not Gtk3IsGtkWindow(AWindow) then
    Exit;
  AWidget := Gtk3WidgetFromGtkWidget(PGtkWidget(AWindow));
  if Assigned(AWidget) and (AWidget.LCLObject is TCustomForm) then
    Result := TCustomForm(AWidget.LCLObject);
end;

// Show the popup later: LCL may set the final position of the form after Show
// (TCalendarPopupForm.KeepInView), and a mapped xdg_popup cannot be moved.
// So the window stays hidden until the next message loop iteration. (#42799)
type
  TGtk3WaylandPopupAsync = class
  public
    procedure ShowLater(Data: PtrInt);
  end;

var
  Gtk3WaylandPopupAsyncObj: TGtk3WaylandPopupAsync = nil;
  // A non-modal window shown above a modal form that must get the activation
  // back, see Gtk3UpdateNonModalOverModal. (#42799)
  Gtk3PresentWindow: PGtkWindow = nil;
  Gtk3PresentModalForm: TCustomForm = nil;
  // Last form that received a mouse press. A focus change caused by a real click
  // on the modal form is followed by such a press and must not be undone.
  Gtk3LastPressForm: TCustomForm = nil;
  Gtk3LastPressTick: QWord = 0;

function IsPopupForm(F: TCustomForm): Boolean;
begin
  Result:=
    (F.PopupMode <> pmNone) or
    (F.FormStyle in fsAllStayOnTop);
end;

// A borderless popup form (calendar of TDateEdit/TTimeEdit/TDateTimePicker) is
// visible. It is shown without activation on Wayland: the activation goes to
// the active window, so presenting the form under the popup would close it.
function Gtk3HasVisiblePopupForm: Boolean;
var
  i: Integer;
  F: TCustomForm;
  W: PGtkWindow;
begin
  Result := False;
  if Screen = nil then
    Exit;
  for i := 0 to Screen.CustomFormCount - 1 do
  begin
    F := Screen.CustomForms[i];
    if not F.HandleAllocated then
      Continue;
    W := PGtkWindow(TGtk3Widget(F.Handle).Widget);
    if Gtk3IsGtkWindow(W) and PGtkWidget(W)^.get_visible and
       (F.BorderStyle = bsNone) and IsPopupForm(F) and
       not (fsModal in F.FormState) then
      Exit(True);
  end;
end;

// A visible drop-down popup form that belongs to the same GtkWindowGroup as
// AWindow: pressing the form below such a popup must close it, even when the
// popup is not the LCL focused form (its activation can be lost on Wayland) (#42799)
function Gtk3VisibleGroupPopupForm(AWindow: PGtkWindow): TCustomForm;
var
  i: Integer;
  F: TCustomForm;
  W: PGtkWindow;
begin
  Result := nil;
  if (Screen = nil) or (AWindow = nil) or not Gtk3IsGtkWindow(AWindow) or
    not AWindow^.has_group then
    Exit;
  for i := 0 to Screen.CustomFormCount - 1 do
  begin
    F := Screen.CustomForms[i];
    if not F.HandleAllocated or not F.Visible or
      (F.BorderStyle <> bsNone) or not IsPopupForm(F) or
      (fsModal in F.FormState) then
        Continue;
    W := PGtkWindow(TGtk3Widget(F.Handle).Widget);
    if Gtk3IsGtkWindow(W) and (W <> AWindow) and
       PGtkWidget(W)^.get_mapped and
       (W^.get_group = AWindow^.get_group) then
      Exit(F);
  end;
end;

// A visible LCL drop-down popup form: borderless and shown as a GTK popup by its popup mode (#42799)
function Gtk3IsVisiblePopupForm(AForm: TCustomForm): Boolean;
begin
  Result := Assigned(AForm) and
    (AForm.BorderStyle = bsNone) and IsPopupForm(AForm) and
    not (fsModal in AForm.FormState) and AForm.Visible and
    AForm.HandleAllocated and (TGtk3Widget(AForm.Handle) is TGtk3Window) and
    Gtk3IsGtkWindow(TGtk3Widget(AForm.Handle).Widget) and
    (PGtkWindow(TGtk3Widget(AForm.Handle).Widget)^.get_window_type = GTK_WINDOW_POPUP) and
    PGtkWidget(TGtk3Widget(AForm.Handle).Widget)^.get_mapped;
end;

function Gtk3ActivePopupForm(AWindow: PGtkWindow): TCustomForm;
begin
  Result := Screen.FocusedForm;
  if Gtk3IsVisiblePopupForm(Result) then
    Exit;
  Result := nil;
  if (AWindow <> nil) and Gtk3IsGtkWindow(PGtkWidget(AWindow)) then
    Result := Gtk3VisibleGroupPopupForm(AWindow);
  if not Gtk3IsVisiblePopupForm(Result) then
    Result := nil;
end;

procedure Gtk3DeactivatePopupForm(AForm: TCustomForm);
begin
  // The control that opened the popup still holds the LCL mouse capture: on
  // Wayland the button release goes to the popup window, so the capture is
  // never released and the next click would be delivered to the opener. (#42799)
  SetCaptureControl(nil);
  // Drop the pointer grab the popup took while showing, otherwise the pointer
  // stays attached to the closed popup.
  if AForm.HandleAllocated and (TGtk3Widget(AForm.Handle) is TGtk3Window) and
     Gtk3IsGtkWindow(TGtk3Widget(AForm.Handle).Widget) then
    Gtk3WaylandReleasePopupGrab(PGtkWindow(TGtk3Widget(AForm.Handle).Widget));
  Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel + 1;
  try
    AForm.Perform(CM_DEACTIVATE, 0, 0);
  finally
    Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel - 1;
  end;
  // LCL picker popups are closed by the application deactivate handler, which
  // does not fire while another window of the app is active. Hide first: the
  // owner tracks Visible state (TTimeEdit.FDroppedDown); Close only releases.
  if AForm.Visible and IsPopupForm(AForm) and not (fsModal in AForm.FormState) then
  begin
    AForm.Hide;
    AForm.Close;
  end;
end;

// Present the non-modal window saved by Gtk3UpdateNonModalOverModal unless the
// user clicked the modal form or a popup was opened in the meantime
function Gtk3PresentTimeout({%H-}AData: gpointer): gboolean; cdecl;
var
  AWindow: PGtkWindow;
begin
  Result := False;
  AWindow := Gtk3PresentWindow;
  Gtk3PresentWindow := nil;
  if (AWindow = nil) or not Gtk3IsGtkWindow(AWindow) or
     not AWindow^.get_visible or not Gtk3IsGdkWindow(AWindow^.window) then
    Exit;
  if (Gtk3PresentModalForm <> nil) and
    (Gtk3LastPressForm = Gtk3PresentModalForm) and
    (GetTickCount64 - Gtk3LastPressTick < 400) then
  begin
    Gtk3PresentModalForm := nil;
    Exit;
  end;
  Gtk3PresentModalForm := nil;
  // The popup is mapped between the scheduling and this call. (#42799)
  if Gtk3HasVisiblePopupForm then
    Exit;
  gtk_window_present(AWindow);
end;

procedure TGtk3WaylandPopupAsync.ShowLater(Data: PtrInt);
var
  AWindow: PGtkWindow;
  AForm: TCustomForm;
begin
  AWindow := PGtkWindow(Data);
  if (AWindow = nil) or not Gtk3IsGtkWindow(AWindow) then
    Exit;
  try
    AForm := Gtk3WaylandPopupLCLForm(AWindow);
    if (not Assigned(AForm)) or (not AForm.Visible) or
       (not AForm.HandleAllocated) then
      Exit;
    Gtk3WaylandShowPopupForm(AWindow);
  finally
    g_object_unref(PGObject(AWindow));
  end;
end;

procedure Gtk3WaylandScheduleShowPopupForm(AWindow: PGtkWindow);
begin
  if (AWindow = nil) or not Gtk3IsGtkWindow(AWindow) then
    Exit;
  if not Assigned(Gtk3WaylandPopupAsyncObj) then
    Gtk3WaylandPopupAsyncObj := TGtk3WaylandPopupAsync.Create;
  g_object_ref(PGObject(AWindow));
  Application.QueueAsyncCall(@Gtk3WaylandPopupAsyncObj.ShowLater, PtrInt(AWindow));
end;

procedure Gtk3WaylandShowPopupForm(AWindow: PGtkWindow);
var
  AForm: TCustomForm;
begin
  if (AWindow = nil) or not Gtk3IsGtkWindow(AWindow) or
     not Gtk3IsGdkWindow(AWindow^.window) then
    Exit;
  AForm := Gtk3WaylandPopupLCLForm(AWindow);
  if not Assigned(AForm) then
    Exit;

  // Hide before grabbing: GDK picks the surface type when the window is shown,
  // and the position of an xdg_popup cannot be changed after that. (#42799)
  gtk_widget_hide(PGtkWidget(AWindow));
  // The opener captured the mouse on button down, but the release goes to the
  // popup, so the stale capture routes the next click in the group to the
  // opener (TDateTimePicker reopens). Drop it before the popup takes the pointer.
  if GetCaptureControl <> nil then
    SetCaptureControl(nil);
  Gtk3WaylandGrabPointer(AWindow);
  gtk_widget_show(PGtkWidget(AWindow));
  // No GTK grab is taken after the show: it would steal presses from the popup
  // controls. WidgetEvent handles keyboard and outside clicks; the device grab
  // above only makes GDK create an xdg_popup, and hide() releases the ShowHide grab.
  gdk_display_sync(gdk_window_get_display(AWindow^.window));
end;

procedure Gtk3UpdateNonModalOverModal(const AModalLevel: Integer; const AFocused: PGtkWidget);
var
  i, ALevel: Integer;
  F, TopForm, ModalForm: TCustomForm;
  W, TopW: PGtkWindow;
  AW: TGtk3Widget;
begin
  // On Wayland a modal form can get activation while a non-modal form is shown
  // above it, hiding it behind. Give activation back to the form above; the
  // modal keeps its grab so the main window stays blocked. (#42799)
  if not Gtk3WidgetSet.IsWayland or
     (Screen = nil) or (AModalLevel <= 0) or (AFocused = nil) or
     not Gtk3IsGtkWindow(AFocused) then
    Exit;
  AW := Gtk3WidgetFromGtkWidget(AFocused);
  if (AW = nil) or not (AW.LCLObject is TCustomForm) then
    Exit;
  ModalForm := TCustomForm(AW.LCLObject);
  if not (fsModal in ModalForm.FormState) or Gtk3HasVisiblePopupForm then
    Exit;
  TopForm := nil;
  for i := 0 to Screen.CustomFormCount - 1 do
  begin
    F := Screen.CustomForms[i];
    if (fsModal in F.FormState) or (not F.Visible) or (not F.HandleAllocated) or
       (F.BorderStyle = bsNone) or (F is THintWindow) then
      Continue;
    W := PGtkWindow(TGtk3Widget(F.Handle).Widget);
    if not Gtk3IsGtkWindow(W) then
      Continue;
    ALevel := {%H-}PtrInt(g_object_get_data(PGObject(W), 'lcl-modal-level'));
    if ALevel > AModalLevel then
      TopForm := F;
  end;
  if TopForm = nil then
    Exit;
  TopW := PGtkWindow(TGtk3Window(TopForm.Handle).Widget);
  if not Gtk3IsGtkWindow(TopW) or not TopW^.get_visible then
    Exit;
  // Present in the next loop iteration: the mouse press that caused a real
  // click on the modal form is dispatched right after the focus change and
  // cancels the present (see Gtk3PresentTimeout).
  Gtk3PresentWindow := TopW;
  Gtk3PresentModalForm := ModalForm;
  g_timeout_add(80, TGSourceFunc(@Gtk3PresentTimeout), nil);
end;

// Pressing a form below a modal form must do nothing. `lcl-modal-level` is
// the modal level at show plus one; higher levels stay interactive. Returning
// True in GtkEventMouse/GtkEventMouseMove stops LCL messages and GTK defaults.
function Gtk3FormBlockedByModal(AForm: TCustomForm): Boolean;
var
  W: PGtkWindow;
  ALevel: PtrInt;
begin
  Result := False;
  if (Application = nil) or (Application.ModalLevel <= 0) or (AForm = nil) or not AForm.HandleAllocated then
    Exit;
  W := PGtkWindow(TGtk3Widget(AForm.Handle).Widget);
  if not Gtk3IsGtkWindow(W) or (W^.get_window_type = GTK_WINDOW_POPUP) then
    Exit;
  ALevel := {%H-}PtrInt(g_object_get_data(PGObject(W), 'lcl-modal-level'));
  if fsModal in AForm.FormState then
    Result := (ALevel > 0) and (ALevel < Application.ModalLevel)
  else
    Result := (ALevel > 0) and (ALevel <= Application.ModalLevel);
end;


{$i gtk3lclcombobox.inc}
{$i gtk3lclentry.inc}
{$i gtk3lclbutton.inc}
{$i gtk3lclspinbutton.inc}
{$i gtk3lclspinedit.inc}
{$i gtk3lclframe.inc}
{$i gtk3lclnotebook.inc}
{$i gtk3lclmenuitem.inc}
{$i gtk3lclscrolledwindow.inc}

function Gtk3IsButtonEventFromOtherWindow(AGtk3Widget: TGtk3Widget; AWidget: PGtkWidget; AEvent: PGdkEvent): Boolean;
var
  AWindow: PGdkWindow;
begin
  Result := False;
  if not (wtWindow in AGtk3Widget.WidgetType) or (AWidget <> AGtk3Widget.Widget) or
    not Gtk3IsGtkWindow(AWidget) then
    exit;
  AWindow := AWidget^.get_window;
  if (AWindow = nil) or (AEvent^.button.window = nil) then
    exit;
  Result := gdk_window_get_toplevel(AEvent^.button.window) <> AWindow;
end;

class function TGtk3Widget.WidgetEvent(widget: PGtkWidget; event: PGdkEvent; data: GPointer): gboolean; cdecl;
var
  AForm: TCustomForm;
  AFocusedWidget: PGtkWidget;
  AFocusedLCL: TGtk3Widget;
  AEventWidget: PGtkWidget;
  ATargetWidget: TGtk3Widget;
  AMsgActivate: TLMActivate;
  AHandled: Boolean;
  ABlockTreeViewHover: Boolean;
  APopupForm: TCustomForm;
  APopupWindow: PGdkWindow;
  AX, AY: gint;
  AInsidePopup: Boolean;

  // A form below the active modal form must not react to the mouse at all:
  // returning TRUE stops the LCL handler and GTK defaults, so no menu or
  // drop-down opens. `lcl-modal-level` is the modal level at show plus one. (#42799)
  function IsBlockedByModal: Boolean;
  var
    AForm: TCustomForm;
  begin
    if TGtk3Widget(Data).LCLObject is TCustomForm then
      AForm := TCustomForm(TGtk3Widget(Data).LCLObject)
    else if TGtk3Widget(Data).LCLObject is TControl then
      AForm := GetParentForm(TControl(TGtk3Widget(Data).LCLObject))
    else
      Exit(False);
    Result := Gtk3FormBlockedByModal(AForm);
  end;

begin
  Result := gtk_false;
  if (Data = nil) or (TGtk3Widget(Data).LCLObject = nil) then
    Exit;
  {$IFDEF GTK3DEBUGCOMBOBOX}
  if (Data <> nil) and (wtComboBox in TGtk3Widget(Data).WidgetType) and
    (event^.type_ <> GDK_MOTION_NOTIFY) then
  begin
    if (Widget = TGtk3ComboBox(Data).GetPopupWidget) then
    DebugLn('***** TGtk3Widget.WidgetEvent(MENU triggered ',dbgsName(TGtk3Widget(Data).LCLObject),
      ' ',Gtk3EventToStr(event^.type_))
    else
    if (Widget = TGtk3ComboBox(Data).GetButtonWidget) then
    DebugLn('***** TGtk3Widget.WidgetEvent(BUTTON triggered ',dbgsName(TGtk3Widget(Data).LCLObject),
      ' ',Gtk3EventToStr(event^.type_))
    else
    if (Widget = PGtkWidget(TGtk3ComboBox(Data).GetCellView)) then
    DebugLn('***** TGtk3Widget.WidgetEvent(CELLVIEW triggered ',dbgsName(TGtk3Widget(Data).LCLObject),
      ' ',Gtk3EventToStr(event^.type_))
    else
    if (Widget = TGtk3ComboBox(Data).Widget) then
      DebugLn('***** TGtk3Widget.WidgetEvent(EVENTBOX triggered ',dbgsName(TGtk3Widget(Data).LCLObject),
        ' ',Gtk3EventToStr(event^.type_));
  end;
  {$ENDIF}
  {$IFDEF GTK3DEBUGCORE}
  // if event^.type_ = GDK_EXPOSE then
  if event^.type_ <> GDK_MOTION_NOTIFY then
  begin
    if TGtk3Widget(Data).LCLObject is TCustomForm then
    begin
      writeln('TGtk3Widget.WidgetEvent triggered ',dbgsName(TGtk3Widget(Data).LCLObject),
        ' ',Gtk3EventToStr(event^.type_),' ',GetTickCount64);
    end;
  end;
  {$ENDIF}
  Result := gtk_false;
  if Assigned(Application) and Application.Terminated then
      Exit;
  if IsBlockedByModal then
    case event^.type_ of
      GDK_BUTTON_PRESS, GDK_2BUTTON_PRESS, GDK_3BUTTON_PRESS,
      GDK_BUTTON_RELEASE, GDK_SCROLL:
        Exit(gtk_true);
    end;
  case event^.type_ of
  GDK_DELETE:
    begin
      //DebugLn('****** GDK_DELETE FOR ',dbgsName(TGtk3Widget(Data).LCLObject),' main_level=',dbgs(gtk_main_level));
      if wtWindow in TGtk3Widget(Data).WidgetType then
      begin
        // check against wrong gtk3 behaviour about modal windows.
        if Assigned(TGtk3Window(Data).LCLObject) then
        begin
          AForm := TCustomForm(TGtk3Window(Data).LCLObject);
          if (Application.ModalLevel > 0) then
          begin
            if gtk_application_get_active_window(Gtk3WidgetSet.Gtk3Application) <> PGtkWindow(TGtk3Window(Data).Widget) then
              AForm := nil;
          end;
        end else
          AForm := nil;
        if (AForm <> nil) then
          TGtk3Window(Data).CloseQuery;
        // let lcl destroy widget
        Result := True;
      end;
    end;
  GDK_DESTROY:
    begin
     // DebugLn('****** GDK_DESTROY FOR ' + dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_EXPOSE:
    begin
      {$IFDEF GTK3DEBUGCORE}
      DebugLn('****** GDK_EXPOSE FOR ' + dbgsName(TGtk3Widget(Data).LCLObject));
      {$ENDIF}
      // Gtk3DrawWidget is attached to 'draw' signal, Expose event doesn't trigger
      // under gtk3.
       // we use 'draw' signal Gtk3DrawEvent()
      // Result := TGtk3Widget(Data).GtkEventPaint(Widget, Event);
    end;
  GDK_MOTION_NOTIFY:
    begin
      if wtWindow in TGtk3Widget(Data).WidgetType then
      begin
        if Widget = TGtk3Widget(Data).Widget then
          exit;
      end;
      ABlockTreeViewHover := (TObject(Data) is TGtk3ListView) and TGtk3ListView(Data).IsTreeView and
        (Widget = TGtk3Widget(Data).GetContainerWidget) and
        (Event^.motion.state * [GDK_BUTTON1_MASK, GDK_BUTTON2_MASK, GDK_BUTTON3_MASK,
          GDK_BUTTON4_MASK, GDK_BUTTON5_MASK] = []) and
        (Event^.motion.window <> PGtkTreeView(Widget)^.get_bin_window);
      Result := TGtk3Widget(Data).GtkEventMouseMove(Widget, Event);
      if ABlockTreeViewHover then
        Result := True;
    end;
  GDK_BUTTON_PRESS:
    begin
      // After a popup was closed GDK may still deliver the next press to the
      // toplevel although the event window belongs to a child control. Give
      // the message to the real target; otherwise this click is lost. (#42799)
      if Gtk3WidgetSet.IsWayland and (wtWindow in TGtk3Widget(Data).WidgetType) then
      begin
        AEventWidget := gtk_get_event_widget(event);
        if Assigned(AEventWidget) then
        begin
          ATargetWidget := TGtk3Widget(Gtk3WidgetFromGtkWidget(AEventWidget));
          if (ATargetWidget <> nil) and (ATargetWidget <> TGtk3Widget(Data)) and
             Assigned(ATargetWidget.LCLObject) and (ATargetWidget.LCLObject is TControl) then
          begin
            Result := ATargetWidget.GtkEventMouse(AEventWidget, event);
            Exit(gtk_true);
          end;
        end;
      end;
      // On Wayland a GTK_WINDOW_POPUP gets no keyboard focus and outside clicks may
      // go to the window below, so neither compositor nor GTK deactivates it.
      // Deactivate for any press outside; inside presses go to popup controls.
      if Gtk3WidgetSet.IsWayland and (Gtk3WidgetSet.MsgActivationLevel = 0) then
      begin
        APopupForm := Gtk3ActivePopupForm(PGtkWindow(TGtk3Widget(Data).Widget));
        if Assigned(APopupForm) then
        begin
          AEventWidget := gtk_get_event_widget(event);
          if Assigned(AEventWidget) then
          begin
            // The press is redirected to the popup window by the grab, but
            // its LCL coordinates may belong to the window below, so compare
            // the pointer position with the popup rectangle on the screen.
            AInsidePopup := False;
            APopupWindow := gtk_widget_get_window(TGtk3Widget(APopupForm.Handle).Widget);
            if Gtk3SafeWindowOrigin(APopupWindow, @AX, @AY) then
              AInsidePopup :=
                (event^.button.x_root >= AX) and
                (event^.button.x_root < AX + PGtkWidget(TGtk3Widget(APopupForm.Handle).Widget)^.get_allocated_width) and
                (event^.button.y_root >= AY) and
                (event^.button.y_root < AY + PGtkWidget(TGtk3Widget(APopupForm.Handle).Widget)^.get_allocated_height)
            else
              AInsidePopup :=
                (event^.button.x >= 0) and (event^.button.y >= 0) and
                (event^.button.x < PGtkWidget(TGtk3Widget(APopupForm.Handle).Widget)^.get_allocated_width) and
                (event^.button.y < PGtkWidget(TGtk3Widget(APopupForm.Handle).Widget)^.get_allocated_height);
            if not AInsidePopup then
            begin
              Gtk3DeactivatePopupForm(APopupForm);
              Exit(gtk_true);
            end;
          end;
        end;
      end;

      // issue #42545
      if Gtk3WidgetSet.IsWayland and (wtWindow in TGtk3Widget(Data).WidgetType) and
        not (wtHintWindow in TGtk3Widget(Data).WidgetType) and
        (TGtk3Widget(Data).LCLObject is TCustomForm) and
        Gtk3IsGtkWindow(TGtk3Widget(Data).Widget) and
        (PGtkWindow(TGtk3Widget(Data).Widget)^.get_window_type = GTK_WINDOW_POPUP) and
        PGtkWindow(TGtk3Widget(Data).Widget)^.get_accept_focus and
        (Gtk3WidgetSet.MsgActivationLevel = 0) then
      begin
        AEventWidget := gtk_get_event_widget(event);
        AForm := TCustomForm(TGtk3Widget(Data).LCLObject);
        if Assigned(AEventWidget) and
          (AEventWidget^.get_toplevel <> TGtk3Widget(Data).Widget) and
          not (fsModal in AForm.FormState) and
          AForm.Active and AForm.HandleAllocated then
        begin
          ATargetWidget := TGtk3Widget(HwndFromGtkWidget(AEventWidget^.get_toplevel));
          Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel + 1;
          try
            AForm.Perform(CM_DEACTIVATE, 0, 0);
            if AForm.HandleAllocated and AForm.Active then
            begin
              FillChar(AMsgActivate{%H-}, SizeOf(AMsgActivate), 0);
              AMsgActivate.Msg := LM_ACTIVATE;
              AMsgActivate.Active := WA_INACTIVE;
              if Assigned(ATargetWidget) and Assigned(ATargetWidget.LCLObject) then
                AMsgActivate.ActiveWindow := HWND(ATargetWidget.LCLObject.Handle);
              TGtk3Widget(Data).DeliverMessage(AMsgActivate);
            end;
          finally
            Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel - 1;
          end;
          exit(gtk_true);
        end;
      end;

      if Gtk3IsButtonEventFromOtherWindow(TGtk3Widget(Data), Widget, Event) then
        exit;

      // set focus before gtk does that, so we have same behaviour as other ws
      if TGtk3Widget(Data).GetFocusableByMouse and
        not TGtk3Widget(Data).LCLObject.Focused and
        TGtk3Widget(Data).LCLObject.CanFocus then
      begin
        //FIXME: combobox updates popup-shown property too late
        // so we dont know yet if its dropped down or not
        if (wtComboBox in TGtk3Widget(Data).WidgetType) then
        begin
          TGtk3ComboBox(Data).DumpPrivateStructValues('GDK_BUTTON_PRESS btn='+IntToStr(Event^.button.button));
        end;
        AFocusedWidget := TGtk3Widget(Data).Widget^.get_toplevel;
        if Gtk3WidgetSet.IsWayland or
          (Gtk3IsGtkWindow(AFocusedWidget) and PGtkWindow(AFocusedWidget)^.is_active) then
        begin
          if (wtWindow in TGtk3Widget(Data).WidgetType) then
            TGtk3Widget(Data).Activate
          else
            LCLIntf.SetFocus(HWND(TGtk3Widget(Data)));
        end;
      end;

      if TGtk3Widget(Data).LCLObject is TButtonControl then
      begin
        if csDesigning in TGtk3Widget(Data).LCLObject.ComponentState then
        begin
          TGtk3Widget(Data).GtkEventMouse(Widget, Event);
          Result := gtk_true;
        end;
        exit;
      end;

      Result:=TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_2BUTTON_PRESS:
    begin
      if Gtk3IsButtonEventFromOtherWindow(TGtk3Widget(Data), Widget, Event) then
        exit;

      // set focus before gtk does that, so we have same behaviour as other ws
      if TGtk3Widget(Data).GetFocusableByMouse and
        not TGtk3Widget(Data).LCLObject.Focused and
        TGtk3Widget(Data).LCLObject.CanFocus then
          LCLIntf.SetFocus(HWND(TGtk3Widget(Data)));

      if TGtk3Widget(Data).LCLObject is TButtonControl then exit;
      Result := TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_3BUTTON_PRESS:
    begin
      if Gtk3IsButtonEventFromOtherWindow(TGtk3Widget(Data), Widget, Event) then
        exit;

      // set focus before gtk does that, so we have same behaviour as other ws
      if TGtk3Widget(Data).GetFocusableByMouse and
        not TGtk3Widget(Data).LCLObject.Focused and
        TGtk3Widget(Data).LCLObject.CanFocus then
          LCLIntf.SetFocus(HWND(TGtk3Widget(Data)));

      if TGtk3Widget(Data).LCLObject is TButtonControl then exit;


      Result := TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_BUTTON_RELEASE:
    begin
      {if not ((csClickEvents in TGtk3Widget(Data).LCLObject.ControlStyle) and
         (csClicked in TGtk3Widget(Data).LCLObject.ControlState)) then }

      if Gtk3IsButtonEventFromOtherWindow(TGtk3Widget(Data), Widget, Event) then
        exit;

      if TGtk3Widget(Data).LCLObject is TButtonControl then exit;

      Result := TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_KEY_PRESS:
    begin
      // On Wayland the drop-down popup does not get the keyboard focus, so
      // ESC reaches the window below. Close the popup from here instead. (#42799)
      if Gtk3WidgetSet.IsWayland and (Event^.key.keyval = GDK_KEY_Escape) and
        (Gtk3WidgetSet.MsgActivationLevel = 0) then
      begin
        APopupForm := Gtk3ActivePopupForm(PGtkWindow(TGtk3Widget(Data).Widget));
        if Assigned(APopupForm) then
        begin
          // The opener took the pointer grab on mouse down and never got the
          // button release (it went to the popup). Release it here: the popup
          // closes itself, so Gtk3DeactivatePopupForm is not reached.
          SetCaptureControl(nil);
          if APopupForm.HandleAllocated and
             (TGtk3Widget(APopupForm.Handle) is TGtk3Window) and
             Gtk3IsGtkWindow(TGtk3Widget(APopupForm.Handle).Widget) then
            Gtk3WaylandReleasePopupGrab(PGtkWindow(TGtk3Widget(APopupForm.Handle).Widget));
          // Deliver the key to the popup's focused control: the popup handles
          // ESC itself (calendar/time grids), so the window is closed through
          // its normal code path, not only hidden from here.
          if Assigned(APopupForm.ActiveControl) then
            APopupForm.ActiveControl.Perform(LM_KEYDOWN, VK_ESCAPE, 0);
          if APopupForm.Visible then
            Gtk3DeactivatePopupForm(APopupForm);
          Exit(gtk_true);
        end;
      end;
      if (wtSpinEdit in TGtk3Widget(Data).WidgetType) and
         Gtk3IsArrowKey(Event^.key.keyval) then
        Exit(gtk_false);
      if (wtComboBox in TGtk3Widget(Data).WidgetType) and
         (TGtk3Widget(Data) is TGtk3ComboBox) and
         Gtk3IsComboBox(TGtk3Widget(Data).Widget) and
         not PGtkComboBox(TGtk3Widget(Data).Widget)^.has_entry and
         not Widget^.has_focus then
      begin
        AHandled := TGtk3Widget(Data).GtkEventKey(Widget, Event, True);
        if (Event^.key.keyval = GDK_KEY_Return) or
           (Event^.key.keyval = GDK_KEY_KP_Enter) or
           (Event^.key.keyval = GDK_KEY_ISO_Enter) then
          Result := True
        else
        if AHandled and
          ((Event^.key.keyval = GDK_KEY_Tab) or (Event^.key.keyval = GDK_KEY_ISO_Left_Tab)) then
          Result := True;
        exit;
      end;
      if Widget^.has_focus then
        Result := TGtk3Widget(Data).GtkEventKey(Widget, Event, True)
      else if Widget^.is_toplevel then
      begin
        AFocusedWidget := PGtkWindow(Widget)^.get_focus;
        AFocusedLCL := nil;
        if Assigned(AFocusedWidget) and (AFocusedWidget <> Widget) then
        begin
          AFocusedLCL := TGtk3Widget(HwndFromGtkWidget(AFocusedWidget));
          if Assigned(AFocusedLCL) and (AFocusedLCL = TGtk3Widget(Data)) then
          begin
            //for composite widgets eg wtSpinEdit, focused child has lclwidget = parent,
            //not the window. Keep AFocusedLCL set to prevent duplicate key dispatch.
            if not (wtSpinEdit in AFocusedLCL.WidgetType) then
              AFocusedLCL := nil;
          end;
        end;
        // Only fire from window level when no focused LCL child exists.
        if not Assigned(AFocusedLCL) then
          Result := TGtk3Widget(Data).GtkEventKey(Widget, Event, True);
      end;
    end;
  GDK_KEY_RELEASE:
    begin
      if (wtComboBox in TGtk3Widget(Data).WidgetType) and
         (TGtk3Widget(Data) is TGtk3ComboBox) and
         Gtk3IsComboBox(TGtk3Widget(Data).Widget) and
         not PGtkComboBox(TGtk3Widget(Data).Widget)^.has_entry and
         not Widget^.has_focus then
      begin
        TGtk3Widget(Data).GtkEventKey(Widget, Event, False);
        if (Event^.key.keyval = GDK_KEY_Return) or
           (Event^.key.keyval = GDK_KEY_KP_Enter) or
           (Event^.key.keyval = GDK_KEY_ISO_Enter) then
          Result := True;
        exit;
      end;
      if Widget^.has_focus then
      begin
        Result := TGtk3Widget(Data).GtkEventKey(Widget, Event, False);
        if not Result and (Event^.key.keyval = GDK_KEY_space) and
           (TGtk3Widget(Data).LCLObject is TButtonControl) then
        begin
          LCLSendClickedMsg(TGtk3Widget(Data).LCLObject);
          Result := True;
        end;
      end
      else if Widget^.is_toplevel then
      begin
        AFocusedWidget := PGtkWindow(Widget)^.get_focus;
        AFocusedLCL := nil;
        if Assigned(AFocusedWidget) and (AFocusedWidget <> Widget) then
        begin
          AFocusedLCL := TGtk3Widget(HwndFromGtkWidget(AFocusedWidget));
          if Assigned(AFocusedLCL) and (AFocusedLCL = TGtk3Widget(Data)) then
          begin
            if not (wtSpinEdit in AFocusedLCL.WidgetType) then
              AFocusedLCL := nil;
          end;
        end;
        if not Assigned(AFocusedLCL) then
          Result := TGtk3Widget(Data).GtkEventKey(Widget, Event, False);
      end;
    end;
  GDK_ENTER_NOTIFY:
    begin
      if Assigned(TGtk3Widget(Data).LCLObject) and
        (csDesigning in TGtk3Widget(Data).LCLObject.ComponentState) then
        Result := gtk_true;
    end;
  GDK_LEAVE_NOTIFY:
    begin
    end;
  GDK_FOCUS_CHANGE:
    begin
      if (Event^.focus_change.in_ <> 0) and (wtWindow in TGtk3Widget(Data).WidgetType) and
        (Widget = TGtk3Widget(Data).Widget) and Gtk3IsGtkWindow(Widget) and
        Assigned(Application) and (Application.ModalLevel > 0) then
        Gtk3UpdateNonModalOverModal(Application.ModalLevel, Widget);
      if wtComboBox in TGtk3Widget(Data).WidgetType then
      begin
        TGtk3ComboBox(Data).DumpPrivateStructValues('GDK_FOCUS_CHANGE='+IntToStr(Event^.focus_change.in_));
        //FIXME: combobox updates popup-shown property too late
        // so we dont know yet if its dropped down or not
        if TGtk3ComboBox(Data).DroppedDown then
          exit;
      end;
      if Assigned(TGtk3Widget(Data).LCLObject) and
         not (csNoFocus in TWinControl(TGtk3Widget(Data).LCLObject).ControlStyle) then
        TGtk3Widget(Data).GtkEventFocus(Widget, Event);
    end;
  GDK_CONFIGURE:
    begin
      //DebugLn('****** GDK_CONFIGURE FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_MAP:
    begin
      //DebugLn('****** GDK_MAP FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_UNMAP:
    begin
       // DebugLn('****** GDK_UNMAP FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_PROPERTY_NOTIFY:
    begin
      // DebugLn('****** GDK_PROPERTY_NOTIFY FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_CLIENT_EVENT:
    begin
      // DebugLn('****** GDK_CLIENT_EVENT FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_VISIBILITY_NOTIFY:
    begin
      // Result := TGtk3Widget(Data).GtkEventShowHide(Widget, Event);
      // DebugLn('****** GDK_VISIBILITY_NOTIFY FOR ' + dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_SCROLL:
    begin
      // DebugLn('****** GDK_SCROLL ' + dbgsName(TGtk3Widget(Data).LCLObject));
      // Result := TGtk3Widget(Data).GtkEventMouseWheel(Widget, Event);
    end;
  GDK_WINDOW_STATE:
    begin
      // DebugLn('****** GDK_WINDOW_STATE FOR ' + dbgsName(TGtk3Widget(Data).LCLObject));
      // this doesn't work as expected ... must use GDK_CONFIGURE to get active status ?!?
    end;
  GDK_GRAB_BROKEN:  //could be broken eg. because of popupmenu
    begin
      {$IFDEF GTK3DEBUGCORE}
      DebugLn('****** GDK_GRAB_BROKEN (no problem if popupmenu or hint is activated) ' + dbgsName(TGtk3Widget(Data).LCLObject));
      {$ENDIF}
    end;
  otherwise
    DebugLn('****** GDK unhandled event type ' + dbgsName(TGtk3Widget(Data).LCLObject));
   // DebugLn(event^.type_);
  end;
end;

class function TGtk3Widget.DrawWidget(AWidget: PGtkWidget; AContext: Pcairo_t; Data: gpointer): gboolean; cdecl;
var
  ARect: TGdkRectangle;
begin
  Result := False;
  if Data <> nil then
  begin
    gdk_cairo_get_clip_rectangle(AContext, @ARect);
    Result := TGtk3Widget(Data).GtkEventPaint(AWidget, AContext);
  end;
end;

class procedure TGtk3Widget.MapWidget(AWidget: PGtkWidget; Data: gPointer); cdecl;
var
  Allocation: TGtkAllocation;
  ARect: TRect;
  AWindow: PGdkWindow;
  xx,yy,w,h: Gint;
begin
  AWidget^.get_allocation(@Allocation);
  {$IFDEF GTK3DEBUGCORE}
  DebugLn('**** Gtk3MapWidget ....',dbgsName(TGtk3Widget(Data).LCLObject));
  with Allocation do
    DebugLn(' Allocation ',Format('x %d y %d w %d h %d',[x,y,width,height]));
  {$ENDIF}
  TGtk3Widget(Data).WidgetMapped := True;
  ARect := TGtk3Widget(Data).LCLObject.BoundsRect;
  {$IFDEF GTK3DEBUGCORE}
  with ARect do
    DebugLn(' Rect ',Format('x %d y %d w %d h %d',[Left,Top,Right - Left, Bottom - Top]));
  {$ENDIF}

  AWindow := AWidget^.get_window;
  // at least TPanel needs this
  if Gtk3IsGdkWindow(AWindow) and (g_object_get_data(AWindow,'lclwidget') = nil) then
    g_object_set_data(AWindow,'lclwidget', TGtk3Widget(Data));
  if (AWindow <> nil) and AWidget^.get_has_window then
    gdk_window_set_events(AWindow, GDK_DEFAULT_EVENTS_MASK);
end;

class procedure TGtk3Widget.UnMapWidget(AWidget: PGtkWidget; Data: gPointer); cdecl;
begin
  TGtk3Widget(Data).WidgetMapped := False;
  if (Gtk3WidgetSet.FLCLCaptureWidget <> nil) and
     (AWidget = Gtk3WidgetSet.FLCLCaptureWidget) then
    Gtk3WidgetSet.ReleaseCapture;
end;

procedure Gtk3DbgWidget(AWidget: PGtkWidget); cdecl;
var
  W: TGtk3Widget;
  S: string;
begin
  if AWidget = nil then
  begin
    DebugLn('Gtk3DbgWidget: AWidget=nil');
    exit;
  end;
  S := 'Gtk3DbgWidget ' + dbgs(Pointer(AWidget)) + ' gtk=' + Get3WidgetClassName(AWidget);
  W := TGtk3Widget(HwndFromGtkWidget(AWidget));
  if W = nil then
    DebugLn(S + ' lcl=<no TGtk3Widget>')
  else
  if W.LCLObject = nil then
    DebugLn(S + ' wrap=' + W.ClassName + ' lcl=<TGtk3Widget without LCLObject>')
  else
  begin
    S := S + ' wrap=' + W.ClassName + ' lcl=' + dbgsName(W.LCLObject) +
      ' bounds=' + dbgs(W.LCLObject.BoundsRect);
    if Assigned(W.LCLObject.Parent) then
      S := S + ' parent=' + dbgsName(W.LCLObject.Parent);
    DebugLn(S);
  end;
end;

function SubtractScroll(AWidget: PGtkWidget; APosition: TPoint): TPoint;
begin
  Result := APosition;
  if Gtk3IsScrolledWindow(AWidget) then
  begin
    with gtk_scrolled_window_get_hadjustment(PGtkScrolledWindow(AWidget))^ do
      dec(Result.x, Trunc(value - lower));
    with gtk_scrolled_window_get_vadjustment(PGtkScrolledWindow(AWidget))^ do
      dec(Result.y, Trunc(value - lower));
  end;
end;

class function TGtk3Widget.ScrollEvent(AWidget: PGtkWidget; AEvent: PGdkEvent; AData: GPointer): GBoolean; cdecl;
var
  AWinControl: TWinControl;
  AState: Cardinal;
  ShiftState: TShiftState;
  MappedXY: TPoint;
  MessE : TLMMouseEvent;
  aDir: TGdkScrollDirection;
  IsStop: Boolean;
  Steps: Integer;
  W: TGtk3Widget;
begin
  Result := False;
  if AWidget=nil then ;

  AWinControl := TGtk3Widget(AData).LCLObject;

  if AEvent^.scroll.send_event = NO_PROPAGATION_TO_PARENT then
    exit;

  MappedXY := Point(Round(AEvent^.Scroll.X),Round(AEvent^.scroll.Y));
  AState := GtkModifierStateToShiftState(AEvent^.scroll.state, False);
  ShiftState := [];
  if AState and MK_SHIFT <> 0 then
    ShiftState := ShiftState + [ssShift];
  if AState and MK_CONTROL <> 0 then
    ShiftState := ShiftState + [ssCtrl];
  if AState and MK_ALT <> 0 then
    ShiftState := ShiftState + [ssAlt];

  //writeln('TGtk3Widget.ScrollEvent ',AEvent^.scroll.direction,' ',MappedXY.X,' ',MappedXY.Y,' ',FloatToStr(AEvent^.scroll.delta_x),' ',FloatToStr(AEvent^.scroll.delta_y));
  TGtk3Widget(AData).OffsetMousePos(AEvent^.scroll.x_root, AEvent^.scroll.y_root, @MappedXY);

  FillChar(MessE{%H-},SizeOf(MessE),0);
  MessE.Msg := LM_MOUSEWHEEL;
  // Note: negative is treated by the LCL as WheelDown
  case AEvent^.scroll.direction of
    GDK_SCROLL_UP: MessE.WheelDelta := 120;
    GDK_SCROLL_DOWN: MessE.WheelDelta := -120;
    GDK_SCROLL_LEFT:
      begin
        MessE.Msg := LM_MOUSEHWHEEL;
        MessE.WheelDelta := -120;
      end;
    GDK_SCROLL_RIGHT:
      begin
        MessE.Msg := LM_MOUSEHWHEEL;
        MessE.WheelDelta := 120;
      end;
    GDK_SCROLL_SMOOTH:
      begin
        //touchpads send many small deltas, 1.0 is one wheel notch.
        //accumulate and send one LM_MOUSEWHEEL per whole notch. issue #42676
        W := TGtk3Widget(AData);
        IsStop := gdk_event_is_scroll_stop_event(AEvent);
        if IsStop then
        begin
          W.FSmoothScrollX := 0;
          W.FSmoothScrollY := 0;
        end;
        Result := not W.FSmoothScrollNative;
        if IsStop or ((AEvent^.scroll.delta_x = 0) and (AEvent^.scroll.delta_y = 0)) then
          exit;
        W.FSmoothScrollX := W.FSmoothScrollX + AEvent^.scroll.delta_x;
        W.FSmoothScrollY := W.FSmoothScrollY + AEvent^.scroll.delta_y;
        Steps := Trunc(W.FSmoothScrollY);
        if Steps <> 0 then
        begin
          W.FSmoothScrollY := W.FSmoothScrollY - Steps;
          MessE.WheelDelta := -120 * Steps;
        end else
        begin
          Steps := Trunc(W.FSmoothScrollX);
          if Steps = 0 then
            exit;
          W.FSmoothScrollX := W.FSmoothScrollX - Steps;
          MessE.Msg := LM_MOUSEHWHEEL;
          MessE.WheelDelta := 120 * Steps;
        end;
      end;
  else
    DebugLn('WARNING: ',dbgsName(aWinControl),' unhandled scrollDirection event ',dbgs(Ord(AEvent^.scroll.direction)));
    exit;
  end;
  //writeln('TGtk3Widget.ScrollEvent scroll.direction=',AEvent^.scroll.direction,' MappedXY=',MappedXY.X,',',MappedXY.Y,' delta_x=',FloatToStr(AEvent^.scroll.delta_x),' delta_y=',FloatToStr(AEvent^.scroll.delta_y),' WheelDelta=',MessE.WheelDelta);
  MessE.X := SmallInt(MappedXY.X);
  MessE.Y := SmallInt(MappedXY.Y);
  MessE.State := ShiftState;
  MessE.UserData := AWinControl;
  MessE.Button := 0;

  NotifyApplicationUserInput(AWinControl, PLMessage(@MessE)^);
  Result := TGtk3Widget(AData).DeliverMessage(MessE) <> 0;
  if AEvent^.scroll.direction = GDK_SCROLL_SMOOTH then
    TGtk3Widget(AData).FSmoothScrollNative := not Result;
  AEvent^.scroll.send_event := NO_PROPAGATION_TO_PARENT;

  //DebugLn('Gtk3ScrollEvent for ', dbgsName(TGtk3Widget(AData).LCLObject),' Result ',dbgs(Result));
end;

class procedure TGtk3Widget.SizeAllocate(AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl;
var
  Msg: TLMSize;
  NewSize: TSize;
  ACtl: TGtk3Widget;
  AState: TGdkWindowState;
  Alloc: TGtkAllocation;
  LastW, LastH: PtrInt;
begin
  if AWidget=nil then ;

  ACtl := TGtk3Widget(Data);

  //do not send sizes to lcl if widget is unmapped
  if not AWidget^.get_mapped then Exit;

  // A shaped widget is first mapped at 1x1 and only gets its real size later,
  // so re-apply the window shape once the gdk window has actually been resized
  // (the default size-allocate handler runs before this one). Only widgets with
  // their own window can be shaped.
  if Assigned(ACtl.FShape) and AWidget^.get_has_window and
     ((AGdkRect^.width <> ACtl.FSzAllocPrevW) or
      (AGdkRect^.height <> ACtl.FSzAllocPrevH)) then
    ACtl.UpdateShape;

  if Assigned(ACtl.LCLObject) then
  begin
    LastW := ACtl.FSzAllocPrevW;
    LastH := ACtl.FSzAllocPrevH;

    if (AGdkRect^.width = LastW) and (AGdkRect^.height = LastH) and (LastW <> 0) and
       ((Word(AGdkRect^.width) <> Word(ACtl.LCLObject.Width)) or
        (Word(AGdkRect^.height) <> Word(ACtl.LCLObject.Height))) and
       ((wtNotebook in ACtl.WidgetType) or
        (AGdkRect^.width < GTKMINIMUMSIZE) or (AGdkRect^.height < GTKMINIMUMSIZE)) then
      exit;
  end;

  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(ACtl.LCLObject) then
  begin
    with ACtl.LCLObject do
      writeln(Format('TGtk3Widget.SizeAllocate %s Gdk x %d y %d w %d h %d  LCL l %d t %d w %d h %d applied w %d h %d cliRect %s',[dbgsName(ACtl.LCLObject), AGdkRect^.x, AGdkRect^.y, AGdkRect^.width, AGdkRect^.height, Left, Top, Width, Height, ACtl.LCLWidth, ACtl.LCLHeight, dbgs(ACtl.LCLObject.ClientRect)]));
  end;
  {$ENDIF}
  // return size w/o frame
  NewSize.cx := AGdkRect^.width;
  NewSize.cy := AGdkRect^.height;


  if not Assigned(ACtl.LCLObject) then exit;

  if Assigned(ACtl.LCLObject.Constraints) then
    with ACtl.LCLObject.Constraints do
    begin
      if (MaxWidth > 0)  and (NewSize.cx > MaxWidth)  then NewSize.cx := MaxWidth;
      if (MaxHeight > 0) and (NewSize.cy > MaxHeight) then NewSize.cy := MaxHeight;
      if (MinWidth > 0)  and (NewSize.cx < MinWidth)  then NewSize.cx := MinWidth;
      if (MinHeight > 0) and (NewSize.cy < MinHeight) then NewSize.cy := MinHeight;
    end;

  // do not loop with LCL  !
  if not (csDesigning in ACtl.LCLObject.ComponentState) then
  begin
    if ACtl.InUpdate then
      exit;
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SIZE;
  Msg.SizeType := SIZE_RESTORED;

  if ACtl is TGtk3Window then
  begin
    AState := TGtk3Window(ACtl).getWindowState;
    if GDK_WINDOW_STATE_ICONIFIED in AState  then
      Msg.SizeType := SIZE_MINIMIZED
    else
    if GDK_WINDOW_STATE_MAXIMIZED in AState  then
      Msg.SizeType := SIZE_MAXIMIZED
    else
    if GDK_WINDOW_STATE_FULLSCREEN in AState  then
      Msg.SizeType := SIZE_FULLSCREEN;

  end;

  Msg.SizeType := Msg.SizeType or Size_SourceIsInterface;

  if ACtl.WidgetType*[wtScrollBar, wtHintWindow]<>[] then
  begin
    Msg.Width := ACtl.LCLObject.Width;//Word(NewSize.cx);
    Msg.Height := ACtl.LCLObject.Height;//Word(NewSize.cy);
  end else
  if {ACtl is TGtk3Window} ACtl.WidgetType*[wtWindow,wtDialog,
     {wtScrollingWinControl,}wtScrollingWin,wtNotebook,wtContainer,
     {wtLayout: TGtk3CustomControl has wtLayout in FWidgetType and still reaches
      this handler via inherited ConnectSizeAllocateSignal. The size guard below
      prevents DeliverMessage->AlignControls->queue_resize in retry passes.
      TGtk3Panel and TGtk3Page no longer use this handler (they override
      ConnectSizeAllocateSignal without calling inherited).}
     wtLayout]<>[] then
  begin
    Msg.Width := Word(NewSize.cx);
    Msg.Height := Word(NewSize.cy);

    {Guard against layout loops.}
    if (ACtl.WidgetType * [wtWindow, wtDialog] = []) and
       (Msg.Width = Word(ACtl.LCLObject.Width)) and
       (Msg.Height = Word(ACtl.LCLObject.Height)) then
      exit;
  end else
  begin
    {For plain widgets (TButton, TLabel, etc.) GTK3 fires size-allocate on
     every layout pass even when nothing changed — like draw, not like WM_SIZE.
     Skip LM_SIZE delivery when the GTK allocation matches the LCL stored size
     to prevent spurious WMSize(WChg=False,HChg=False) on every focus change.}
    if (Word(NewSize.cx) = Word(ACtl.LCLObject.Width)) and
       (Word(NewSize.cy) = Word(ACtl.LCLObject.Height)) then
      exit;
    if (csDesigning in ACtl.LCLObject.ComponentState) and ACtl.LCLObject.AutoSize then
    begin
      Msg.Width := Word(NewSize.cx);
      Msg.Height := Word(NewSize.cy);
    end else
    begin
      Msg.Width := ACtl.LCLObject.Width;
      Msg.Height := ACtl.LCLObject.Height;
    end;
  end;

  ACtl.FSzAllocPrevW := AGdkRect^.width;
  ACtl.FSzAllocPrevH := AGdkRect^.height;

  {$IFDEF GTK3USEDEFERREDRESIZING}
  if Assigned(ACtl.LCLObject) then
  begin
    Gtk3StorePendingOuterSize(ACtl.LCLObject, Msg.Width, Msg.Height);
    Gtk3SaveSizeNotification(ACtl.LCLObject);
  end;
  {$ELSE}
  ACtl.DeliverMessage(Msg);
  {$ENDIF}

end;

class procedure TGtk3Widget.WidgetHide({%H-}AWidget: PGtkWidget; AData: gpointer); cdecl;
var
  Msg: TLMShowWindow;
  Gtk3Widget: TGtk3Widget;
begin
  Gtk3Widget := TGtk3Widget(AData);

  if (wtWindow in Gtk3Widget.WidgetType) and Gtk3WidgetSet.IsWayland and
     Gtk3IsGtkWindow(AWidget) and
     (PGtkWindow(AWidget)^.get_window_type = GTK_WINDOW_POPUP) and
     PGtkWindow(AWidget)^.get_accept_focus then
  begin
    gtk_grab_remove(AWidget);
  end;

  {do not pass message to LCL if LCL setted up control visibility}
  if Gtk3Widget.inUpdate then
    exit;
  // DebugLn('SEND LM_HIDE FOR ',dbgsName(Gtk3Widget.LCLObject));
  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SHOWWINDOW;
  Msg.Show := False;

  Gtk3Widget.DeliverMessage(Msg);
end;

class procedure TGtk3Widget.WidgetShow({%H-}AWidget: PGtkWidget; AData: gpointer); cdecl;
var
  Msg: TLMShowWindow;
  Gtk3Widget: TGtk3Widget;
begin
  Gtk3Widget := TGtk3Widget(AData);
  {do not pass message to LCL if LCL setted up control visibility}
  if Gtk3Widget.inUpdate then
    exit;
  // DebugLn('SEND LM_SHOW FOR ',dbgsName(Gtk3Widget.LCLObject));
  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SHOWWINDOW;
  Msg.Show := True;

  Gtk3Widget.DeliverMessage(Msg);
end;

{ TGtk3SplitterSide }

function TGtk3SplitterSide.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  Result:=TGtkScrolledWindow.new(nil, nil);
  PGtkScrolledWindow(Result)^.set_policy(GTK_POLICY_NEVER, GTK_POLICY_NEVER);
end;

{ TGtk3Paned }

function TGtk3Paned.CreateWidget(const Params: TCreateParams): PGtkWidget;
const
  ornt:array[TPairSplitterType] of TGtkOrientation=(
    GTK_ORIENTATION_HORIZONTAL,
    GTK_ORIENTATION_VERTICAL
    );
begin
  Result:=TGtkPaned.new(ornt[TPairSplitter(Self.LCLObject).SplitterType]);
end;

{ TGtk3Widget }

function TGtk3Widget.GtkEventMouseMove(Sender: PGtkWidget; Event: PGdkEvent
  ): Boolean; cdecl;
var
  Msg: TLMMouseMove;
  MousePos: TPoint;
  ADisplay: PGdkDisplay;
  ASeat: PGdkSeat;
  ADevice: PGdkDevice;
  X, Y, WX, WY: gint;
  AMask: TGdkModifierType;
  AParentWidget: PGtkWidget;
  AParentGtk: TGtk3Widget;
  AEvent: TGdkEvent;
  P: TPoint;
  {$IFDEF GTK3DEBUGEVENTS}
  R: TRect;
  {$ENDIF}
begin
  Result := False;
  if Assigned(LCLObject) and (LCLObject is TControl) and
     Gtk3FormBlockedByModal(GetParentForm(TControl(LCLObject))) then
    Exit(True);

  {$IFDEF GTK3DEBUGEVENTS}
  R := GetClientBounds;
  DebugLn(['GtkEventMouseMove: ',dbgsName(LCLObject),' Send=',dbgs(Event^.motion.send_event),
  ' state=',dbgs(LongInt(event^.motion.state)),
  ' x=',dbgs(Round(event^.motion.x)),
  ' y=',dbgs(Round(event^.motion.y)),
  ' x_root=',dbgs(Round(event^.motion.x_root)),
  ' y_root=',dbgs(Round(event^.motion.y_root)),
  ' STOP PROCESSING ? ',dbgs(Event^.motion.send_event = NO_PROPAGATION_TO_PARENT),
  ' GtkBounds ',dbgs(R),' LCLBounds ',dbgs(LCLObject.BoundsRect),' W=',dbgs(LCLObject.Width)]
  );
  {$ENDIF}

  if Event^.motion.send_event = NO_PROPAGATION_TO_PARENT then
    exit;

  if CanSendLCLMessage and Assigned(LCLObject) and Assigned(LCLObject.Parent) and
    LCLObject.Parent.HandleAllocated and
    (LCLObject.Perform(LM_NCHITTEST, 0, 0) = HTTRANSPARENT) then
  begin
    AParentGtk := TGtk3Widget(LCLObject.Parent.Handle);
    P := Point(Round(Event^.motion.x), Round(Event^.motion.y));
    OffsetMousePos(Event^.motion.x_root, Event^.motion.y_root, @P);
    P := LCLObject.ClientToParent(P, LCLObject.Parent);
    AEvent := Event^;
    AEvent.motion.x := P.X + AParentGtk.getClientOffset.X;
    AEvent.motion.y := P.Y + AParentGtk.getClientOffset.Y;
    AEvent.motion.is_hint := 0;
    AEvent.motion.window := AParentGtk.GetContainerWidget^.window;
    Result := AParentGtk.GtkEventMouseMove(AParentGtk.Widget, @AEvent);
    Event^.motion.send_event := NO_PROPAGATION_TO_PARENT;
    exit;
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  ADevice := nil;
  {we use GDK_POINTER_MOTION_HINT_MASK, so we cannot trust Event^.motion position
   Also: during LCL drag (gtk_grab_add), GTK redirects events to the grabbed
   widget but event->motion.window/x/y stay relative to the ORIGINAL window
   under the pointer. Detect this mismatch and re-query coords relative to our
   own container window to get correct widget-relative coordinates.
   For windowless widgets (e.g. GtkButton, GtkComboBox), GetContainerWidget^.window
   returns the parent's shared GDK window. Re-query from that parent window, then
   subtract the widget's position within that parent window (via gdk_window_get_user_data
   to find the owning widget) to get correct widget-relative coordinates on both
   X11 and Wayland. 20260316}
  if Gtk3IsGdkWindow(GetContainerWidget^.window) and
     (GetContainerWidget^.window <> Event^.motion.window) then
  begin
    ADisplay := gtk_widget_get_display(Sender);
    ASeat := gdk_display_get_default_seat(ADisplay);
    ADevice := gdk_seat_get_pointer(ASeat);
    gdk_window_get_device_position(GetContainerWidget^.window, ADevice, @X, @Y, @AMask);
    if not GetContainerWidget^.get_has_window then
    begin
      AParentWidget := nil;
      gdk_window_get_user_data(GetContainerWidget^.window, @AParentWidget);
      if Gtk3IsWidget(AParentWidget) then
        GetContainerWidget^.translate_coordinates(AParentWidget, 0, 0, @WX, @WY)
      else
        GetContainerWidget^.translate_coordinates(FWidget^.get_toplevel, 0, 0, @WX, @WY);
      dec(X, WX);
      dec(Y, WY);
    end;
  end else
  if Event^.motion.is_hint = 1 then
  begin
    ADisplay := gtk_widget_get_display(Sender);
    ASeat := gdk_display_get_default_seat(ADisplay);
    ADevice := gdk_seat_get_pointer(ASeat);
    gdk_window_get_device_position(Event^.motion.window, ADevice, @X, @Y, @AMask);
  end else
  begin
    X := Round(Event^.motion.x);
    Y := Round(Event^.motion.y);
    AMask := Event^.motion.state;
  end;

  MousePos.x := X;
  MousePos.y := Y;

  OffsetMousePos(Event^.motion.x_root, Event^.motion.y_root, @MousePos);

  Msg.XPos := SmallInt(MousePos.X);
  Msg.YPos := SmallInt(MousePos.Y);

  Msg.Keys := GdkModifierStateToLCL(aMask, False);

  if FHasLastMove and (FLastMovePos = MousePos) and (FLastMoveKeys = Msg.Keys) then
  begin
    if Widget^.get_parent <> nil then
      Event^.motion.send_event := NO_PROPAGATION_TO_PARENT;
    exit;
  end;
  FHasLastMove := True;
  FLastMovePos := MousePos;
  FLastMoveKeys := Msg.Keys;

  Msg.Msg := LM_MOUSEMOVE;

  NotifyApplicationUserInput(LCLObject, PLMessage(@Msg)^);
  if Widget^.get_parent <> nil then
    Event^.motion.send_event := NO_PROPAGATION_TO_PARENT;
  DeliverMessage(Msg, True);
end;

function TGtk3Widget.GtkEventPaint(Sender: PGtkWidget; AContext: Pcairo_t
  ): Boolean; cdecl;
var
  Msg: TLMPaint;
  EraseMsg: TLMEraseBkgnd;
  AStruct: TPaintStruct;
  AClipRect: TGdkRectangle;
  localClip:TRect;
  P: TPoint;
  AScrolledWin: PGtkScrolledWindow;
  ACaret: TGtk3Caret;
  HScrollPolicy, VScrollPolicy: TGtkPolicyType;
  {$IFDEF GTK3DEBUGDESIGNER}
  dx, dy: double;
  allocation: TGtkAllocation;
  {$ENDIF}
begin
  Result := False;

  if not FHasPaint then
    exit;

  if Self is TGtk3DesignWidget then
  begin
    //writeln('WARNING: DesignWidget should not be called here !');
    exit;
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_PAINT;
  FillChar(AStruct{%H-}, SizeOf(TPaintStruct), 0);
  Msg.PaintStruct := @AStruct;

  with PaintData do
  begin
    PaintWidget := Sender;
    ClipRegion := nil;
    gdk_cairo_get_clip_rectangle(AContext, @AClipRect);

    {$IFDEF GTK3DEBUGEVENTS}
    if (Self is TGtk3ScrollableWin) and not (LCLObject is TCustomForm) then
    begin
      //cairo_get_current_point(AContext, @dx, @dy);
      cairo_user_to_device(AContext, @dx, @dy);
      writeln(Format('PaintEvent: CairoClip %s dx %2.2n dy %2.2n',[dbgs(RectFromGdkRect(AClipRect)), dx, dy]));
    end;
    {$ENDIF}

    localClip:=RectFromGdkRect(AClipRect);
    ClipRect := @localClip;
  end;

  if ClipCoveredByOpaqueChild(Sender, localClip) then
  begin
    Fillchar(FPaintData, SizeOf(FPaintData), 0);
    exit;
  end;

  FCairoContext := AContext;
  Msg.DC := BeginPaint(HWND(Self), AStruct);
  FContext := Msg.DC;

  Msg.PaintStruct^.rcPaint := PaintData.ClipRect^;
  Msg.PaintStruct^.hdc := FContext;

  try
    try
      if wtScrollingWinControl in WidgetType then
      begin
        P := getClientOffset;
        AScrolledWin := TGtk3ScrollingWinControl(Self).GetScrolledWindow;
        AScrolledWin^.get_policy(@HScrollPolicy, @VScrollPolicy);
        if HScrollPolicy < GTK_POLICY_NEVER then
          P.X := P.X + Round(AScrolledWin^.get_hadjustment^.get_value);
        if VScrollPolicy < GTK_POLICY_NEVER then
          P.Y := P.Y + Round(AScrolledWin^.get_vadjustment^.get_value);
        TGtk3DeviceContext(Msg.DC).ScrollbarsOffset := Point(P.X, P.Y);
        cairo_translate(AContext, -P.X, -P.Y);
        if TGtk3DeviceContext(FContext).pcr <> AContext then
          cairo_translate(TGtk3DeviceContext(FContext).pcr, -P.X, -P.Y);
        inc(localClip.Left,   P.X);
        inc(localClip.Top,    P.Y);
        inc(localClip.Right,  P.X);
        inc(localClip.Bottom, P.Y);
        Msg.PaintStruct^.rcPaint := localClip;
      end;
      DoBeforeLCLPaint;
      if LCLObject is TWinControl then
      begin
        FillChar(EraseMsg{%H-}, SizeOf(EraseMsg), 0);
        EraseMsg.Msg := LM_ERASEBKGND;
        EraseMsg.DC := Msg.DC;
        LCLObject.WindowProc(TLMessage(EraseMsg));
      end;
      LCLObject.WindowProc(TLMessage(Msg));
      if HasCaret and not (csDesigning in LCLObject.ComponentState) then
      begin
        ACaret := TGtk3Caret(g_object_get_data(Sender,'gtk3-caret'));
        if ACaret.Visible then
          ACaret.CairoDrawCaret(TGtk3DeviceContext(FContext).pcr);
      end;
      if wtScrollingWinControl in WidgetType then
      begin
        cairo_translate(AContext, P.X, P.Y);
        if TGtk3DeviceContext(FContext).pcr <> AContext then
          cairo_translate(TGtk3DeviceContext(FContext).pcr, P.X, P.Y);
      end;
    finally
      FCairoContext := nil;
      Fillchar(FPaintData, SizeOf(FPaintData), 0);
      FContext := 0;
      EndPaint(HWND(Self), AStruct);
    end;
  except
    Application.HandleException(nil);
  end;
end;

function Gtk3DeferredEntryUnselect(AData: gpointer): gboolean; cdecl;
var
  AWidget: PGtkWidget;
begin
  Result := gtk_false;
  AWidget := PGtkWidget(AData);
  if Gtk3IsWidget(AWidget) and not AWidget^.has_focus and
    Gtk3IsEditable(PGObject(AWidget)) then
    PGtkEditable(AWidget)^.select_region(0, 0);
  g_object_unref(PGObject(AData));
end;

procedure TGtk3Widget.GtkEventFocus(Sender: PGtkWidget; Event: PGdkEvent);
  cdecl;
var
  Msg: TLMessage;
  ACaret: TGtk3Caret;
  LContainer, LWidget: PGtkWidget;
  LWidgetType: TGtk3WidgetTypes;
  LIsCombo: Boolean;
  LClientWindow: PGdkWindow;
begin
  {$IF DEFINED(GTK3DEBUGEVENTS) OR DEFINED(GTK3DEBUGFOCUS)}
  DebugLn('TGtk3Widget.GtkEventFocus ',dbgsName(LCLObject),' FocusIn ',dbgs(Event^.focus_change.in_ <> 0));
  {$ENDIF}
  FillChar(Msg{%H-}, SizeOf(Msg), #0);
  if Event^.focus_change.in_ <> 0 then
  begin
    Msg.Msg := LM_SETFOCUS;
    if (Gtk3WidgetSet.IMContext <> nil) and
       not Gtk3IsEntry(PGObject(Sender)) and
       not Gtk3IsTextView(PGObject(Sender)) then
    begin
      if gtk_widget_get_realized(Sender) then
        LClientWindow := Sender^.get_window
      else
        LClientWindow := nil;
      if LClientWindow <> nil then
      begin
        {$IFDEF GTK3DEBUGKEYPRESS}
        writeln('GtkEventFocus IN ', dbgsName(LCLObject), ' clientWindow=', PtrUInt(LClientWindow), ' toplevelWindow=', PtrUInt(Sender^.get_toplevel^.get_window));
        {$ENDIF}
        gtk_im_context_set_client_window(Gtk3WidgetSet.IMContext, LClientWindow);
        gtk_im_context_focus_in(Gtk3WidgetSet.IMContext);
        Gtk3WidgetSet.IMTarget := Self;
      end;
    end;
  end
  else
  begin
    if Sender^.get_toplevel^.is_toplevel then
    begin
      if not PGtkWindow(Sender^.get_toplevel)^.is_active and
        Sender^.get_mapped and Sender^.get_toplevel^.get_mapped then
        Exit;
      if PGtkWindow(Sender^.get_toplevel)^.get_focus = Sender then
        Exit;
    end;
    Msg.Msg := LM_KILLFOCUS;
    if (Gtk3WidgetSet.IMContext <> nil) and
       not Gtk3IsEntry(PGObject(Sender)) and
       not Gtk3IsTextView(PGObject(Sender)) then
    begin
      gtk_im_context_focus_out(Gtk3WidgetSet.IMContext);
      gtk_im_context_set_client_window(Gtk3WidgetSet.IMContext, nil);
      if Gtk3WidgetSet.IMTarget = Self then
        Gtk3WidgetSet.IMTarget := nil;
    end;
  end;

  if HasCaret then
  begin
    ACaret := TGtk3Caret(g_object_get_data(PGObject(getContainerWidget),'gtk3-caret'));
    ACaret.FocusChanged(Msg.Msg = LM_SETFOCUS);
  end;

  LContainer := GetContainerWidget;
  LWidget := FWidget;
  LWidgetType := WidgetType;
  LIsCombo := Self is TGtk3ComboBox;

  Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel + 1;
  try
    DeliverMessage(Msg);
  finally
    Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel - 1;
  end;

  if Msg.Msg = LM_KILLFOCUS then
  begin
    if ([wtEntry, wtSpinEdit] * LWidgetType <> []) and
       Gtk3IsWidget(LContainer) and
       Gtk3IsEditable(PGObject(LContainer)) then
    begin
      PGObject(LContainer)^.ref;
      g_idle_add(@Gtk3DeferredEntryUnselect, LContainer);
    end else
    if (wtComboBox in LWidgetType) and LIsCombo and
       Gtk3IsWidget(LWidget) and
       PGtkComboBox(LWidget)^.has_entry and
       Gtk3IsEditable(PGObject(PGtkComboBox(LWidget)^.get_child)) then
    begin
      PGObject(PGtkComboBox(LWidget)^.get_child)^.ref;
      g_idle_add(@Gtk3DeferredEntryUnselect, PGtkComboBox(LWidget)^.get_child);
    end;
  end;
end;


procedure TGtk3Widget.GtkEventDestroy; cdecl;
var
  Msg: TLMessage;
begin
  FillChar(Msg{%H-}, SizeOf(Msg), #0);
  Msg.Msg := LM_DESTROY;
  DeliverMessage(Msg);
  Release;
end;

function TGtk3Widget.IsValidHandle: Boolean;
begin
  Result := Assigned(FWidget) and Gtk3IsWidget(FWidget) and not FWidget^.in_destruction;
end;

function TGtk3Widget.IsWidgetOk: Boolean;
begin
  Result := Gtk3IsWidget(FWidget);
end;

function TGtk3Widget.IsIconic: Boolean;
begin
  Result := False;
  if IsWidgetOk then
  begin
    if FWidget^.get_window <> nil then
      Result := GDK_WINDOW_STATE_ICONIFIED in gdk_window_get_state(FWidget^.get_window);
  end;
end;

function TGtk3Widget.getType: TGType;
begin
  Result := getContainerWidget^.g_type_instance.g_class^.g_type;
end;

function TGtk3Widget.getTypeName: PgChar;
begin
  Result := g_type_name(getType);
end;

procedure TGtk3Widget.lowerWidget;
var
  ALayout: PGtkLayout;
  ABin: PGdkWindow;
  AList, N, M: PGList;
  AChild: PGtkWidget;
  H, MH: HWND;
  ADummy, ARect: TRect;
  AOverlapped: Boolean;
begin
  if not Gtk3IsGdkWindow(FWidget^.window) then
    exit;
  if not Gtk3IsLayout(FWidget^.get_parent) then
  begin
    FWidget^.window^.lower;
    exit;
  end;

  ALayout := PGtkLayout(FWidget^.get_parent);
  AList := gtk_container_get_children(PGtkContainer(ALayout));
  N := AList;
  while N <> nil do
  begin
    AChild := PGtkWidget(N^.data);
    if AChild <> FWidget then
    begin
      H := HwndFromGtkWidget(AChild);
      if H <> 0 then
      begin
        AChild^.ref;
        try
          gtk_container_remove(PGtkContainer(ALayout), AChild);
          gtk_layout_put(ALayout, AChild, TGtk3Widget(H).LCLObject.Left,
            TGtk3Widget(H).LCLObject.Top);
        finally
          AChild^.unref;
        end;
      end;
    end;
    N := N^.next;
  end;

  if AList <> nil then
    g_list_free(AList);

  ABin := PGtkLayout(ALayout)^.get_bin_window;
  AList := gtk_container_get_children(PGtkContainer(ALayout));
  N := AList;
  while N <> nil do
  begin
    AChild := PGtkWidget(N^.data);
    if Gtk3IsGdkWindow(AChild^.window) and (AChild^.window <> ABin) then
    begin
      H := HwndFromGtkWidget(AChild);
      if H <> 0 then
      begin
        ARect := TGtk3Widget(H).LCLObject.BoundsRect;
        AOverlapped := False;
        M := N^.next;
        while M <> nil do
        begin
          MH := HwndFromGtkWidget(PGtkWidget(M^.data));
          if (MH <> 0) and IntersectRect(ADummy, ARect,
             TGtk3Widget(MH).LCLObject.BoundsRect) then
          begin
            AOverlapped := True;
            break;
          end;
          M := M^.next;
        end;
        if not AOverlapped then
          AChild^.window^.raise_;
      end;
    end;
    N := N^.next;
  end;
  if AList <> nil then
    g_list_free(AList);
end;

procedure TGtk3Widget.raiseWidget;
var
  ALayout: PGtkLayout;
  ABin: PGdkWindow;
  AList, N, M: PGList;
  AChild: PGtkWidget;
  H, MH: HWND;
  ADummy, ARect: TRect;
  AOverlapped: Boolean;
begin
  if not Gtk3IsGdkWindow(FWidget^.window) then
    exit;
  if not Gtk3IsLayout(FWidget^.get_parent) then
  begin
    FWidget^.window^.raise_;
    exit;
  end;

  ALayout := PGtkLayout(FWidget^.get_parent);
  FWidget^.ref;
  try
    gtk_container_remove(PGtkContainer(ALayout), FWidget);
    gtk_layout_put(ALayout, FWidget, LCLObject.Left, LCLObject.Top);
  finally
    FWidget^.unref;
  end;

  ABin := PGtkLayout(ALayout)^.get_bin_window;
  AList := gtk_container_get_children(PGtkContainer(ALayout));

  N := AList;
  while N <> nil do
  begin
    AChild := PGtkWidget(N^.data);
    if Gtk3IsGdkWindow(AChild^.window) and (AChild^.window <> ABin) then
    begin
      H := HwndFromGtkWidget(AChild);
      if H <> 0 then
      begin
        ARect := TGtk3Widget(H).LCLObject.BoundsRect;
        AOverlapped := False;
        M := N^.next;
        while M <> nil do
        begin
          MH := HwndFromGtkWidget(PGtkWidget(M^.data));
          if (MH <> 0) and IntersectRect(ADummy, ARect,
             TGtk3Widget(MH).LCLObject.BoundsRect) then
          begin
            AOverlapped := True;
            break;
          end;
          M := M^.next;
        end;
        if not AOverlapped then
          AChild^.window^.raise_;
      end;
    end;
    N := N^.next;
  end;
  if AList <> nil then
    g_list_free(AList);
end;

procedure TGtk3Widget.stackUnder(AWidget: PGtkWidget);
begin
  if not Gtk3IsGdkWindow(FWidget^.window) then exit;
  if not Gtk3IsGdkWindow(AWidget^.window) then exit;
  FWidget^.window^.restack(AWidget^.window, False);
end;

function TGtk3Widget.GetCapture: TGtk3Widget;
var
  AHandle: HWND;
begin
  AHandle := HwndFromGtkWidget(gtk_grab_get_current);
  if AHandle <> 0 then
    Result := TGtk3Widget(AHandle);
end;

function TGtk3Widget.SetCapture: HWND;
begin
  Result := HWND(GetCapture);
  gtk_grab_add(FWidget);
  Gtk3WidgetSet.FLCLCaptureWidget := FWidget;
end;

procedure TGtk3Widget.DeliverIMCommit(const AStr: string);
var
  UTF8Char: TUTF8Char;
  CharMsg: TLMChar;
  APos, ALen, CharLen: Integer;
begin
  if (AStr = '') or not Assigned(LCLObject) then
    exit;

  {$IFDEF GTK3DEBUGKEYPRESS}
  writeln('TGtk3Widget.DeliverIMCommit ', dbgsName(LCLObject), ' str="', AStr, '"');
  {$ENDIF}

  ALen := Length(AStr);
  APos := 1;
  while APos <= ALen do
  begin
    CharLen := UTF8CodepointSize(@AStr[APos]);
    if (CharLen <= 0) or (APos + CharLen - 1 > ALen) then
      exit;
    UTF8Char := Copy(AStr, APos, CharLen);
    Inc(APos, CharLen);

    if not Assigned(LCLObject) then
      exit;
    if LCLObject.IntfUTF8KeyPress(UTF8Char, 1, False) then
      continue;

    FillChar(CharMsg{%H-}, SizeOf(CharMsg), 0);
    CharMsg.Msg := CN_CHAR;
    CharMsg.CharCode := Word(UTF8Char[1]);
    NotifyApplicationUserInput(LCLObject, PLMessage(@CharMsg)^);

    if DeliverMessage(CharMsg, True) <> 0 then
      continue;

    CharMsg.Msg := LM_CHAR;
    NotifyApplicationUserInput(LCLObject, PLMessage(@CharMsg)^);
    DeliverMessage(CharMsg, True);
  end;
end;

function TGtk3Widget.GtkEventKey(Sender: PGtkWidget; Event: PGdkEvent; AKeyPress: Boolean): Boolean;
  cdecl;
const
  CN_KeyDownMsgs: array[Boolean] of UINT = (CN_KEYDOWN, CN_SYSKEYDOWN);
  CN_KeyUpMsgs: array[Boolean] of UINT = (CN_KEYUP, CN_SYSKEYUP);
  LM_KeyDownMsgs: array[Boolean] of UINT = (LM_KEYDOWN, LM_SYSKEYDOWN);
  LM_KeyUpMsgs: array[Boolean] of UINT = (LM_KEYUP, LM_SYSKEYUP);
  CN_CharMsg: array[Boolean] of UINT = (CN_CHAR, CN_SYSCHAR);
  LM_CharMsg: array[Boolean] of UINT = (LM_CHAR, LM_SYSCHAR);


  function CheckWidget: boolean;
  begin
    Result := (Gtk3WidgetFromGtkWidget(Sender) = Self) and CanSendLCLMessage;
  end;

var
  AEvent: TGdkEventKey;
  Msg: TLMKey;
  CharMsg: TLMChar;
  AEventString: String;
  KeyValue, ACharCode: Word;
  LCLModifiers: Word;
  IsSysKey: Boolean;
  UTF8Char: TUTF8Char;
  AChar: Char;
  IsArrowKey: Boolean;
  IsEditableWidget: Boolean;
  TextBeforeKey: String;
  AFiltered: gboolean;
  NewKeyVal: guint;
  UniChar: Cardinal;
  UniLen: Integer;
  {$IFDEF GTK3DEBUGKEYPRESS}
  TempWidget: HWND;
  Info: PTypeInfo;
  {$ENDIF}
begin
  //TODO: finish LCL messaging
  Result := False;
  AEvent := Event^.key;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  AEventString := AEvent.string_;
  if AKeyPress and (Gtk3WidgetSet.IMContext <> nil) and
     not Gtk3IsEntry(PGObject(Sender)) and
     not Gtk3IsTextView(PGObject(Sender)) and
     not ((GDK_CONTROL_MASK in AEvent.state) and not (GDK_MOD1_MASK in AEvent.state)) then
  begin
    Gtk3WidgetSet.IMCommitStr := '';
    Gtk3WidgetSet.IMInFilter := True;
    AFiltered := gtk_im_context_filter_keypress(Gtk3WidgetSet.IMContext, PGdkEventKey(Event));
    {$IFDEF GTK3DEBUGKEYPRESS}
    writeln('GtkEventKey: filter_keypress=', Ord(AFiltered), ' commitStr="', Gtk3WidgetSet.IMCommitStr, '" keyval=', AEvent.keyval, ' widget=', dbgsName(LCLObject));
    {$ENDIF}
    Gtk3WidgetSet.IMInFilter := False;
    if Gtk3WidgetSet.IMCommitStr <> '' then
    begin
      AEventString := Gtk3WidgetSet.IMCommitStr;
      if Length(AEventString) > UTF8CodepointSize(PChar(AEventString)) then
      begin
        DeliverIMCommit(AEventString);
        exit(True);
      end;
    end else
    if AFiltered then
      exit(True);
  end;

  {$IFDEF GTK3DEBUGKEYPRESS}
  TempWidget := HwndFromGtkWidget(Sender);
  if TempWidget = 0 then
    writeln('***** warning: no gtk3widget ! *****')
  else
     writeln('GtkEventKey: Gtk3Widget ',dbgsName(TGtk3Widget(TempWidget)));
  {$ENDIF}

  if gdk_keyval_is_lower(AEvent.keyval) then
    KeyValue := Word(gdk_keyval_to_upper(AEvent.keyval))
  else
    KeyValue := Word(AEvent.keyval);
  // state=16 = numlock= on.

  LCLModifiers := GtkModifierStateToShiftState(AEvent.state, True);


  if length(AEventString) = 0 then
  begin
    if (KeyValue = GDK_KEY_Alt_L) or (KeyValue = GDK_KEY_Alt_R) or
       (KeyValue = GDK_KEY_ISO_Level3_Shift) then
      LCLModifiers := LCLModifiers or KF_ALTDOWN
    else
    if (KeyValue = GDK_KEY_Control_L) or (KeyValue = GDK_KEY_Control_R)  then
      LCLModifiers := LCLModifiers or MK_CONTROL
    else
    if (KeyValue = GDK_KEY_Shift_L) or (KeyValue = GDK_KEY_Shift_R) then
      LCLModifiers := LCLModifiers or MK_SHIFT;
  end;

  IsSysKey := LCLModifiers and KF_ALTDOWN <> 0;

  if not AKeyPress then
    LCLModifiers := LCLModifiers or KF_UP;
  if MK_CONTROL and LCLModifiers <> 0 then
    AEventString := ''; // UTF8KeyPress MUST NOT be called if Ctrl is pressed

  // else
  //  writeln('KeyRelease: ',dbgsName(LCLObject),' Dump state=',AEvent.state,' hwkey=',KeyCode,' keyvalue=',KeyValue,' modifier=',AEvent.Bitfield0.is_modifier);

  //Use hardware keycode table for layout-independent VK mapping.
  ACharCode := Gtk3HwKeyToVKey(AEvent.hardware_keycode);
  if ACharCode = VK_UNKNOWN then
    ACharCode := GdkKeyToLCLKey(KeyValue);

  if (ACharCode <> VK_UNKNOWN) and (ACharCode <= 255) then
    Gtk3WidgetSet.FGtk3KeyStates[ACharCode] := AKeyPress;

  if not (GDK_CONTROL_MASK in AEvent.state) then
  begin
    Gtk3WidgetSet.FGtk3KeyStates[VK_CONTROL] := False;
    Gtk3WidgetSet.FGtk3KeyStates[VK_LCONTROL] := False;
    Gtk3WidgetSet.FGtk3KeyStates[VK_RCONTROL] := False;
  end;
  if not (GDK_SHIFT_MASK in AEvent.state) then
  begin
    Gtk3WidgetSet.FGtk3KeyStates[VK_SHIFT] := False;
    Gtk3WidgetSet.FGtk3KeyStates[VK_LSHIFT] := False;
    Gtk3WidgetSet.FGtk3KeyStates[VK_RSHIFT] := False;
  end;
  if not (GDK_MOD1_MASK in AEvent.state) then
  begin
    Gtk3WidgetSet.FGtk3KeyStates[VK_MENU] := False;
    Gtk3WidgetSet.FGtk3KeyStates[VK_LMENU] := False;
    Gtk3WidgetSet.FGtk3KeyStates[VK_RMENU] := False;
  end;
  if not (ACharCode in [VK_LWIN, VK_RWIN]) and
     not (GDK_SUPER_MASK in AEvent.state) and not (GDK_MOD4_MASK in AEvent.state) and
     not (GDK_META_MASK in AEvent.state) and not (GDK_HYPER_MASK in AEvent.state) then
  begin
    Gtk3WidgetSet.FGtk3KeyStates[VK_LWIN] := False;
    Gtk3WidgetSet.FGtk3KeyStates[VK_RWIN] := False;
  end;

  if (KeyValue >= GDK_KEY_exclam) and (KeyValue <= GDK_KEY_parenleft) and
     (ACharCode >= VK_0) and (ACharCode <= VK_9) and
     ((LCLModifiers and MK_SHIFT) = 0) then
    LCLModifiers := LCLModifiers or MK_SHIFT;

  if (ACharCode >= VK_F1) and (ACharCode <= VK_F24) and
     (gdk_keyval_to_unicode(AEvent.keyval) > 0) then
    ACharCode := VK_UNKNOWN;

  {$IFDEF GTK3DEBUGKEYPRESS}
  writeln('==== ACharCode=',ACharCode,' KeyValue=',KeyValue,' HwKey=',AEvent.hardware_keycode);
  {$ENDIF}

  if KeyValue > VK_UNDEFINED then
    KeyValue := ACharCode;

  IsArrowKey := (AEventString='') and ((ACharCode = VK_UP) or (ACharCode = VK_DOWN) or (ACharCode = VK_LEFT) or (ACharCode = VK_RIGHT));

  {$IFDEF GTK3DEBUGKEYPRESS}
  Info := TypeInfo(TGdkModifierType);
  if AKeyPress then
    writeln('EVENT KeyPress: ',dbgsName(LCLObject),' Dump state=',SetToString(Info, LongInt(AEvent.state), True),' keyvalue=',KeyValue,' modifier=',AEvent.Bitfield0.is_modifier,
    ' KeyValue ',KeyValue,' MODIFIERS ',LCLModifiers,' CharCode ',ACharCode,' EAT ',EatArrowKeys(ACharCode),' Window ? ',Sender^.window = GetWindow)
  else
    writeln('EVENT KeyRelease: ',dbgsName(LCLObject),' Dump state=',SetToString(Info, LongInt(AEvent.state), True),' keyvalue=',KeyValue,' modifier=',AEvent.Bitfield0.is_modifier,
    ' KeyValue ',KeyValue,' MODIFIERS ',LCLModifiers,' CharCode ',ACharCode,
    ' EAT ',EatArrowKeys(ACharCode));
  {$ENDIF}

  IsEditableWidget := AKeyPress and
    (([wtEntry, wtMemo, wtSpinEdit] * WidgetType <> []) or
     ((wtComboBox in WidgetType) and (Self is TGtk3ComboBox) and
      PGtkComboBox(Widget)^.has_entry));
  TextBeforeKey := '';
  if IsEditableWidget then
    TextBeforeKey := Self.getText;

  if (ACharCode <> VK_UNKNOWN) then
  begin
    if AKeyPress then
      Msg.Msg := CN_KeyDownMsgs[IsSysKey]
    else
      Msg.Msg := CN_KeyUpMsgs[IsSysKey];
    Msg.CharCode := ACharCode;
    Msg.KeyData := PtrInt((KeyValue shl 16) or (LCLModifiers shl 16) or $0001);

    NotifyApplicationUserInput(LCLObject, PLMessage(@Msg)^);

    if not CheckWidget then
      exit;

    if (DeliverMessage(Msg, True) <> 0) or (Msg.CharCode = VK_UNKNOWN) then
    begin
      {$IFDEF GTK3DEBUGKEYPRESS}
      writeln('<==== CN_KeyDownMsgs handled ... exiting');
      {$ENDIF}
      if not CheckWidget then
        exit(True);
      if IsEditableWidget and (Self.getText <> TextBeforeKey) then
        exit(True)
      else if [wtEntry,wtMemo] * WidgetType <> [] then
        exit(False)
      else
        exit(True);
    end;

    if not CheckWidget then
      exit;

    if AKeyPress then
      Msg.Msg := LM_KeyDownMsgs[IsSysKey]
    else
      Msg.Msg := LM_KeyUpMsgs[IsSysKey];
    Msg.CharCode := ACharCode;
    Msg.KeyData := PtrInt((KeyValue shl 16) or (LCLModifiers shl 16) or $0001);

    NotifyApplicationUserInput(LCLObject, PLMessage(@Msg)^);

    if not CheckWidget then
      exit;

    if IsArrowKey and ([wtListBox,wtListView,wtEntry,wtMemo,wtComboBox] * WidgetType <> []) then
    // skip LM_KEYDOWN for arrow keys on native controls only
    else
    if (DeliverMessage(Msg, True) <> 0) or (Msg.CharCode = 0) then
    begin
      Result := (Msg.CharCode = 0) or IsArrowKey;
      {$IFDEF GTK3DEBUGKEYPRESS}
      writeln('<=== LM_KeyDownMsgs handled ... exiting ',dbgs(ACharCode),' Result=',dbgs(Result),' AKeyPress=',dbgs(AKeyPress));
      {$ENDIF}
      exit;
    end;

    if not CheckWidget then
      exit;
  end;

  if AKeyPress and (length(AEventString) > 0) and
    not (Sender^.is_toplevel and (PGtkWindow(Sender)^.get_focus <> nil) and
      (Gtk3IsEntry(PGObject(PGtkWindow(Sender)^.get_focus)) or
       Gtk3IsTextView(PGObject(PGtkWindow(Sender)^.get_focus)))) then
  begin
    UTF8Char := AEventString;
    // TODO: If not IsControlKey
    Result := LCLObject.IntfUTF8KeyPress(UTF8Char, 1, IsSysKey);

    if not CheckWidget then
      exit;

    if Result then
    begin
      {$IFDEF GTK3DEBUGKEYPRESS}
      writeln('LCLObject.IntfUTF8KeyPress handled ... exiting');
      {$ENDIF}
      exit;
    end;

    if UTF8Char <> AEventString then
    begin
      if Length(UTF8Char) = 0 then
        Result := True
      else
      begin
        UniChar := UTF8CodepointToUnicode(@UTF8Char[1], UniLen);
        if UniChar > 0 then
        begin
          NewKeyVal := gdk_unicode_to_keyval(UniChar);
          if NewKeyVal <> 0 then
            Event^.key.keyval := NewKeyVal;
        end;
      end;
      exit;
    end;

    // create the CN_CHAR / CN_SYSCHAR message
    FillChar(CharMsg{%H-}, SizeOf(CharMsg), 0);
    CharMsg.Msg := CN_CharMsg[IsSysKey];
    CharMsg.KeyData := Msg.KeyData;
    AChar := AEventString[1];
    CharMsg.CharCode := Word(AChar);
    NotifyApplicationUserInput(LCLObject, PLMessage(@CharMsg)^);

    if not CheckWidget then
      exit;

    Result := (DeliverMessage(CharMsg, True) <> 0) or (CharMsg.CharCode = VK_UNKNOWN) or IsArrowKey;

    if not CheckWidget then
      exit;

    if Result then
    begin
      {$IFDEF GTK3DEBUGKEYPRESS}
      writeln('<=== CN_CharMsg handled ... exiting');
      {$ENDIF}
      exit;
    end;

    if (CharMsg.CharCode <> 0) and (CharMsg.CharCode <> Word(AChar)) then
    begin
      NewKeyVal := gdk_unicode_to_keyval(CharMsg.CharCode);
      if NewKeyVal <> 0 then
        Event^.key.keyval := NewKeyVal;
    end;

    //Send a LM_(SYS)CHAR
    CharMsg.Msg := LM_CharMsg[IsSysKey];

    NotifyApplicationUserInput(LCLObject, PLMessage(@CharMsg)^);

    if not CheckWidget then
      exit;

    DeliverMessage(CharMsg, True);

    if not CheckWidget then
      exit;
  end;
  if AKeyPress then
  begin
    {$IFDEF GTK3DEBUGKEYPRESS}
    if (Msg.CharCode in FKeysToEat) then
      writeln('EVENT: ******* KeyPress charcode is in keys to eat (FKeysToEat), charcode=',dbgs(Msg.CharCode),' window ? ',Sender^.window = Self.GetWindow)
    else
      writeln('EVENT: KeyPress Result = False Window ? ', Sender^.window = Self.GetWindow);
    {$ENDIF}
    if IsEditableWidget and (Self.getText <> TextBeforeKey) then
      Result := True
    else
      Result := gtk_false;
  end;
end;

function TGtk3Widget.GtkEventMouse(Sender: PGtkWidget; Event: PGdkEvent): Boolean;
  cdecl;
var
  Msg: TLMMouse;
  MsgPopup : TLMMouse;
  MousePos: TPoint;
  MButton: guint;
  AParentControl: TWinControl;
  AClip: PGtkClipboard;
  AClipText: string;
  AClipPChar: Pgchar;
  AParentGtk: TGtk3Widget;
  AEvent: TGdkEvent;
  P: TPoint;

  function CheckWidget: boolean;
  begin
    Result := (Gtk3WidgetFromGtkWidget(Sender) = Self) and CanSendLCLMessage;
  end;

begin
  Result := gtk_false;
  if Assigned(LCLObject) and (LCLObject is TControl) and
     Gtk3FormBlockedByModal(GetParentForm(TControl(LCLObject))) then
    Exit(gtk_true);
  if (Event^.type_ = GDK_BUTTON_PRESS) and Assigned(LCLObject) and
    (LCLObject is TControl) then
  begin
    Gtk3LastPressForm := GetParentForm(TControl(LCLObject));
    Gtk3LastPressTick := GetTickCount64;
  end;
  {$IF DEFINED(GTK3DEBUGEVENTS) OR DEFINED(GTK3DEBUGMOUSE)}
  writeLn('TGtk3Widget.GtkEventMouse ',dbgsName(LCLObject),
    ' propagate=',dbgs(not (Event^.button.send_event = NO_PROPAGATION_TO_PARENT)),' Exit ? ',Event^.button.send_event = NO_PROPAGATION_TO_PARENT,
    ' Event.Type=',Event^.type_,' Capture=',LCLintf.GetCapture);
  {$ENDIF}
  if Event^.button.send_event = NO_PROPAGATION_TO_PARENT then
    exit(gtk_true);

  if CanSendLCLMessage and Assigned(LCLObject) and Assigned(LCLObject.Parent) and
    LCLObject.Parent.HandleAllocated and
    (LCLObject.Perform(LM_NCHITTEST, 0, 0) = HTTRANSPARENT) then
  begin
    AParentGtk := TGtk3Widget(LCLObject.Parent.Handle);
    P := Point(Round(Event^.button.x), Round(Event^.button.y));
    OffsetMousePos(Event^.button.x_root, Event^.button.y_root, @P);
    P := LCLObject.ClientToParent(P, LCLObject.Parent);
    AEvent := Event^;
    AEvent.button.x := P.X + AParentGtk.getClientOffset.X;
    AEvent.button.y := P.Y + AParentGtk.getClientOffset.Y;
    Result := AParentGtk.GtkEventMouse(AParentGtk.Widget, @AEvent);
    Event^.button.send_event := NO_PROPAGATION_TO_PARENT;
    exit(gtk_true);
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Keys := GdkModifierStateToLCL(Event^.button.state, False);

  MousePos.x := Round(Event^.button.x);
  MousePos.y := Round(Event^.button.y);

  OffsetMousePos(Event^.button.x_root, Event^.button.y_root, @MousePos);

  Msg.XPos := SmallInt(MousePos.X);
  Msg.YPos := SmallInt(MousePos.Y);

  MButton := Event^.button.button;

  case Event^.type_ of
    GDK_BUTTON_PRESS:
      begin
        if MButton = GTK3_LEFT_BUTTON then
        begin
          Msg.Msg := LM_LBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_LBUTTON;
        end
        else
        if MButton = GTK3_RIGHT_BUTTON then
        begin
          Msg.Msg := LM_RBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_RBUTTON;
        end
        else
        if MButton = GTK3_MIDDLE_BUTTON then
        begin
          Msg.Msg := LM_MBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_MBUTTON;
        end
        else
        if MButton = GTK3_BACK_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_XBUTTON1;
        end
        else
        if MButton = GTK3_FORWARD_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_XBUTTON2;
        end;
      end;
    GDK_2BUTTON_PRESS: //-> double click GDK_DOUBLE_BUTTON_PRESS
      begin
        if MButton = GTK3_LEFT_BUTTON then
        begin
          Msg.Msg := LM_LBUTTONDBLCLK;
          Msg.Keys := Msg.Keys or MK_LBUTTON;
        end
        else
        if MButton = GTK3_RIGHT_BUTTON then
        begin
          Msg.Msg := LM_RBUTTONDBLCLK;
          Msg.Keys := Msg.Keys or MK_RBUTTON;
        end
        else
        if MButton = GTK3_MIDDLE_BUTTON then
        begin
          Msg.Msg := LM_MBUTTONDBLCLK;
          Msg.Keys := Msg.Keys or MK_MBUTTON;
        end
        else
        if MButton = GTK3_BACK_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONDBLCLK;
          Msg.Keys := Msg.Keys or MK_XBUTTON1;
        end
        else
        if MButton = GTK3_FORWARD_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONDBLCLK;
          Msg.Keys := Msg.Keys or MK_XBUTTON2;
        end;
      end;
    GDK_3BUTTON_PRESS:
      begin
        if MButton = GTK3_LEFT_BUTTON then
        begin
          Msg.Msg := LM_LBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_LBUTTON;
        end
        else
        if MButton = GTK3_RIGHT_BUTTON then
        begin
          Msg.Msg := LM_RBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_RBUTTON;
        end
        else
        if MButton = GTK3_MIDDLE_BUTTON then
        begin
          Msg.Msg := LM_MBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_MBUTTON;
        end
        else
        if MButton = GTK3_BACK_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_XBUTTON1;
        end
        else
        if MButton = GTK3_FORWARD_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONDOWN;
          Msg.Keys := Msg.Keys or MK_XBUTTON2;
        end;
      end;
    GDK_BUTTON_RELEASE:
      begin
        if MButton = GTK3_LEFT_BUTTON then
        begin
          Msg.Msg := LM_LBUTTONUP;
          Msg.Keys := Msg.Keys and not MK_LBUTTON;
        end
        else
        if MButton = GTK3_RIGHT_BUTTON then
        begin
          Msg.Msg := LM_RBUTTONUP;
          Msg.Keys := Msg.Keys and not MK_RBUTTON;
        end
        else
        if MButton = GTK3_MIDDLE_BUTTON then
        begin
          Msg.Msg := LM_MBUTTONUP;
          Msg.Keys := Msg.Keys and not MK_MBUTTON;
        end
        else
        if MButton = GTK3_BACK_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONUP;
          Msg.Keys := Msg.Keys or MK_XBUTTON1;
        end
        else
        if MButton = GTK3_FORWARD_BUTTON then
        begin
          Msg.Msg := LM_XBUTTONUP;
          Msg.Keys := Msg.Keys or MK_XBUTTON2;
        end;
      end;
    else
      DebugLn(Format('WARNING: GtkEventMouse() unhandled event type %d.',[Ord(Event^.type_)]))
  end;

  {$IF DEFINED(GTK3DEBUGEVENTS) OR DEFINED(GTK3DEBUGMOUSE)}
  DebugLn('TGtk3Widget.GtkEventMouse ',dbgsName(LCLObject),
    ' msg=',dbgs(msg.Msg), ' point=',dbgs(Msg.XPos),',',dbgs(Msg.YPos));
  {$ENDIF}

  if ((Msg.Msg = LM_LBUTTONDOWN) or (Msg.Msg = LM_MBUTTONDOWN)) and
    Assigned(LCLObject) and
    ((LCLObject is TCustomEdit) or (LCLObject is TCustomComboBox)) and
    not LCLObject.Focused and LCLObject.CanFocus and
    not (csDesigning in LCLObject.ComponentState) then
  begin
    AClipText := '';
    AClip := gtk_clipboard_get(gdk_atom_intern('PRIMARY', False));
    if (AClip <> nil) and gtk_clipboard_wait_is_text_available(AClip) then
    begin
      AClipPChar := gtk_clipboard_wait_for_text(AClip);
      AClipText := AClipPChar;
      g_free(AClipPChar);
    end else
      AClip := nil;
    LCLIntf.SetFocus(LCLObject.Handle);
    if AClip <> nil then
      gtk_clipboard_set_text(AClip, PgChar(AClipText), Length(AClipText));
    if not CheckWidget then
      exit;
  end;

  NotifyApplicationUserInput(LCLObject, PLMessage(@Msg)^);
  Event^.button.send_event := NO_PROPAGATION_TO_PARENT;

  if not CheckWidget then
    exit;
  Result := DeliverMessage(Msg, True) <> 0;

  if not Result and (Msg.Msg = LM_RBUTTONDOWN) then
  begin
    MsgPopup := Msg;
    MsgPopup.Msg := LM_CONTEXTMENU;
    MsgPopup.XPos := SmallInt(Round(Event^.button.x_root));
    MsgPopup.YPos := SmallInt(Round(Event^.button.y_root));

    if not CheckWidget then
      exit;

    Result := DeliverMessage(MsgPopup, True) <> 0;

    if not CheckWidget then
      exit;

    // If still not handled and we are not a notebook (notebooks have their own
    // ActiveSheet.PopupMenu special path in the override), propagate
    // LM_CONTEXTMENU up the LCL parent chain - mirrors DefWindowProc / Qt.
    // Do NOT propagate for GTK-native editing widgets (wtMemo=GtkTextView,
    // wtEntry=GtkEntry): GTK shows its own cut/copy/paste popup for those.
    if not Result and not (wtNotebook in WidgetType) and
       ([wtMemo, wtEntry] * WidgetType = []) and Assigned(LCLObject) then
    begin
      AParentControl := LCLObject.Parent;
      while Assigned(AParentControl) and (MsgPopup.Result = 0) do
      begin
        MsgPopup.Result := 0;
        AParentControl.Dispatch(TLMessage(MsgPopup));
        AParentControl := AParentControl.Parent;
      end;
      Result := MsgPopup.Result <> 0;
    end;
  end;

  if not CheckWidget then
    exit;

  if wtPanel in WidgetType then
    Result := GDK_EVENT_STOP;
end;

function TGtk3Widget.GetVisible: Boolean;
begin
  Result := Assigned(FWidget) and FWidget^.visible;
end;

procedure TGtk3Widget.SetEnabled(AValue: Boolean);
begin
  if IsWidgetOK then
    FWidget^.set_sensitive(AValue);
end;

procedure TGtk3Widget.SetFont(AValue: PPangoFontDescription);
var
  NewFont: PPangoFontDescription;
  ATargetWidget: PGtkWidget;
begin
  if IsWidgetOk then
  begin
    if wtStaticText in WidgetType then
      ATargetWidget := PGtkBin(GetContainerWidget)^.get_child
    else
      ATargetWidget := GetContainerWidget;
    ATargetWidget^.override_font(AValue);
    NewFont := pango_font_description_copy(AValue); //keep description, otherwise we can easily crash in some circumstances
    if Assigned(FFont) then
      FFont^.free;
    FFont := NewFont;
  end;
end;

procedure TGtk3Widget.SetShape(AValue: PGdkPixbuf);
begin
  if FShape=AValue then Exit;
  if FShape <> nil then
    FShape^.unref;
  FShape := AValue;
  UpdateShape;
end;

procedure TGtk3Widget.UpdateShape;
var
  AWindow: PGdkWindow;
begin
  if FWidget = nil then
    Exit;
  // A shape can only be applied to a widget that has its own window. Forms,
  // panels and custom controls do; lightweight gtk3 widgets (e.g. GtkButton are
  // windowless and draw on their parent) cannot be clipped on their own.
  if FWidget^.get_has_window and FWidget^.get_realized then
  begin
    AWindow := FWidget^.get_window;
    if Gtk3IsGdkWindow(AWindow) then
      SetWindowShape(FShape, AWindow);
  end;
end;

procedure TGtk3Widget.SetFontColor(AValue: TColor);
const
  LCLColorKey = 'lclFontColorProv';
var
  Provider: PGtkCssProvider;
  CSSData: String;
  CSSColor: String;
  RGBA: LongWord;
  ATargetWidget: PGtkWidget;

  procedure RemoveColorProvider(AWidget: PGtkWidget);
  var
    OldProv: PGtkCssProvider;
  begin
    OldProv := PGtkCssProvider(g_object_get_data(PGObject(AWidget), LCLColorKey));
    if Assigned(OldProv) then
    begin
      gtk_style_context_remove_provider(gtk_widget_get_style_context(AWidget),
        PGtkStyleProvider(OldProv));
      g_object_set_data(PGObject(AWidget), LCLColorKey, nil);
    end;
  end;

  procedure ApplyCSS(AWidget: PGtkWidget; const ARule: String);
  begin
    RemoveColorProvider(AWidget);
    Provider := gtk_css_provider_new();
    gtk_css_provider_load_from_data(Provider, PChar(ARule), -1, nil);
    gtk_style_context_add_provider(gtk_widget_get_style_context(AWidget),
      PGtkStyleProvider(Provider),
      GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
    g_object_set_data_full(PGObject(AWidget), LCLColorKey, Provider,
      TGDestroyNotify(@g_object_unref));
  end;

begin
  if not IsWidgetOK then Exit;

  if AValue <> clDefault then
  begin
    RGBA := ColorToRGB(AValue);
    CSSColor := Format('#%.2x%.2x%.2x', [Red(RGBA), Green(RGBA), Blue(RGBA)]);
  end;

  if [wtListBox, wtListView] * WidgetType <> [] then
  begin
    if AValue = clDefault then
      RemoveColorProvider(GetContainerWidget)
    else
      ApplyCSS(GetContainerWidget, Format('treeview.view:not(:disabled) { color: %s; }', [CSSColor]));
  end else
  if wtSpinEdit in WidgetType then
  begin
    if AValue = clDefault then
      RemoveColorProvider(FWidget)
    else
      ApplyCSS(FWidget, Format('spinbutton:not(:disabled) { color: %s; }', [CSSColor]));
  end else
  if wtEntry in WidgetType then
  begin
    if AValue = clDefault then
      RemoveColorProvider(FWidget)
    else
      ApplyCSS(FWidget, Format('entry:not(:disabled) { color: %s; }', [CSSColor]));
  end else
  if wtMemo in WidgetType then
  begin
    if AValue = clDefault then
      RemoveColorProvider(GetContainerWidget)
    else
      ApplyCSS(GetContainerWidget, Format('text:not(:disabled) { color: %s; }', [CSSColor]));
  end else
  if wtComboBox in WidgetType then
  begin
    ATargetWidget := PGtkComboBox(FWidget)^.get_child;
    if AValue = clDefault then
      RemoveColorProvider(ATargetWidget)
    else
    begin
      if PGtkComboBox(FWidget)^.has_entry then
        CSSData := Format('entry:not(:disabled) { color: %s; }', [CSSColor])
      else
        CSSData := Format('combobox:not(:disabled) button.combo cellview { color: %s; }', [CSSColor]);
      ApplyCSS(ATargetWidget, CSSData);
    end;
  end else
  if wtGroupBox in WidgetType then
  begin
    ATargetWidget := PGtkFrame(FWidget)^.get_label_widget;
    if Assigned(ATargetWidget) then
    begin
      if AValue = clDefault then
        RemoveColorProvider(ATargetWidget)
      else
        ApplyCSS(ATargetWidget, Format('*:not(:disabled) { color: %s; }', [CSSColor]));
    end;
  end else
  if wtStaticText in WidgetType then
  begin
    ATargetWidget := PGtkBin(GetContainerWidget)^.get_child;
    if AValue = clDefault then
      RemoveColorProvider(ATargetWidget)
    else
      ApplyCSS(ATargetWidget, Format('*:not(:disabled) { color: %s; }', [CSSColor]));
  end else
  begin
    if AValue = clDefault then
    begin
      RemoveColorProvider(GetContainerWidget);
      if FWidget <> GetContainerWidget then
        RemoveColorProvider(FWidget);
    end else
    begin
      CSSData := Format('*:not(:disabled) { color: %s; }', [CSSColor]);
      if (FWidget <> GetContainerWidget) and not (wtWindow in WidgetType) then
        ApplyCSS(FWidget, CSSData);
      ApplyCSS(GetContainerWidget, CSSData);
    end;
  end;
end;

procedure Gtk3SetBgCssProvider(ATarget: PGtkWidget; const ACss: String; APriority: guint);
const
  LCL_BG_CSS = 'lcl-bg-css';
var
  AOld, ANew: PGtkCssProvider;
begin
  if ATarget = nil then
    exit;
  AOld := PGtkCssProvider(g_object_get_data(PGObject(ATarget), LCL_BG_CSS));
  if Assigned(AOld) then
  begin
    gtk_style_context_remove_provider(gtk_widget_get_style_context(ATarget), PGtkStyleProvider(AOld));
    g_object_unref(gpointer(AOld));
    g_object_set_data(PGObject(ATarget), LCL_BG_CSS, nil);
  end;
  if ACss = '' then
    exit;
  ANew := gtk_css_provider_new;
  gtk_css_provider_load_from_data(ANew, PChar(ACss), -1, nil);
  gtk_style_context_add_provider(gtk_widget_get_style_context(ATarget), PGtkStyleProvider(ANew), APriority);
  g_object_set_data(PGObject(ATarget), LCL_BG_CSS, ANew);
end;

procedure TGtk3Widget.SetColor(AValue: TColor);
var
  AColor: TGdkRGBA;
  ADisabledColor: TGdkRGBA;
  i: TGtkStateType;
  Provider: PGtkCssProvider;
  CSSData: String;
  RGBA: LongWord;
  ATargetWidget: PGtkWidget;
  AOldProvider: PGtkCssProvider;
  ANewProvider: PGtkCssProvider;
  ACSS: AnsiString;
  ALum, AF: Double;
  ABase, AHover, APress: array[0..2] of Integer;
  k: Integer;
begin
  if not IsWidgetOK then Exit;

  if [wtEntry, wtSpinEdit] * WidgetType <> [] then
  begin
    if AValue = clDefault then
      CSSData := ''
    else
    begin
      RGBA := ColorToRGB(AValue);
      CSSData := Format('entry { background-color: #%.2x%.2x%.2x; background-image: none; }',
                 [Red(RGBA), Green(RGBA), Blue(RGBA)]);
    end;
    Gtk3SetBgCssProvider(FWidget, CSSData, GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  end else
  if wtMemo in WidgetType then
  begin
    ATargetWidget := GetContainerWidget; // FCentralWidget = GtkTextView
    AColor := TColortoTGdkRGBA(AValue);
    ATargetWidget^.get_style_context^.get_background_color([GTK_STATE_FLAG_INSENSITIVE], @ADisabledColor);
    if AValue = clDefault then
      gtk_widget_override_background_color(ATargetWidget, GTK_STATE_FLAG_NORMAL, nil)
    else
      gtk_widget_override_background_color(ATargetWidget, GTK_STATE_FLAG_NORMAL, @AColor);
    AColor := TColortoTGdkRGBA(clHighlight);
    gtk_widget_override_background_color(ATargetWidget, [GTK_STATE_FLAG_SELECTED], @AColor);
    gtk_widget_override_background_color(ATargetWidget, [GTK_STATE_FLAG_INSENSITIVE], @ADisabledColor);

    AOldProvider := PGtkCssProvider(g_object_get_data(PGObject(ATargetWidget), 'lcl-sel-css'));
    if Assigned(AOldProvider) then
    begin
      gtk_style_context_remove_provider(ATargetWidget^.get_style_context,
        PGtkStyleProvider(AOldProvider));
      g_object_unref(gpointer(AOldProvider));
      g_object_set_data(PGObject(ATargetWidget), 'lcl-sel-css', nil);
    end;
    if AValue <> clDefault then
    begin
      ACSS := Format('textview text selection { background-color: #%.2x%.2x%.2x; }',
        [Round(AColor.red * 255), Round(AColor.green * 255), Round(AColor.blue * 255)]);
      ANewProvider := gtk_css_provider_new;
      gtk_css_provider_load_from_data(ANewProvider, PChar(ACSS), -1, nil);
      gtk_style_context_add_provider(ATargetWidget^.get_style_context,
        PGtkStyleProvider(ANewProvider), GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
      g_object_set_data(PGObject(ATargetWidget), 'lcl-sel-css', ANewProvider);
    end;
  end else
  if (wtComboBox in WidgetType) then
  begin
    ATargetWidget := PGtkComboBox(FWidget)^.get_child;
    if AValue = clDefault then
      CSSData := ''
    else
    begin
      RGBA := ColorToRGB(AValue);
      if PGtkComboBox(FWidget)^.has_entry then
        CSSData := Format('entry { background-color: #%.2x%.2x%.2x; background-image: none; }',
                   [Red(RGBA), Green(RGBA), Blue(RGBA)])
      else
        CSSData := Format('combobox button.combo cellview { background-color: #%.2x%.2x%.2x; background-image: none; }',
                   [Red(RGBA), Green(RGBA), Blue(RGBA)]);
    end;
    Gtk3SetBgCssProvider(ATargetWidget, CSSData, GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  end else
  if wtTrackBar in WidgetType then
  begin
    if AValue = clDefault then
      CSSData := ''
    else
    begin
      RGBA := ColorToRGB(AValue);
      CSSData := Format('trough { background: #%.2x%.2x%.2x; }',
        [Red(RGBA), Green(RGBA), Blue(RGBA)]);
    end;
    Gtk3SetBgCssProvider(FWidget, CSSData, GTK_STYLE_PROVIDER_PRIORITY_USER);
  end else
  if Self is TGtk3CheckBox then
  begin
    AOldProvider := PGtkCssProvider(g_object_get_data(PGObject(FWidget), 'lclBgColorProv'));
    if Assigned(AOldProvider) then
    begin
      gtk_style_context_remove_provider(gtk_widget_get_style_context(FWidget),
        PGtkStyleProvider(AOldProvider));
      g_object_set_data(PGObject(FWidget), 'lclBgColorProv', nil);
    end;
    if AValue <> clDefault then
    begin
      if Self is TGtk3RadioButton then
        CSSData := 'radiobutton'
      else
        CSSData := 'checkbutton';
      RGBA := ColorToRGB(AValue);

      CSSData := Format('%s { background-color: #%.2x%.2x%.2x; background-image: none; }',
        [CSSData, Red(RGBA), Green(RGBA), Blue(RGBA)]);

      ANewProvider := gtk_css_provider_new();
      gtk_css_provider_load_from_data(ANewProvider, PChar(CSSData), -1, nil);

      gtk_style_context_add_provider(gtk_widget_get_style_context(FWidget),
        PGtkStyleProvider(ANewProvider),
        GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);

      g_object_set_data_full(PGObject(FWidget), 'lclBgColorProv', ANewProvider,
        TGDestroyNotify(@g_object_unref));
    end;
  end else
  if Self is TGtk3Button then
  begin
    AOldProvider := PGtkCssProvider(g_object_get_data(PGObject(FWidget), 'lclBgColorProv'));
    if Assigned(AOldProvider) then
    begin
      gtk_style_context_remove_provider(gtk_widget_get_style_context(FWidget),
        PGtkStyleProvider(AOldProvider));
      g_object_set_data(PGObject(FWidget), 'lclBgColorProv', nil);
    end;
    if AValue <> clDefault then
    begin
      RGBA := ColorToRGB(AValue);
      ABase[0] := Red(RGBA);
      ABase[1] := Green(RGBA);
      ABase[2] := Blue(RGBA);
      ALum := (0.2126 * ABase[0] + 0.7152 * ABase[1] + 0.0722 * ABase[2]) / 255.0;
      if (ABase[0] >= 220) and (ABase[1] >= 220) and (ABase[2] >= 220) then
      begin
        for k := 0 to 2 do
        begin
          AHover[k] := Round(ABase[k] * 0.92);
          APress[k] := Round(ABase[k] * 0.82);
        end;
      end else
      begin
        AF := 0.25 + 0.30 * ALum;
        for k := 0 to 2 do
        begin
          AHover[k] := ABase[k] + Round((255 - ABase[k]) * AF);
          APress[k] := Round(ABase[k] * 0.85);
        end;
      end;
      CSSData := Format(
        'button { background-color: #%.2x%.2x%.2x; background-image: none; } ' +
        'button:hover { background-color: #%.2x%.2x%.2x; } ' +
        'button:active { background-color: #%.2x%.2x%.2x; }',
        [ABase[0], ABase[1], ABase[2],
         AHover[0], AHover[1], AHover[2],
         APress[0], APress[1], APress[2]]);
      ANewProvider := gtk_css_provider_new();
      gtk_css_provider_load_from_data(ANewProvider, PChar(CSSData), -1, nil);
      gtk_style_context_add_provider(gtk_widget_get_style_context(FWidget),
        PGtkStyleProvider(ANewProvider),
        GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
      g_object_set_data_full(PGObject(FWidget), 'lclBgColorProv', ANewProvider,
        TGDestroyNotify(@g_object_unref));
    end;
  end else
  begin
    AColor := TColortoTGdkRGBA(AValue);
    if FWidget <> GetContainerWidget then
      with FWidget^ do
        for i := GTK_STATE_NORMAL to GTK_STATE_INSENSITIVE do
          if AValue = clDefault then
            override_background_color(TGtkStateFlags(1 shl (i - 1)), nil)
          else
            override_background_color(TGtkStateFlags(1 shl (i - 1)), @AColor);
    with GetContainerWidget^ do
      for i := GTK_STATE_NORMAL to GTK_STATE_INSENSITIVE do
        if AValue = clDefault then
          override_background_color(TGtkStateFlags(1 shl (i - 1)), nil)
        else
          override_background_color(TGtkStateFlags(1 shl (i - 1)), @AColor);
  end;
end;

function TGtk3Widget.GetStyleContext: PGtkStyleContext;
begin
  Result := nil;
  if IsWidgetOK then
    Result := GetContainerWidget^.get_style_context;
end;

function TGtk3Widget.GetFont: PPangoFontDescription;
var
  AContext: PPangoContext;
begin
  Result := nil;
  if IsWidgetOK then
  begin
    if wtStaticText in WidgetType then
      AContext := PGtkBin(GetContainerWidget)^.get_child^.get_pango_context
    else
      AContext := GetContainerWidget^.get_pango_context;
    Result := pango_context_get_font_description(AContext);
  end;
end;

function TGtk3Widget.GetPostMessages: TThreadList;
var
  LList: TThreadList;
begin
  if FPostMessages = nil then
  begin
    LList := TThreadList.Create;
    LList := TThreadList(InterlockedCompareExchange(Pointer(FPostMessages), Pointer(LList), nil));
    LList.Free;
  end;
  Result := FPostMessages;
end;

function TGtk3Widget.CanSendLCLMessage: Boolean;
begin
  Result := IsWidgetOk and (LCLObject <> nil);
end;

function TGtk3Widget.ClipCoveredByOpaqueChild(ASender: PGtkWidget;
  const AClip: TRect): Boolean;

  function CoveredByChildOf(AParent: TWinControl; const ABounds: TRect): Boolean;
  var
    i: Integer;
    AChild: TWinControl;
    AChildWidget: PGtkWidget;
    X, Y: gint;
    AChildRect, AVisibleRect: TRect;
  begin
    Result := False;
    for i := 0 to AParent.ControlCount - 1 do
    begin
      if not (AParent.Controls[i] is TWinControl) then
        continue;
      AChild := TWinControl(AParent.Controls[i]);
      if not AChild.HandleAllocated then
        continue;
      AChildWidget := TGtk3Widget(AChild.Handle).GetContainerWidget;
      if (AChildWidget = nil) or not gtk_widget_is_drawable(AChildWidget) then
        continue;
      if not gtk_widget_translate_coordinates(AChildWidget, ASender, 0, 0, @X, @Y) then
        continue;
      AChildRect := Bounds(X, Y, AChildWidget^.get_allocated_width,
        AChildWidget^.get_allocated_height);
      if not IntersectRect(AVisibleRect, AChildRect, ABounds) then
        continue;
      if (AClip.Left < AVisibleRect.Left) or (AClip.Top < AVisibleRect.Top) or
        (AClip.Right > AVisibleRect.Right) or (AClip.Bottom > AVisibleRect.Bottom) then
        continue;
      if csOpaque in AChild.ControlStyle then
        exit(True);
      if CoveredByChildOf(AChild, AVisibleRect) then
        exit(True);
    end;
  end;

begin
  Result := False;
  if (LCLObject = nil) or (csDesigning in LCLObject.ComponentState) then
    exit;
  if (AClip.Right <= AClip.Left) or (AClip.Bottom <= AClip.Top) then
    exit;
  Result := CoveredByChildOf(LCLObject, Rect(0, 0, ASender^.get_allocated_width,
    ASender^.get_allocated_height));
end;

function TGtk3Widget.GetCairoContext: Pcairo_t;
begin
  Result := FCairoContext;
end;

function TGtk3Widget.GetEnabled: Boolean;
begin
  Result := False;
  if IsWidgetOK then
    Result := FWidget^.get_sensitive;
end;

function TGtk3Widget.GetFontColor: TColor;
var
  AStyle: PGtkStyleContext;
  AGdkRGBA: TGdkRGBA;
begin
  Result := clDefault;
  if IsWidgetOK then
  begin
    AStyle := GetStyleContext;
    AStyle^.get_background_color(GTK_STATE_FLAG_NORMAL, @AGdkRGBA);
    Result := TGdkRGBAToTColor(AGdkRGBA);
  end;
end;

function TGtk3Widget.GetColor: TColor;
var
  AStyle: PGtkStyleContext;
  AColor: TGdkRGBA;
begin
  Result := clDefault;
  if IsWidgetOK then
  begin
    AStyle := GetStyleContext;
    AStyle^.get_background_color(GTK_STATE_FLAG_NORMAL, @AColor);
    Result := TGdkRGBAToTColor(AColor);
  end;
end;

procedure TGtk3Widget.SetStyleContext(AValue: PGtkStyleContext);
begin
  {$NOTE Gtk3: Find a nice way to assign StyleContext}
  {if IsWidgetOK then
    GetContainerWidget^.set_style(AValue);}
end;

class procedure TGtk3Widget.GrabNotify(widget: PGtkWidget; was_grabbed: gboolean; data: GPointer); cdecl;
var
  CurGrab: PGtkWidget;
begin
  if not was_grabbed then
    exit;
  CurGrab := gtk_grab_get_current;
  if (Gtk3WidgetSet.FLCLCaptureWidget <> nil) and
     ((CurGrab = nil) or (CurGrab = Gtk3WidgetSet.FLCLCaptureWidget)) then
    Gtk3WidgetSet.ReleaseCapture;
end;

class procedure TGtk3Widget.DestroyWidgetEvent(w: PGtkWidget; data: gpointer); cdecl;
begin
  {$IFDEF GTK3DEBUGCORE}
  writeln('DestroyWidgetEvent entered ',Assigned(w),' Data ? ',Assigned(data));
  {$ENDIF}
  // clear the back reference while the GtkWidget is still alive, otherwise
  // Gtk3WidgetFromGtkWidget() keeps returning the soon to be freed TGtk3Widget
  // to event handlers running inside the current signal emission.
  Gtk3ClearLCLWidgetData(w);
  if w = Gtk3WidgetSet.ComboPopupWidget then
    Gtk3WidgetSet.ComboPopupWidget := nil;
  if w = Gtk3WidgetSet.MenuPopupWidget then
    Gtk3WidgetSet.MenuPopupWidget := nil;
  if Assigned(data) then
  begin
    if TGtk3Widget(Data).FCentralWidget <> w then
      Gtk3ClearLCLWidgetData(TGtk3Widget(Data).FCentralWidget);
    TGtk3Widget(Data).FWidget:=nil;
  end;
end;

function TGtk3Widget.getText: String;
begin
  Result := fText; // default text storage
end;

procedure TGtk3Widget.setText(const AValue: String);
begin
  fText:=AValue;
  // DebugLn('WARNING: ',dbgsName(LCLObject),' self=',dbgsName(Self),' does not implement setText !');
end;

procedure TGtk3Widget.SetVisible(AValue: Boolean);
begin
  if IsWidgetOK then
  begin
    if AValue then
      FWidget^.set_no_show_all(False)
    else
    if [wtNotebook, wtWindow] * WidgetType = [] then
      FWidget^.set_no_show_all(True);
    FWidget^.Visible := AValue;
  end;
end;

function TGtk3Widget.QueryInterface(constref iid: TGuid; out obj): LongInt; {$IFDEF WINDOWS}stdcall{$ELSE}cdecl{$ENDIF};
begin
  if GetInterface(iid, obj) then
    Result := 0
  else
    Result := E_NOINTERFACE;
end;

function TGtk3Widget._AddRef: LongInt; {$IFDEF WINDOWS}stdcall{$ELSE}cdecl{$ENDIF};
begin
  Result := -1; // no ref counting
end;

function TGtk3Widget._Release: LongInt; {$IFDEF WINDOWS}stdcall{$ELSE}cdecl{$ENDIF};
begin
  Result := -1;
end;

function TGtk3Widget.IsDesigning: boolean;
begin
  Result := Assigned(LCLObject) and (csDesigning in LCLObject.ComponentState)
    and not (Self is TGtk3DesignWidget);
end;

function TGtk3Widget.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := AKey in [VK_LEFT, VK_UP, VK_RIGHT, VK_DOWN];
end;

function TGtk3Widget.GetContext: HDC;
begin
  Result := FContext;
end;

function TGtk3Widget.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  Result := PGtkWidget(TGtkWidget.newv(32, 0 ,nil));
end;

function TGtk3Widget.GetWidget:PGtkWidget;
begin
  Result := FWidget;
end;

procedure TGtk3Widget.DestroyWidget;
var
  AList: TList;
  ATemp: PGtkWidget;
  ATopLevel: PGtkWidget;
  AFocus: PGtkWidget;
  I: Integer;
begin
  if (Gtk3WidgetSet.IMContext <> nil) and (Gtk3WidgetSet.IMTarget = Self) then
  begin
    gtk_im_context_focus_out(Gtk3WidgetSet.IMContext);
    gtk_im_context_set_client_window(Gtk3WidgetSet.IMContext, nil);
    Gtk3WidgetSet.IMTarget := nil;
  end;
  {$IFDEF GTK3USEDEFERREDRESIZING}
  if Assigned(LCLObject) then
    Gtk3RemoveFromResizeQueue(LCLObject);
  {$ENDIF}
  if FPostMessages <> nil then
  try
    AList := FPostMessages.LockList;
    try
      for I := 0 to AList.Count - 1 do
        g_idle_remove_by_data(AList[I]);
      AList.Clear;
    finally
      FPostMessages.UnlockList;
    end;
  finally
    FreeAndNil(FPostMessages);
  end;

  g_idle_remove_by_data(Self);

  if HasCaret and IsValidHandle then
    GTK3WidgetSet.DestroyCaret(HWND(Self));

  // do not use IsValidHandle here, the back reference must be cleared even when
  // gtk is already destroying the widget, otherwise Gtk3WidgetFromGtkWidget()
  // returns a dangling TGtk3Widget to still running event handlers.
  Gtk3ClearLCLWidgetData(FWidget);
  if FCentralWidget <> FWidget then
    Gtk3ClearLCLWidgetData(FCentralWidget);

  if IsValidHandle and FOwnWidget then
  begin
    FOwnWidget:=false;
    {$IFDEF GTK3DEBUGCORE}
    DbgOut(#10'destroying '+Classname+' ... ');
    {$ENDIF}
    ATemp := FWidget;
    FWidget := nil;
    if Gtk3IsGtkWindow(ATemp) then
      PGtkWindow(ATemp)^.set_focus(nil)
    else
    begin
      ATopLevel := PGtkWidget(ATemp)^.get_toplevel;
      if (ATopLevel <> nil) and Gtk3IsGtkWindow(ATopLevel) then
      begin
        AFocus := PGtkWindow(ATopLevel)^.get_focus;
        if (AFocus = PGtkWidget(ATemp)) or
           ((AFocus <> nil) and PGtkWidget(AFocus)^.is_ancestor(PGtkWidget(ATemp))) then
          PGtkWindow(ATopLevel)^.set_focus(nil);
      end;
    end;
    ATemp^.destroy_;
    {$IFDEF GTK3DEBUGCORE}
    DbgOut(Classname+' destroyed.'+#10);
    {$ENDIF}
  end;
  FWidget := nil;
  if Assigned(FShape) then
  begin
    FShape^.unref;
    FShape := nil;
  end;
  if Assigned(FFont) then
  begin
    FFont^.free;
    FFont := nil;
  end;
end;

procedure TGtk3Widget.DoBeforeLCLPaint;
begin
  //
end;

constructor TGtk3Widget.Create(const AWinControl: TWinControl;
  const AParams: TCreateParams);
begin
  inherited Create;
  Gtk3WidgetSet.AddHandle(Self);
  LCLWidth := 0;
  LCLHeight := 0;
  LCLLeft := -MaxInt;
  LCLTop := -MaxInt;
  FContext := 0;
  FWidgetMapped := False;
  FHasPaint := False;
  FWidget := nil;
  FOwner := nil;
  FCentralWidget := nil;
  FOwnWidget := True;
  // Initializes the properties
  FProps := nil;
  LCLObject := AWinControl;
  FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  // FHasPaint := False;

  FParams := AParams;
  InitializeWidget;
end;

constructor TGtk3Widget.CreateFrom(const AWinControl: TWinControl;
  AWidget: PGtkWidget);
begin
  inherited Create;
  Gtk3WidgetSet.AddHandle(Self);
  FContext := 0;
  FWidgetMapped := False;
  FHasPaint := False;
  FWidget := nil;
  FOwner := nil;
  FCentralWidget := nil;
  FOwnWidget := False;
  // Initializes the properties
  FProps := nil;
  LCLObject := AWinControl;
  FWidget := AWidget;
  // FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  // FHasPaint := False;
end;

class function TGtk3Widget.MouseEnterNotify(aWidget: PGtkWidget; aEvent: PGdkEventCrossing; aData: gpointer): gboolean; cdecl;
var
  Msg: TLMessage;
begin
  Result := gtk_false;
  TGtk3Widget(aData).FHasLastMove := False;
  //Skip synthetic crossing events generated by GDK/GTK grab setup and teardown.
  if aEvent^.mode <> GDK_CROSSING_NORMAL then
    Exit;
  //wtSpinEdit must skip inferior crossing (mouse moving between HBox children).
  if (wtSpinEdit in TGtk3Widget(aData).WidgetType) and
     (aEvent^.detail = GDK_NOTIFY_INFERIOR) then
    Exit;
  Msg.Msg := LM_MOUSEENTER;
  TGtk3Widget(aData).DeliverMessage(Msg, True);
  if Assigned(TGtk3Widget(aData).LCLObject) and (csDesigning in TGtk3Widget(aData).LCLObject.ComponentState) then
    Result := gtk_true;
end;

class function TGtk3Widget.MouseLeaveNotify(aWidget: PGtkWidget; aEvent: PGdkEventCrossing; aData: gpointer): gboolean; cdecl;
var
  Msg: TLMessage;
begin
  Result := gtk_false;
  Msg.Msg := LM_MOUSELEAVE;
  TGtk3Widget(aData).FHasLastMove := False;

  //Skip synthetic crossing events from GDK/GTK grab setup and teardown.
  if aEvent^.mode <> GDK_CROSSING_NORMAL then
    Exit;
  //wtSpinEdit must skip inferior crossing (mouse moving between HBox children)
  if (wtSpinEdit in TGtk3Widget(aData).WidgetType) and
     (aEvent^.detail = GDK_NOTIFY_INFERIOR) then
    Exit;

  if Gtk3IsLayout(aWidget) and (aWidget^.get_parent = TGtk3Widget(aData).Widget) then
    exit;
  TGtk3Widget(aData).DeliverMessage(Msg, True);
  if Assigned(TGtk3Widget(aData).LCLObject) and (csDesigning in TGtk3Widget(aData).LCLObject.ComponentState) then
    Result := gtk_true;
end;

class function TGtk3Widget.Gtk3PopupMenuCB(AWidget: PGtkWidget; AData: gpointer): gboolean; cdecl;
var
  Msg: TLMContextMenu;
begin
  Result := gtk_false;
  FillChar(Msg{%H-}, SizeOf(Msg), #0);
  Msg.Msg := LM_CONTEXTMENU;
  //keyboard popup-menu, coords must be -1,-1
  Msg.XPos := -1;
  Msg.YPos := -1;
  Result := TGtk3Widget(AData).DeliverMessage(Msg) <> 0;
end;

class procedure TGtk3Widget.DragDataReceived(aWidget:PGtkWidget; aContext: PGdkDragContext;
  x:gint; y:gint; selection_data: PGtkSelectionData; info:guint; time:guint; aData: gPointer);cdecl;
var
  S: TStringList;
  I: Integer;
  FileName, DecodedFileName: String;
  Files: array of String;
  Form: TControl;
  Result: Boolean;
  U: TURI;
begin
  Result := gtk_false;
  if selection_data^.get_data <> nil then // data is list of uri
  try
    SetLength(Files{%H-}, 0);
    S := TStringList.Create;
    try
      S.Text := PChar(selection_data^.get_data);

      for i := 0 to S.Count - 1 do
      begin
        FileName := S[I];

        if FileName = '' then Continue;
        // uri = protocol://hostname/file name
        U := ParseURI(FileName);
        if (SameText(U.Host, 'localhost') or (U.Host = '')) and SameText(U.Protocol, 'file')
          and URIToFileName(FileName, DecodedFileName) then // convert uri of local files to file name
        begin
          FileName := DecodedFileName;
        end;
        // otherwise: protocol and hostname are preserved!

        if FileName = '' then Continue;
        SetLength(Files, Length(Files) + 1);
        Files[High(Files)] := FileName;
        //DebugLn('GtkDragDataReceived ' + DbgS(I) + ': ' + PChar(FileName));
      end;
    finally
      S.Free;
    end;

    if Length(Files) > 0 then
    begin
      Form := nil;
      if (TObject(TGtk3Widget(aData).LCLObject) is TWinControl) then
        Form := TWinControl(TGtk3Widget(aData).LCLObject).IntfGetDropFilesTarget;

      if Form is TCustomForm then
        TCustomForm(Form).IntfDropFiles(Files)
      else
        if (Application <> nil) and (Application.MainForm <> nil) then
          Application.MainForm.IntfDropFiles(Files);

      if Application <> nil then
        Application.IntfDropFiles(Files);

      Result := gtk_true;
    end;
  except
    Application.HandleException(nil);
  end;

  gtk_drag_finish(aContext, Result, false, time);
end;

class function TGtk3Widget.MoveTabFocus(aWidget: PGtkWidget;
  aDirection: TGtkDirectionType; aData: gPointer): gBoolean; cdecl;
var
  aForm: TCustomForm;
  AParent: PGtkWidget;
  AToplevel: PGtkWidget;
begin
  Result := gtk_true;  // we are usually toplevel here

  {If the window does not yet have GTK focus, this 'focus' signal is fired
  by gtk_window_show -> gtk_window_move_focus during window map, not by a
  real Tab keypress.
  Returning gtk_true here would block GTK's class handler
  and leave priv->focus_widget = nil, AND calling PerformTab would silently
  move ActiveControl away from the LCL-intended control (e.g. from
  TextToFindComboBox to the next control in TabOrder).
  Let GTK's class handler
  run instead so it sets priv->focus_widget naturally via gtk_container_focus.}
  AToplevel := aWidget^.get_toplevel;
  if (AToplevel <> nil) and Gtk3IsGtkWindow(ATopLevel) and
     not gtk_window_has_toplevel_focus(PGtkWindow(AToplevel)) then
  begin
    Result := gtk_false;
    Exit;
  end;
  {Issue #42065: During a tab page switch the GTK class handler
  calls child_focus() on the new page,
  which fires focus on child widgets. Suppress PerformTab here
  to prevent the LCL from wrapping to the wrong control.
  Start from aWidget itself: if focus fires on the GtkNotebook directly
  (not a descendant), the flag stored on it is found immediately.}
  AParent := aWidget;
  while AParent <> nil do
  begin
    if g_object_get_data(AParent, 'lcl-tab-switch-active') <> nil then
      exit;
    if g_object_get_data(AParent, 'lcl-setfocus-descend') <> nil then
    begin
      Result := gtk_false;
      exit;
    end;
    AParent := AParent^.get_parent;
  end;
  aForm := GetParentForm(TGtk3Widget(aData).LCLObject);
  if Assigned(aForm.ActiveControl) then
    aForm.ActiveControl.PerformTab(aDirection = GTK_DIR_TAB_FORWARD);
end;

procedure TGtk3Widget.InitializeWidget;
var
  ARect: TGdkRectangle;
  ARgba: TGdkRGBA;
  i: TGtkStateType;
begin
  FHasCaret := False;
  FFocusableByMouse := False;
  FCentralWidget := nil;
  FCairoContext := nil;
  FContext := 0;
  FEnterLeaveTime := 0;
  FShape := nil;

  FWidgetType := [wtWidget];
  FWidget := CreateWidget(FParams);

  if not (wtWindow in FWidgetType) then
  begin
    FWidget^.show_all;
    with ARect do
    begin
      x := LCLObject.Left;
      y := LCLObject.Top;
      width := LCLObject.Width;
      height := LCLObject.Height;
    end;
    FWidget^.set_allocation(@ARect);

    if Assigned(LCLObject) and not LCLObject.HandleObjectShouldBeVisible and
      ([wtNotebook, wtWindow] * WidgetType = []) and not (LCLObject is TCustomForm) then
    begin
      FWidget^.set_no_show_all(True);
      FWidget^.hide;
    end;

  end;
  LCLIntf.SetProp(HWND(Self),'lclwidget',Self);
  g_object_set_data(PGObject(FWidget), 'lclwidget', Self);
  // connect events
  // move signal connections into attach events
  if not gtk_widget_get_realized(FWidget) then
    FWidget^.set_events(GDK_DEFAULT_EVENTS_MASK);
  g_signal_connect_data(FWidget, 'destroy', TGCallback(@DestroyWidgetEvent), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget, 'event', TGCallback(@WidgetEvent), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget, 'grab-notify', TGCallback(@GrabNotify), Self, nil, G_CONNECT_DEFAULT);

  if FWidgetType * [wtWindow, wtDialog, wtHintWindow] = [] then
  begin
    //keyboard context menu
    g_signal_connect_data(FWidget, 'popup-menu', TGCallback(@Gtk3PopupMenuCB), Self, nil, G_CONNECT_DEFAULT);
    if FWidget <> GetContainerWidget then
      g_signal_connect_data(GetContainerWidget, 'popup-menu', TGCallback(@Gtk3PopupMenuCB), Self, nil, G_CONNECT_DEFAULT);
  end;

  g_signal_connect_data(FWidget, 'enter-notify-event', TGCallback(@MouseEnterNotify), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget, 'leave-notify-event', TGCallback(@MouseLeaveNotify), Self, nil, G_CONNECT_DEFAULT);

  g_signal_connect_data(FWidget,'drag_data_received',TGCallback(@DragDataReceived), Self, nil, G_CONNECT_DEFAULT);

  g_signal_connect_data(FWidget, 'focus', TGCallback(@MoveTabFocus), Self, nil, G_CONNECT_DEFAULT);
  if FWidget <> GetContainerWidget then
    g_signal_connect_data(GetContainerWidget, 'focus', TGCallback(@MoveTabFocus), Self, nil, G_CONNECT_DEFAULT);

  for i := GTK_STATE_NORMAL to GTK_STATE_INSENSITIVE do
  begin
    FWidget^.get_style_context^.get_background_color(TGtkStateFlags(1 shl (i - 1)), @ARgba);
    with FWidgetRGBA[i] do
    begin
      R := ARgba.red;
      G := ARgba.green;
      B := ARgba.blue;
      Alpha := ARgba.alpha;
    end;
  end;

  if (FCentralWidget <> nil) and (FCentralWidget <> FWidget) then
  begin
    g_object_set_data(PGObject(FCentralWidget), 'lclwidget', Self);
    if not gtk_widget_get_realized(FCentralWidget) then // THintWindow
      FCentralWidget^.set_events(GDK_DEFAULT_EVENTS_MASK);
    g_signal_connect_data(FCentralWidget, 'event', TGCallback(@WidgetEvent), Self, nil, G_CONNECT_DEFAULT);
    for i := GTK_STATE_NORMAL to GTK_STATE_INSENSITIVE do
    begin
      FCentralWidget^.get_style_context^.get_background_color(TGtkStateFlags(1 shl (i - 1)), @ARgba);
      with FCentralWidgetRGBA[i] do
      begin
        R := ARgba.red;
        G := ARgba.green;
        B := ARgba.blue;
        Alpha := ARgba.alpha;
      end;
    end;
  end else
  begin
    for i := GTK_STATE_NORMAL to GTK_STATE_INSENSITIVE do
      FCentralWidgetRGBA[i] := FWidgetRGBA[i];
  end;
  FDrawSignal := g_signal_connect_data(GetContainerWidget,'draw', TGCallback(@DrawWidget), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(GetContainerWidget,'scroll-event', TGCallback(@ScrollEvent), Self, nil, G_CONNECT_DEFAULT);

  // must hide all by default ???
  //FWidget^.hide;

  g_signal_connect_data(FWidget,'hide', TGCallback(@WidgetHide), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget,'show', TGCallback(@WidgetShow), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget,'map', TGCallback(@MapWidget), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget,'unmap', TGCallback(@UnMapWidget), Self, nil, G_CONNECT_DEFAULT);
  ConnectSizeAllocateSignal(FWidget);
  if IsDesigning then
  begin
    {$IFDEF GTK3DEBUGDESIGNER}
    writeln('Designer: initializing ',dbgsName(Self),' LCLObj=',dbgsName(LCLobject),' set can focus to false.');
    {$ENDIF}
    gtk_widget_set_can_focus(Widget, False);
    gtk_widget_set_can_focus(GetContainerWidget, False);
  end else
  if Assigned(LCLObject) and (csNoFocus in LCLObject.ControlStyle) then
  begin
    Widget^.set_focus_on_click(False);
    if not LCLObject.TabStop then
    begin
      gtk_widget_set_can_focus(Widget, False);
      gtk_widget_set_can_focus(GetContainerWidget, False);
    end;
  end;
end;

procedure TGtk3Widget.ConnectSizeAllocateSignal(ToWidget:PGtkWidget);
begin
  g_signal_connect_data(ToWidget,'size-allocate',TGCallback(@SizeAllocate), Self, nil, G_CONNECT_DEFAULT);
end;

procedure TGtk3Widget.DeInitializeWidget;
begin

end;

procedure TGtk3Widget.RecreateWidget;
begin

end;

procedure TGtk3Widget.DestroyNotify(AWidget: PGtkWidget);
begin

end;

destructor TGtk3Widget.Destroy;
begin
  // The widget drops its GTK grab itself when it is destroyed, so the stored
  // pointer must not survive it: gtk_grab_remove on a destroyed widget gives
  // "gtk_widget_get_toplevel: assertion 'GTK_IS_WIDGET (widget)' failed" and
  // crashes in gtk_window_group_remove_window.
  if Gtk3WidgetSet.FLCLCaptureWidget = FWidget then
    Gtk3WidgetSet.FLCLCaptureWidget := nil;
  Gtk3WidgetSet.RemoveHandle(Self);
  DestroyWidget;
  inherited Destroy;
end;

procedure TGtk3Widget.Release;
begin
  {$IFDEF GTK3USEDEFERREDRESIZING}
  if Assigned(LCLObject) then
    Gtk3RemoveFromResizeQueue(LCLObject);
  {$ENDIF}
  LCLObject := nil;
  if IsWidgetOk then
    Hide;
  inherited Release;
end;

function TGtk3Widget.CanFocus: Boolean;
begin
  Result := False;
  if IsWidgetOK then
    Result := FWidget^.can_focus or GetContainerWidget^.can_focus;
end;

function TGtk3Widget.GetFocusableByMouse: Boolean;
begin
  Result := FFocusableByMouse;
end;

function TGtk3Widget.getClientOffset: TPoint;
var
  Allocation: TGtkAllocation;
  R: TRect;
begin
  {offset between inner and outer rect of widget.
   It tricky since some widgets have regular offset eg
   Parent (FWidget) = (120,80) Child (FCentralWidget) = (2,2)
   but some are
   Parent (FWidget) = (120,80) Child (FCentralWidget) = (122,82).
   Such widgets are usually those with FCentralWidget^.get_has_window}
  Result := Point(0, 0);
  if Widget <> getContainerWidget then
  begin
    GetContainerWidget^.get_allocation(@Allocation);
    Result.X := Allocation.X;
    Result.Y := Allocation.Y;
  end else
    exit;
  R := getClientBounds;
  Result := Point(Result.x + R.Left, Result.y + R.Top);
end;

function TGtk3Widget.getWidgetPos: TPoint;
var
  Allocation: TGtkAllocation;
begin
  Result := Point(0, 0);
  if IsWidgetOk then
  begin
    FWidget^.get_allocation(@Allocation);
    Result := Point(Allocation.X, Allocation.Y);
  end;
end;

procedure TGtk3Widget.OffsetMousePos(const aGlobalX, aGlobalY: double;
  APoint: PPoint);
begin
  with getClientOffset do
  begin
    dec(APoint^.x, x);
    dec(APoint^.y, y);
  end;
end;

function TGtk3Widget.ClientToScreen(var P: TPoint): boolean;
var
  x,y:integer;
  gw:PGdkWindow;
  tw:PGtkWidget;
begin
  Result := False;
  if not IsWidgetOk then
  begin
    DebugLn('TGtk3Widget.ClientToScreen invalid widget ...');
    exit;
  end;

  // https://stackoverflow.com/questions/2088962/how-do-you-find-the-absolute-position-of-a-gtk-widget-in-a-window
  tw := FWidget^.get_toplevel;
  Result := GetContainerWidget^.translate_coordinates(tw, 0, 0, @x, @y);
  if Result then
  begin
    p.x+=x;
    p.y+=y;
    gw := tw^.get_window;
    if Gtk3SafeWindowOrigin(gw, @x, @y) then
    begin
      p.x+=x;
      p.y+=y;
    end;
  end;
end;

function TGtk3Widget.ScreenToClient(var P: TPoint): Integer;
var
  AGtkWidget: PGtkWidget;
  AWindow: PGdkWindow;
  X, Y: Integer;
  WX, WY: gint;
  AToplevel: PGtkWidget;
  Allocation: TGtkAllocation;
begin
  Result:=-1;
  AGtkWidget := GetContainerWidget;
  if Assigned(AGtkWidget) and Gtk3IsGdkWindow(AGtkWidget^.window) then
  begin
    AWindow := AGtkWidget^.window;
    AGtkWidget^.get_allocation(@Allocation);
    //On Wayland, get_origin on sub-windows gives wrong values for nested widgets
    //both windowed and windowless. Use translate_coordinates to toplevel instead.
    if Gtk3WidgetSet.IsWayland then
    begin
      AToplevel := FWidget^.get_toplevel;
      if Gtk3IsGdkWindow(AToplevel^.get_window) then
      begin
        AGtkWidget^.translate_coordinates(AToplevel, 0, 0, @WX, @WY);
        Gtk3SafeWindowOrigin(AToplevel^.get_window, @X, @Y);
        dec(P.X, X + WX);
        dec(P.Y, Y + WY);
        Result := 0;
        exit;
      end;
    end;
    if not AGtkWidget^.get_has_window and (AGtkWidget^.get_parent <> nil) then
    begin
      Gtk3SafeWindowOrigin(AWindow, @X, @Y);
      P.X := P.X - X - Allocation.x;
      P.Y := P.Y - Y - Allocation.y;
      exit;
    end;
    Gtk3SafeWindowOrigin(AWindow, @X, @Y);
  end else
  if Gtk3IsGdkWindow(fWidget^.window) then
  begin
    AWindow := fWidget^.window;
    Gtk3SafeWindowOrigin(AWindow, @X, @Y);
  end else
  begin
    fWidget^.get_allocation(@Allocation);
    P.X := P.X - X - Allocation.x;
    P.Y := P.Y - Y - Allocation.y;
    exit;
  end;
  dec(P.X, X);
  dec(P.Y, Y);
end;

function TGtk3Widget.DeliverMessage(var Msg; const AIsInputEvent: Boolean
  ): LRESULT;
begin
  Result := LRESULT(AIsInputEvent);
  if LCLObject = nil then
    Exit;
  try
    if LCLObject.HandleAllocated then
    begin
      LCLObject.WindowProc(TLMessage(Msg));
      Result := TLMessage(Msg).Result;
    end;
  except
    Application.HandleException(nil);
  end;
end;

function TGtk3Widget.getClientRect: TRect;
var
  AAlloc: TGtkAllocation;
begin
  Result := LCLObject.BoundsRect;
  if not IsWidgetOK then
    exit;
  if GetContainerWidget^.get_realized then
  begin
    GetContainerWidget^.get_allocation(@AAlloc);
    Result := Rect(AAlloc.x, AAlloc.y, AAlloc.width + AAlloc.x,AAlloc.height + AAlloc.y);
  end else
  if FWidget^.get_realized then
  begin
    FWidget^.get_allocation(@AAlloc);
    Result := Rect(AAlloc.x, AAlloc.y, AAlloc.width + AAlloc.x,AAlloc.height + AAlloc.y);
  end;
  Types.OffsetRect(Result, -Result.Left, -Result.Top);
end;

function TGtk3Widget.getClientBounds: TRect;
var
  AAlloc: TGtkAllocation;
begin
  Result := Rect(0, 0, 0, 0);
  if IsWidgetOk then
  begin
    if FWidget^.get_realized then
    begin
      FWidget^.get_allocation(@AAlloc);
      Result := Rect(AAlloc.x, AAlloc.y, AAlloc.width + AAlloc.x,AAlloc.height + AAlloc.y);
    end else
    if GetContainerWidget^.get_realized then
    begin
      GetContainerWidget^.get_allocation(@AAlloc);
      Result := Rect(AAlloc.x, AAlloc.y, AAlloc.width + AAlloc.x,AAlloc.height + AAlloc.y);
    end;
  end;
end;

procedure TGtk3Widget.SetBounds(ALeft,ATop,AWidth,AHeight:integer);
var
  ARect: TGdkRectangle;
  Alloc: TGtkAllocation;
  CurW, CurH: gint;
  SizeMsg: TLMSize;
  AllocRect: TGdkRectangle;
  PrefMinW, PrefMinH, PrefNat: gint;
begin
  if (Widget=nil) then
    exit;


  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(LCLObject) then
    writeln(Format('SetBounds %s l=%d t=%d w=%d h=%d (LCLObj w=%d h=%d)',
      [dbgsName(LCLObject), ALeft, ATop, AWidth, AHeight,
       LCLObject.Width, LCLObject.Height]));
  {$ENDIF}
  LCLWidth := AWidth;
  LCLHeight := AHeight;
  ARect.x := ALeft;
  ARect.y := ATop;
  ARect.width := AWidth;
  ARect.Height := AHeight;
  with Alloc do
  begin
    x := ALeft;
    y := ATop;
    width := AWidth;
    height := AHeight;
  end;


  BeginUpdate;
  try
    {Only realize if the entire widget hierarchy is rooted at a GtkWindow.
     GTK3 realize walks ancestors recursively; any unanchored ancestor
     (one without a GtkWindow at the root) triggers the assertion
     widget->priv->anchored || GTK_IS_INVISIBLE. Checking get_parent <> nil
     is insufficient because only the root-level anchoring matters.}
    if not Widget^.get_realized and Gtk3IsGtkWindow(Widget^.get_toplevel) then
      Widget^.realize;

    {size_allocate only makes sense on a realized container; calling it on
     an unrealized one triggers internal GTK3 CSS layout with whatever tiny
     garbage allocation GTK assigned, producing size >= 0 assertions.}
    {$IFDEF GTK3DEBUGHEIGHTZERO}
    if (AHeight <= 5) and Assigned(LCLObject) then
      writeln(Format('SetBounds H=%d: %s IsContainer=%s realized=%s mapped=%s child_vis=%s has_win=%s widget_type=%s',
        [AHeight,
         LCLObject.Name + ':' + LCLObject.ClassName,
         BoolToStr(Gtk3IsContainer(Widget), True),
         BoolToStr(Widget^.get_realized, True),
         BoolToStr(Widget^.get_mapped, True),
         BoolToStr(Widget^.get_child_visible, True),
         BoolToStr(Widget^.get_has_window, True),
         g_type_name(Widget^.g_type_instance.g_class^.g_type)]));
    {$ENDIF}
    if Gtk3IsContainer(Widget) and Widget^.get_realized then
    begin
      if (ARect.width = 0) or (ARect.height <= 1) then
      begin
        (*
        Collapse: height<=1 or width=0 means the widget should be hidden.
        We treat h=1 the same as h=0 because LCL's AlignControls often
        allocates a 1px minimum to alBottom controls whose Height was set to 0
        (integer arithmetic leftover), which would otherwise cause GTK to
        inflate the widget to its preferred height (~42px for a TListBox).
        For width=0 with a real height, first call size_allocate while still
        mapped so that PanelLayoutSizeAllocate fires and collapses the
        GtkLayout bin_window to 0 width - prevents paint artifacts when a
        splitter is dragged to the left edge leaving a 0-wide panel visible.
        *)
        if (ARect.width = 0) and (ARect.height > 1) then
          Widget^.size_allocate(@ARect);
        {$IFDEF GTK3DEBUGHEIGHTZERO}
        if Assigned(LCLObject) then
          writeln(Format('SetBounds W=%d H=%d: calling set_child_visible(False) for %s (was child_vis=%s)',
            [ARect.width, ARect.height,
             LCLObject.Name + ':' + LCLObject.ClassName,
             BoolToStr(Widget^.get_child_visible, True)]));
        {$ENDIF}
        Widget^.set_child_visible(False);
        {$IFDEF GTK3DEBUGHEIGHTZERO}
        if Assigned(LCLObject) then
          writeln(Format('SetBounds W=%d H=%d: after set_child_visible(False): mapped=%s',
            [ARect.width, ARect.height, BoolToStr(Widget^.get_mapped, True)]));
        {$ENDIF}
      end
      else
      begin
        //Normal allocation, width>=1 and height>=2. Restore child visibility
        //if it was suppressed by a prior collapse, then allocate.
        //Always restore child visibility on positive allocation.
        //get_child_visible returns True on unrealized widgets even if False was
        //queued, so the guard misses the restore after startup-layout replay.
        {$IFDEF GTK3DEBUGHEIGHTZERO}
        if Assigned(LCLObject) then
          writeln(Format('SetBounds W>0 H>1: restoring set_child_visible(True) for %s w=%d h=%d (was=%s)',
            [LCLObject.Name + ':' + LCLObject.ClassName, AWidth, AHeight,
             BoolToStr(Widget^.get_child_visible, True)]));
        {$ENDIF}
        Widget^.set_child_visible(True);
        Widget^.size_allocate(@ARect);
      end;
    end
    {$IFDEF GTK3DEBUGHEIGHTZERO}
    else if (AHeight <= 1) and Assigned(LCLObject) then
      writeln(Format('SetBounds H=%d: SKIPPED set_child_visible (IsContainer=%s realized=%s)',
        [AHeight, BoolToStr(Gtk3IsContainer(Widget), True), BoolToStr(Widget^.get_realized, True)]))
    {$ENDIF}
    ;

    if Widget^.get_visible then
    begin
      AllocRect := ARect;
      if (AllocRect.width > 0) and (AllocRect.height > 0) and
         ((AllocRect.width < 32) or (AllocRect.height < 32)) then
      begin
        PrefMinW := 0;
        PrefMinH := 0;
        PrefNat := 0;
        Widget^.get_preferred_width(@PrefMinW, @PrefNat);
        Widget^.get_preferred_height(@PrefMinH, @PrefNat);
        if PrefMinW > AllocRect.width then
          AllocRect.width := PrefMinW;
        if PrefMinH > AllocRect.height then
          AllocRect.height := PrefMinH;
      end;
      Widget^.size_allocate(@AllocRect);
    end
    else
    if Widget^.is_toplevel then
      Widget^.set_allocation(@Alloc);

    Widget^.get_size_request(@CurW, @CurH);
    if (CurW <> AWidth) or (CurH <> AHeight) then
    begin
      {$IFDEF GTK3DEBUGHEIGHTZERO}
      if (AHeight = 0) and Assigned(LCLObject) then
        writeln(Format('SetBounds H=0: set_size_request(%d,%d) for %s',
          [AWidth, AHeight, LCLObject.Name + ':' + LCLObject.ClassName]));
      {$ENDIF}
      Widget^.set_size_request(AWidth, AHeight);
    end;
    Move(ALeft, ATop);

    Widget^.queue_resize;
    if Gtk3IsWidget(PGObject(Widget^.get_parent)) then
      Widget^.get_parent^.queue_resize;

    if Assigned(LCLObject) and (csDesigning in LCLObject.ComponentState) and
       Widget^.get_realized then
    begin
      Widget^.get_preferred_width(@CurW, @CurH);
      if LCLWidth < CurW then
      begin
        LCLWidth := CurW;
        FillChar(SizeMsg{%H-}, SizeOf(SizeMsg), 0);
        SizeMsg.Msg := LM_SIZE;
        SizeMsg.SizeType := SIZE_RESTORED;
        SizeMsg.Width := LCLWidth;
        SizeMsg.Height := LCLHeight;
        DeliverMessage(TLMessage(SizeMsg));
      end;
      Widget^.get_preferred_height(@CurW, @CurH);
      if LCLHeight < CurW then
      begin
        LCLHeight := CurW;
        FillChar(SizeMsg{%H-}, SizeOf(SizeMsg), 0);
        SizeMsg.Msg := LM_SIZE;
        SizeMsg.SizeType := SIZE_RESTORED;
        SizeMsg.Width := LCLWidth;
        SizeMsg.Height := LCLHeight;
        DeliverMessage(TLMessage(SizeMsg));
      end;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TGtk3Widget.SetLclFont(const AFont:TFont);
var
  AGtkFont: PPangoFontDescription;
  APangoStyle: TPangoStyle;
  Family: String;
  Stretch: TPangoStretch;
  Weight: TPangoWeight;
begin
  if not IsWidgetOk then exit;
  if IsFontNameDefault(AFont.Name) then
  begin
    AGtkFont := Self.Font;
    Stretch := PANGO_STRETCH_NORMAL;
    Weight := PANGO_WEIGHT_NORMAL;
  end else
  begin
    Family := AFont.Name;
    ExtractPangoFontFaceSuffixes(Family, Stretch, Weight);
    AGtkFont := TPangoFontDescription.new;
    AGtkFont^.set_family(PgChar(Family));
  end;

  AGtkFont^.set_stretch(Stretch);

  if AFont.Size <> 0 then
    AGtkFont^.set_size(Abs(AFont.Size) * PANGO_SCALE);

  if (fsBold in AFont.Style) and (Weight < PANGO_WEIGHT_SEMIBOLD) then
    // bold is specified by the fsBold flag only
    AGtkFont^.set_weight(PANGO_WEIGHT_BOLD)
  else
    AGtkFont^.set_weight(Weight);

  if fsItalic in AFont.Style then
    APangoStyle := PANGO_STYLE_ITALIC
  else
    APangoStyle := PANGO_STYLE_NORMAL;
  AGtkFont^.set_style(APangoStyle);

  Font := AGtkFont;
  if not IsFontNameDefault(AFont.Name) then
    pango_font_description_free(AGtkFont);
  FontColor := AFont.Color;
end;

procedure TGtk3Widget.SetWindowShape(AShape: PGdkPixBuf; AWindow: PGdkWindow);
var
  imageSurface: Pcairo_surface_t;
  ARegion: Pcairo_region_t;
  ACairoRect: Tcairo_rectangle_int_t;
  AlphaShape: PGdkPixbuf;
begin
  if (AWindow = nil) or not Gtk3IsGdkWindow(AWindow) then
    exit;
  if AShape = nil then
  begin
    ACairoRect.x := 0;
    ACairoRect.y := 0;
    ACairoRect.width := AWindow^.get_width;
    ACairoRect.height := AWindow^.get_height;
    ARegion := cairo_region_create_rectangle(@ACairoRect);
    gdk_window_shape_combine_region(AWindow, ARegion, 0, 0);
    cairo_region_destroy(ARegion);
  end else
  begin
    // The shape is a monochrome mask (LCL convention: white = visible/mask color,
    // black = transparent), stored as a fully opaque ARGB pixbuf. Make the black
    // pixels transparent, then gdk_cairo_region_create_from_surface gives the
    // region covering the white (visible) pixels.
    AlphaShape := AShape^.add_alpha(True{substitute_color}, 0, 0, 0);
    //TODO: check on scaled displays.
    imageSurface := gdk_cairo_surface_create_from_pixbuf(AlphaShape, 1, AWindow);
    ARegion := gdk_cairo_region_create_from_surface(imageSurface);
    gdk_window_shape_combine_region(AWindow, ARegion, 0, 0);
    cairo_region_destroy(ARegion);
    cairo_surface_destroy(imageSurface);
    AlphaShape^.unref;
  end;
end;

function TGtk3Widget.GetContainerWidget: PGtkWidget;
begin
  if Assigned(FCentralWidget) then
    Result := FCentralWidget
  else
    Result := FWidget;
end;

function TGtk3Widget.GetPosition(out APoint: TPoint): Boolean;
var
  GdkWindow: PGdkWindow;
  GtkLeft, GtkTop: GInt;
  Alloc:TGtkAllocation;
  prnt:TGtk3Widget;
  wtype:TGType;
begin
  Result := False;
  APoint := Point(0, 0);
  fWidget^.get_allocation(@Alloc);
  if (alloc.X=-1) and (alloc.Y=-1) and (alloc.height=1) and (alloc.width=1) then
  // default allocation
  else
  begin
    APoint.X:=alloc.X;
    APoint.Y:=alloc.Y;
  end;

  prnt:=self.GetParent; // TGtk3Widget
  if (prnt<>nil) then
  begin
    wtype:=prnt.getType; // parent widget type
    if (wtype<>gtk_fixed_get_type()) and
       not Gtk3IsLayout(PGObject(prnt.GetContainerWidget)) then
    begin
      // widget is not on a normal client area. e.g. TPage
      Apoint.X:=0;
      APoint.Y:=0;
      Result:=true;
    end
    else
    if (wtype=gtk_fixed_get_type()) and
       prnt.Widget^.get_has_window then
    begin
      // widget on a fixed, but fixed w/o window
      prnt.Widget^.get_allocation(@alloc);
      Dec(Apoint.X, alloc.x);
      Dec(APoint.Y, alloc.y);
      Result:=true;
    end;
  end;

  if Gtk3IsGtkWindow(PGObject(fWidget)) then
  begin
    GdkWindow:=Self.Widget^.window;
    if (GdkWindow<>nil) and (Self.FWidget^.get_mapped) then
    begin
      // window is mapped = window manager has put the window somewhere
      Gtk3SafeWindowRootOrigin(GdkWindow, @GtkLeft, @GtkTop);
      APoint.X := GtkLeft;
      APoint.Y := GtkTop;
      Result:=true;
    end else
    begin
      // the gtk has not yet put the window to the final position
      // => the gtk/gdk position is not reliable
      // => use the LCL coords
      Apoint.X:=LCLObject.Left;
      Apoint.Y:=LCLObject.Top;
      Result:=true;
    end;
    //DebugLn(['TGtk3WidgetSet.GetWindowRelativePosition ',GetWidgetDebugReport(aWidget),' Left=',Left,' Top=',Top,' GdkWindow=',GdkWindow<>nil]);
  end;
  //DebugLn(['TGtk3WidgetSet.GetWindowRelativePosition ',GetWidgetDebugReport(aWidget),' Left=',Left,' Top=',Top]);
end;

procedure TGtk3Widget.Hide;
{$IFDEF GTK3DEBUGSIZE}
var
  Alloc: TGtkAllocation;
{$ENDIF}
begin
  if Assigned(FWidget) then
  begin
    {$IFDEF GTK3DEBUGSIZE}
    if Assigned(LCLObject) then
    begin
      FWidget^.get_allocation(@Alloc);
      DebugLn(Format('TGtk3Widget.Hide %s alloc=%dx%d at (%d,%d) mapped=%s',
        [dbgsName(LCLObject), Alloc.width, Alloc.height, Alloc.x, Alloc.y,
         BoolToStr(FWidget^.get_mapped, True)]));
    end;
    {$ENDIF}
    FWidget^.hide;
  end;
end;

function TGtk3Widget.getParent: TGtk3Widget;
begin
  Result := Gtk3WidgetFromGtkWidget(Widget^.get_parent);
end;

function TGtk3Widget.GetWindow: PGdkWindow;
begin
  Result := FWidget^.window;
end;

procedure TGtk3Widget.Move(ALeft, ATop: Integer);
var
  AParent: TGtk3Widget;
  XOffset, YOffset: Integer;
  aWindow: PGdkWindow;
  GtkLeft, GtkTop: integer;
begin
  AParent := getParent;
  if (AParent <> nil) then
  begin
    XOffset := 0;
    YOffset := 0;
    if (wtContainer in AParent.WidgetType) then
    begin
      //GtkFixed: GTK coords = LCL coords - no bin-window offset.
      if (ALeft = LCLLeft) and (ATop = LCLTop) then
        Exit;
      LCLLeft := ALeft;
      LCLTop := ATop;
      PGtkFixed(AParent.GetContainerWidget)^.move(FWidget, ALeft, ATop);
    end else
    if (wtLayout in AParent.WidgetType) then
    begin
      if Assigned(AParent.LCLObject) and
         (AParent.LCLObject is TCustomForm) and
         TCustomForm(AParent.LCLObject).AutoScroll then
      begin
        GtkLeft := ALeft;
        GtkTop := ATop;

        if (GtkLeft = LCLLeft) and (GtkTop = LCLTop) then
          exit;

        LCLLeft := GtkLeft;
        LCLTop := GtkTop;

        PGtkLayout(AParent.GetContainerWidget)^.move(FWidget, GtkLeft, GtkTop);
      end else
      begin
        aWindow := PGtkLayout(AParent.GetContainerWidget)^.get_bin_window;

        if Gtk3IsGdkWindow(aWindow) then
          aWindow^.get_position(@XOffset, @YOffset);

        GtkLeft := ALeft - XOffset;
        GtkTop := ATop - YOffset;

        //Compare actual GTK coordinates so scroll-offset changes are not missed.
        if (GtkLeft = LCLLeft) and (GtkTop = LCLTop) then
          exit;

        LCLLeft := GtkLeft;
        LCLTop := GtkTop;

        PGtkLayout(AParent.GetContainerWidget)^.move(FWidget, GtkLeft, GtkTop);
      end;
    end;
  end;
end;

procedure TGtk3Widget.Activate;
begin
  if IsWidgetOK then
  begin
    if not FWidget^.visible then
      exit;
    if Gtk3IsGdkWindow(FWidget^.window) then
      FWidget^.window^.raise_
    else
    begin
      FWidget^.get_parent_window^.raise_;
    end;
    if FWidget^.can_focus then
      FWidget^.grab_focus;
  end;
end;

procedure TGtk3Widget.preferredSize(var PreferredWidth,
  PreferredHeight: integer; WithThemeSpace: Boolean);
var
  AMinH: gint;
  AMinW: gint;
  ASaveReqW, ASaveReqH: gint;
  AWidget:PGtkWidget;
  {$IFDEF GTK3DEBUGPREFERREDSIZE}
  ABorder: TGtkBorder;
  {$ENDIF}
begin
  if IsWidgetOK then
  begin
    if [wtComboBox] * WidgetType <> [] then
      AWidget := Widget
    else if ([wtScrollingWin] * WidgetType <> []) and
            ([wtWindow, wtDialog, wtHintWindow] * WidgetType = []) and
            (Widget <> getContainerWidget) and
            not (LCLObject is TCustomForm) then
      AWidget := Widget
    else
      AWidget := getContainerWidget;
    {$IFDEF GTK3DEBUGPREFERREDSIZE}
     AWidget^.get_size_request(@AMinW, @AMinH);
     DebugLn('>',dbgsName(LCLObject),'.preferredSize W=',dbgs(PreferredWidth),' H=',dbgs(PreferredHeight),' WithThemeSpace ',dbgs(WithThemeSpace),' AMinW=',dbgs(AMinW),' AMinH=',dbgs(AMinH));
    {$ENDIF}
    ASaveReqW := -1;
    ASaveReqH := -1;
    AWidget^.get_size_request(@ASaveReqW, @ASaveReqH);
    AWidget^.set_size_request(-1, -1);
    AWidget^.get_preferred_height(@AMinH, @PreferredHeight);
    AWidget^.get_preferred_width(@AMinW, @PreferredWidth);
    AWidget^.set_size_request(ASaveReqW, ASaveReqH);
    {$IFDEF GTK3DEBUGPREFERREDSIZE}
    if WithThemeSpace then
    begin
      AWidget^.get_style_context^.get_margin(GTK_STATE_FLAG_NORMAL, @ABorder);
      with ABorder do
        DebugLn('BorderSpaces ',Format('L %d T %d R %d B %d',[Left, Top, Right, Bottom]));
      AWidget^.get_style_context^.get_padding(GTK_STATE_FLAG_NORMAL, @ABorder);
      with ABorder do
        DebugLn('Padding ',Format('L %d T %d R %d B %d',[Left, Top, Right, Bottom]));
    end;
    DebugLn('<',dbgsName(LCLObject),'.preferredSize W=',dbgs(PreferredWidth),' H=',dbgs(PreferredHeight),' WithThemeSpace ',dbgs(WithThemeSpace),' AMinH=',dbgs(AMinH),' AMinW=',dbgs(AMinW));
    {$ENDIF}
    if [wtComboBox] * WidgetType <> [] then
    begin
      PreferredWidth := 0;
    end;
  end;
end;

function TGtk3Widget.PaintWidget: PGtkWidget;
begin
  Result := GetContainerWidget;
  if Result = nil then
    Result := FWidget;
end;

function TGtk3Widget.PaintWindow: PGdkWindow;
var
  W: PGtkWidget;
begin
  Result := nil;

  W := PaintWidget;
  if W = nil then
    exit;

  if not W^.get_realized then
    exit;

  if Gtk3IsLayout(W) then
    Result := PGtkLayout(W)^.get_bin_window
  else
    Result := W^.get_window;

  if not Gtk3IsGdkWindow(Result) then
    Result := nil;
end;

procedure TGtk3Widget.Repaint(const ARect: PRect);
var
  W: PGtkWidget;
  Win: PGdkWindow;
  R: TGdkRectangle;
  X, Y, Wd, Hd: Integer;
begin
  if not IsWidgetOK then
    exit;

  W := PaintWidget;
  if W = nil then
    exit;

  if not W^.get_realized or not W^.get_mapped then
    exit;

  if ARect <> nil then
  begin
    X := ARect^.Left;
    Y := ARect^.Top;
    Wd := ARect^.Right - ARect^.Left;
    Hd := ARect^.Bottom - ARect^.Top;

    if (Wd <= 0) or (Hd <= 0) then
      exit;

    W^.queue_draw_area(X, Y, Wd, Hd);
  end else
    W^.queue_draw;

  Win := PaintWindow;
  if Gtk3IsGdkWindow(Win) then
  begin
    if ARect <> nil then
    begin
      R.x := X;
      R.y := Y;
      R.width := Wd;
      R.height := Hd;
      gdk_window_invalidate_rect(Win, @R, True);
    end;
    gdk_window_process_updates(Win, True);
    gdk_display_flush(gdk_window_get_display(Win));
  end;
  //process only small amount of events, so our repaint triggers on time.
  if not (Assigned(DragManager) and DragManager.IsDragging) then
    while g_main_context_iteration(g_main_context_default(), False) do
      break;
end;

procedure TGtk3Widget.SetCursor(ACursor: HCURSOR);
var
  LCursor: HCURSOR;
  LCursorIsDefault: Boolean;
begin
  if IsWidgetOk then
  begin
    if ACursor = 0 then
      LCursor := 0
    else
      LCursor := HCURSOR(TGtk3Cursor(ACursor).Handle);
    LCursorIsDefault := ACursor = Screen.Cursors[crDefault];
    if (wtLayout in WidgetType) and Gtk3IsLayout(GetContainerWidget)
      and Gtk3IsGdkWindow(PGtkLayout(GetContainerWidget)^.get_bin_window) then
    begin
      SetWindowCursor(PGtkLayout(GetContainerWidget)^.get_bin_window, LCursor, False, LCursorIsDefault);
      if GetContainerWidget^.get_has_window and
         Gtk3IsGdkWindow(GetContainerWidget^.window) then
        SetWindowCursor(GetContainerWidget^.window, LCursor, False, LCursorIsDefault);
      if (Widget <> GetContainerWidget) and Widget^.get_has_window and
         Gtk3IsGdkWindow(Widget^.window) then
        SetWindowCursor(Widget^.window, LCursor, False, LCursorIsDefault);
    end else
    if GetContainerWidget^.get_has_window and Gtk3IsGdkWindow(GetContainerWidget^.window) then
      SetWindowCursor(GetContainerWidget^.window, LCursor, False, LCursorIsDefault)
    else
    if Widget^.get_has_window and Gtk3IsGdkWindow(Widget^.window) then
      SetWindowCursor(Widget^.window, LCursor, False, LCursorIsDefault)
    else // fallback for window-less widgets
    if Assigned(self.getParent) then
      Self.getParent.SetCursor(ACursor);
  end;
end;

function Gtk3HasActiveMappedToplevel: Boolean;
var
  AList, L: PGList;
  AWin: PGtkWidget;
begin
  Result := False;
  AList := gtk_window_list_toplevels;
  L := AList;
  while L <> nil do
  begin
    AWin := PGtkWidget(L^.data);
    if Gtk3IsGtkWindow(AWin) and AWin^.get_mapped and PGtkWindow(AWin)^.is_active then
    begin
      Result := True;
      break;
    end;
    L := L^.next;
  end;
  if AList <> nil then
    g_list_free(AList);
end;

procedure TGtk3Widget.SetFocus;
var
  TopLevel: PGtkWidget;
  FocusWidget: PGtkWidget;
  TopWidget: TGtk3Widget;
  AMsg: TLMessage;
  AMsgAct: TLMActivate;
  APopupForm: TCustomForm;
  ACaret: TGtk3Caret;
begin
  TopLevel := FWidget^.get_toplevel;
  if Gtk3IsGtkWindow(TopLevel) and TopLevel^.get_mapped
  and not PGtkWindow(TopLevel)^.is_active then
  begin
    TopWidget := TGtk3Widget(HwndFromGtkWidget(TopLevel));
    if (TopWidget is TGtk3Window) and Assigned(TopWidget.LCLObject)
    and (TopWidget.LCLObject is TCustomForm)
    and not (wwiActivating in TGtk3Window(TopWidget).FStateFlags)
    and (Gtk3WidgetSet.MsgActivationLevel = 0) then
    begin
      TGtk3Window(TopWidget).Activate;
    end;
  end;

  if Gtk3WidgetSet.IsWayland and Assigned(LCLObject) and
    Gtk3IsGtkWindow(TopLevel) and TopLevel^.get_mapped and
    (Gtk3WidgetSet.MsgActivationLevel = 0) then
  begin
    TopWidget := TGtk3Widget(HwndFromGtkWidget(TopLevel));
    if (TopWidget is TGtk3Window) and Assigned(TopWidget.LCLObject) and
      (TopWidget.LCLObject is TCustomForm) and
      Assigned(Screen.FocusedForm) and
      (Screen.FocusedForm <> TopWidget.LCLObject) and
      Screen.FocusedForm.HandleAllocated and
      Gtk3IsGtkWindow(TGtk3Widget(Screen.FocusedForm.Handle).Widget) and
      (PGtkWindow(TGtk3Widget(Screen.FocusedForm.Handle).Widget)^.get_window_type = GTK_WINDOW_POPUP) then
    begin
      APopupForm := Screen.FocusedForm;
      Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel + 1;
      try
        if not TCustomForm(TopWidget.LCLObject).Active then
        begin
          FillChar(AMsgAct{%H-}, SizeOf(AMsgAct), 0);
          AMsgAct.Msg := LM_ACTIVATE;
          AMsgAct.Active := WA_ACTIVE;
          AMsgAct.ActiveWindow := HWND(TopWidget.LCLObject.Handle);
          TopWidget.DeliverMessage(AMsgAct);
        end;
        FillChar(AMsg{%H-}, SizeOf(AMsg), 0);
        AMsg.Msg := LM_SETFOCUS;
        DeliverMessage(AMsg);
        if HasCaret then
        begin
          ACaret := TGtk3Caret(g_object_get_data(PGObject(getContainerWidget),'gtk3-caret'));
          if Assigned(ACaret) then
            ACaret.FocusChanged(True);
        end;
        if Assigned(APopupForm) and (Screen.FocusedForm <> APopupForm) and
          APopupForm.HandleAllocated and APopupForm.Active then
        begin
          FillChar(AMsgAct{%H-}, SizeOf(AMsgAct), 0);
          AMsgAct.Msg := LM_ACTIVATE;
          AMsgAct.Active := WA_INACTIVE;
          AMsgAct.ActiveWindow := HWND(TopWidget.LCLObject.Handle);
          TGtk3Widget(APopupForm.Handle).DeliverMessage(AMsgAct);
        end;
      finally
        Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel - 1;
      end;
    end;
  end;

  if Assigned(LCLObject) and (Gtk3WidgetSet.MsgActivationLevel = 0) and
    Assigned(Application) and Application.Active and
    Gtk3IsGtkWindow(TopLevel) and TopLevel^.get_mapped and
    not PGtkWindow(TopLevel)^.is_active and
    not Gtk3HasActiveMappedToplevel then
  begin
    TopWidget := TGtk3Widget(HwndFromGtkWidget(TopLevel));
    if (TopWidget is TGtk3Window) and Assigned(TopWidget.LCLObject) and
      (TopWidget.LCLObject is TCustomForm) and
      TGtk3Window(TopWidget).FWasActive and
      not (wwiActivating in TGtk3Window(TopWidget).FStateFlags) then
    begin
      Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel + 1;
      try
        if not TCustomForm(TopWidget.LCLObject).Active then
        begin
          FillChar(AMsgAct{%H-}, SizeOf(AMsgAct), 0);
          AMsgAct.Msg := LM_ACTIVATE;
          AMsgAct.Active := WA_ACTIVE;
          AMsgAct.ActiveWindow := HWND(TopWidget.LCLObject.Handle);
          Include(TGtk3Window(TopWidget).FStateFlags, wwiActivating);
          try
            TopWidget.DeliverMessage(AMsgAct);
          finally
            Exclude(TGtk3Window(TopWidget).FStateFlags, wwiActivating);
          end;
        end;
        FillChar(AMsg{%H-}, SizeOf(AMsg), 0);
        AMsg.Msg := LM_SETFOCUS;
        DeliverMessage(AMsg);
        if HasCaret then
        begin
          ACaret := TGtk3Caret(g_object_get_data(PGObject(getContainerWidget),'gtk3-caret'));
          if Assigned(ACaret) then
            ACaret.FocusChanged(True);
        end;
      finally
        Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel - 1;
      end;
    end;
  end;

  if GetContainerWidget^.can_focus and GetContainerWidget^.get_mapped then
    GetContainerWidget^.grab_focus
  else
  if FWidget^.can_focus and FWidget^.get_mapped then
    FWidget^.grab_focus
  else
  begin
    TopLevel := FWidget^.get_toplevel;
    if Gtk3IsGtkWindow(TopLevel) and not TopLevel^.get_mapped then
    begin
      if GetContainerWidget^.can_focus then
        FocusWidget := GetContainerWidget
      else
      if FWidget^.can_focus then
        FocusWidget := FWidget
      else
        FocusWidget := nil;
      if FocusWidget <> nil then
        PGtkWindow(TopLevel)^.set_focus(FocusWidget);
    end else
    if GetContainerWidget^.get_mapped then
    begin
      g_object_set_data(GetContainerWidget, 'lcl-setfocus-descend', Pointer(1));
      try
        GetContainerWidget^.child_focus(GTK_DIR_TAB_FORWARD);
      finally
        g_object_set_data(GetContainerWidget, 'lcl-setfocus-descend', nil);
      end;
    end;
  end;
end;

procedure TGtk3Widget.SetParent(AParent: TGtk3Widget; const ALeft, ATop: Integer
  );
begin
  if FWidget=nil then exit;;
  if wtLayout in AParent.WidgetType then
    PGtkLayout(AParent.GetContainerWidget)^.put(FWidget, ALeft, ATop)
  else
  if wtContainer in AParent.WidgetType then
    PGtkFixed(AParent.GetContainerWidget)^.put(FWidget, ALeft, ATop)
  else
  if wtNotebook in AParent.WidgetType then
    // do nothing !
  else
  if Gtk3IsContainer(AParent.GetContainerWidget) then
    FWidget^.set_parent(AParent.GetContainerWidget)
  else
    raise EInvalidOperation.CreateFmt(
      '%s cannot host child %s on GTK3 (not a GtkContainer)',
      [BoolToStr(Assigned(AParent.LCLObject), AParent.LCLObject.ClassName, '<nil>'),
       BoolToStr(Assigned(LCLObject), LCLObject.ClassName, '<nil>')]);
  if Assigned(LCLObject) and not LCLObject.Visible then
    FWidget^.set_visible(False);
end;

procedure TGtk3Widget.Show;
{$IFDEF GTK3DEBUGSIZE}
var
  Alloc: TGtkAllocation;
{$ENDIF}
begin
  if IsValidHandle then
  begin
    {$IFDEF GTK3DEBUGSIZE}
    if Assigned(LCLObject) then
    begin
      FWidget^.get_allocation(@Alloc);
      DebugLn(Format('TGtk3Widget.Show %s alloc=%dx%d at (%d,%d) realized=%s mapped=%s',
        [dbgsName(LCLObject), Alloc.width, Alloc.height, Alloc.x, Alloc.y,
         BoolToStr(FWidget^.get_realized, True),
         BoolToStr(FWidget^.get_mapped, True)]));
    end;
    {$ENDIF}
    FWidget^.show;
  end;
end;

procedure TGtk3Widget.ShowAll;
begin
  if IsValidHandle then
    FWidget^.show_all;
end;

procedure TGtk3Widget.Update(ARect: PRect);
var
  W: PGtkWidget;
  X, Y, Wd, Hd: Integer;
begin

  if not IsWidgetOK then
    exit;

  W := PaintWidget;
  if W = nil then
    exit;

  if not W^.get_realized then
    exit;

  if ARect <> nil then
  begin
    X := ARect^.Left;
    Y := ARect^.Top;
    Wd := ARect^.Right - ARect^.Left;
    Hd := ARect^.Bottom - ARect^.Top;

    if (Wd <= 0) or (Hd <= 0) then
      exit;

    W^.queue_draw_area(X, Y, Wd, Hd);
  end else
    W^.queue_draw;
end;

const
  //shade(@theme_bg_color, factor) — GTK3 re-evaluates this on every theme change,
  //so bevel colors always match the active theme. factor<1=darker, factor>1=lighter.
  Gtk3StatusBarBevelCSS =
    'label.statusbar-bevel-lowered {' +
    '  border-width: 1px; border-style: solid;' +
    '  border-top-color: shade(@theme_bg_color, 0.65);' +
    '  border-left-color: shade(@theme_bg_color, 0.65);' +
    '  border-bottom-color: shade(@theme_bg_color, 1.4);' +
    '  border-right-color: shade(@theme_bg_color, 1.4); }' +
    'label.statusbar-bevel-raised {' +
    '  border-width: 1px; border-style: solid;' +
    '  border-top-color: shade(@theme_bg_color, 1.4);' +
    '  border-left-color: shade(@theme_bg_color, 1.4);' +
    '  border-bottom-color: shade(@theme_bg_color, 0.65);' +
    '  border-right-color: shade(@theme_bg_color, 0.65); }';

var
  Gtk3StatusBarBevelProviderInstalled: Boolean = False;

{ TGtk3StatusBarPanel }

function TGtk3StatusBarPanel.GetPanelText: string;
begin
  Result := '';
  if Assigned(FLabel) then
    Result := StrPas(gtk_label_get_text(FLabel));
end;

function TGtk3StatusBarPanel.GetPanelWidth: integer;
begin
  Result := 0;
  if Assigned(FLabel) then
  begin
    Result := gtk_widget_get_allocated_width(FLabel);
  end;
end;

procedure TGtk3StatusBarPanel.SetPanelText(AValue: string);
begin
  gtk_label_set_text(FLabel,PgChar(AValue));
end;

procedure TGtk3StatusBarPanel.SetPanelWidth(AValue: integer);
begin
  gtk_widget_set_size_request(FLabel, AValue, -1);
end;

constructor TGtk3StatusBarPanel.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
end;

destructor TGtk3StatusBarPanel.Destroy;
begin
  if Assigned(FLabel) then
  begin
    gtk_widget_hide(FLabel);
    FLabel^.destroy_;
    FLabel := nil;
  end;
  inherited Destroy;
end;

{ TGtk3StatusBarPanels }

function TGtk3StatusBarPanels.GetPanel(AIndex: integer): TGtk3StatusBarPanel;
begin
  Result := Items[AIndex] as TGtk3StatusBarPanel;
end;

constructor TGtk3StatusBarPanels.Create(AStatusBar: TGtk3Widget);
begin
  inherited Create(TGtk3StatusBarPanel);
  FStatusBar := AStatusBar;
end;

function TGtk3StatusBarPanels.Add: TGtk3StatusBarPanel;
begin
  Result := inherited Add as TGtk3StatusBarPanel;
end;

function TGtk3StatusBarPanels.AddPanel(APanel: TStatusPanel; ABox: PGtkBox
  ): TGtk3StatusBarPanel;
begin
  Result := Self.Add;
  Result.FLabel := gtk_label_new(PgChar(APanel.Text));
  case APanel.Bevel of
    pbLowered: gtk_style_context_add_class(
      gtk_widget_get_style_context(Result.FLabel), 'statusbar-bevel-lowered');
    pbRaised: gtk_style_context_add_class(
      gtk_widget_get_style_context(Result.FLabel), 'statusbar-bevel-raised');
  end;

  if APanel.Width > 0 then
    Result.FLabel^.set_size_request(APanel.Width, -1);

  case APanel.Alignment of
    taCenter: Result.FLabel^.set_xalign(0.5);
    taRightJustify: Result.FLabel^.set_xalign(1.0);
  else
    Result.FLabel^.set_xalign(0.0);
  end;
  Result.FLabel^.set_ellipsize(PANGO_ELLIPSIZE_END);
  Result.FLabel^.set_max_width_chars(1);
  Result.FLabel^.set_line_wrap(False);
  gtk_widget_set_halign(Result.FLabel, GTK_ALIGN_FILL);
  gtk_widget_set_valign(Result.FLabel, GTK_ALIGN_CENTER);
  Result.FLabel^.set_hexpand(False);
  TGtk3StatusBar(FStatusBar).ConnectPanelEvents(Result.FLabel, Self.Count - 1);
  gtk_box_pack_start(ABox, Result.FLabel, False, False, 2);
  if APanel.Width > 0 then
    Result.FLabel^.show
  else
    Result.FLabel^.hide;
end;

{ TGtk3StatusBar }

function TGtk3StatusBar.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AContext: PGtkStyleContext;
  i: Integer;
begin
  Result := inherited CreateWidget(Params);
  //GtkHBox inside GtkLayout for panel label packing.
  //NOT set as FCentralWidget so WidgetEvent is not connected to it,
  //all mouse handling is at the GtkLayout (FWidget) level only.
  FBox := TGtkHBox.new(GTK_ORIENTATION_HORIZONTAL, 1);
  PGtkBox(FBox)^.set_homogeneous(False);
  gtk_layout_put(PGtkLayout(Result), FBox, 0, 0);
  AContext := gtk_widget_get_style_context(FBox);
  gtk_style_context_add_class(AContext, 'statusbar');
  FBox^.show;
  FPanels := TGtk3StatusBarPanels.Create(Self);
  if TStatusBar(LCLObject).SimplePanel then
  begin
    FSimplePanel := TGtkLabel.New(nil);
    gtk_widget_set_halign(FSimplePanel, GTK_ALIGN_START);
    gtk_widget_set_hexpand(FSimplePanel, True);
    FSimplePanel^.set_ellipsize(PANGO_ELLIPSIZE_END);
    ConnectPanelEvents(FSimplePanel, -1);
    gtk_box_pack_start(PGtkBox(FBox), FSimplePanel, True, True, 0);
    FSimplePanel^.show;
  end else
  begin
    for i := 0 to TStatusBar(LCLObject).Panels.Count - 1 do
      FPanels.AddPanel(TStatusBar(LCLObject).Panels[i], PGtkBox(FBox));
    FixLastPanelExpand;
  end;
end;

destructor TGtk3StatusBar.Destroy;
begin
  if Assigned(FPanels) then
    FPanels.Free;
  inherited Destroy;
end;

function TGtk3StatusBar.getClientOffset: TPoint;
begin
  Result := Point(0, 0);
end;

function TGtk3StatusBar.GetBox: PGtkWidget;
begin
  Result := FBox;
end;

procedure TGtk3StatusBar.InitializeWidget;
var
  AProvider: PGtkCssProvider;
begin
  inherited InitializeWidget;
  // Register bevel CSS once per process so label.statusbar-bevel-* classes work.
  if not Gtk3StatusBarBevelProviderInstalled then
  begin
    AProvider := gtk_css_provider_new;
    gtk_css_provider_load_from_data(AProvider, Gtk3StatusBarBevelCSS, -1, nil);
    gtk_style_context_add_provider_for_screen(gdk_screen_get_default,
      PGtkStyleProvider(AProvider), GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
    g_object_unref(AProvider);
    Gtk3StatusBarBevelProviderInstalled := True;
  end;
  // Keep FBox (GtkHBox inside GtkLayout) sized to fill the layout on resize.
  g_signal_connect_data(PGObject(FWidget), 'size-allocate',
    TGCallback(@StatusBarLayoutSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
end;

class function TGtk3StatusBar.StatusBarPanelDraw(AWidget: PGtkWidget;
  ACairo: PCairo_t; AData: GPointer): GBoolean; cdecl;
var
  AStatusBar: TGtk3StatusBar;
  LCLBar: TStatusBar;
  APanelIndex: Integer;
  Alloc: TGtkAllocation;
  Msg: TLMDrawItems;
  AItemStruct: TDrawItemStruct;
  ADC: TGtk3DeviceContext;
  AContext: PGtkStyleContext;
begin
  Result := gtk_false;

  AStatusBar := TGtk3StatusBar(AData);
  LCLBar := TStatusBar(AStatusBar.LCLObject);

  APanelIndex := Integer(PtrInt(g_object_get_data(PGObject(AWidget),
    'lcl_statusbar_panel_index')));
  if APanelIndex < 0 then
    exit;

  if LCLBar.SimplePanel then
    exit;

  if not ((APanelIndex >= 0) and (APanelIndex < LCLBar.Panels.Count)) then
    exit;

  if LCLBar.Panels[APanelIndex].Style <> psOwnerDraw then
    exit; //psText: let GtkLabel render the text

  AWidget^.get_allocation(@Alloc);

  AContext := gtk_widget_get_style_context(AWidget);
  gtk_render_background(AContext, ACairo, 0, 0, Alloc.width, Alloc.height);
  gtk_render_frame(AContext, ACairo, 0, 0, Alloc.width, Alloc.height);

  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  FillChar(AItemStruct{%H-}, SizeOf(AItemStruct), 0);

  AItemStruct.itemID := APanelIndex;
  AItemStruct.hwndItem := LCLBar.Handle;
  AItemStruct.rcItem := Rect(0, 0, Alloc.width, Alloc.height);

  ADC := TGtk3DeviceContext.CreateFromCairo(AWidget, ACairo);
  AItemStruct._hDC := HDC(ADC);

  Msg.Msg := LM_DRAWITEM;
  Msg.Ctl := LCLBar.Handle;
  Msg.DrawItemStruct := @AItemStruct;

  try
    AStatusBar.DeliverMessage(Msg, True);
    Result := gtk_true; //suppress default GtkLabel text rendering
  finally
    ADC.Free;
  end;
end;

class procedure TGtk3StatusBar.StatusBarLayoutSizeAllocate(AWidget: PGtkWidget;
  AGdkRect: PGdkRectangle; AData: gpointer); cdecl;
var
  AStatusBar: TGtk3StatusBar;
  Alloc: TGtkAllocation;
begin
  AStatusBar := TGtk3StatusBar(AData);
  if not Assigned(AStatusBar.FBox) then Exit;
  Alloc.x := 0;
  Alloc.y := 0;
  Alloc.width := Max(1, AGdkRect^.width);
  Alloc.height := Max(1, AGdkRect^.height);
  AStatusBar.FBox^.size_allocate(@Alloc);
end;

class function TGtk3StatusBar.SizeGripDraw(AWidget: PGtkWidget;
  ACairo: PCairo_t; AData: gpointer): GBoolean; cdecl;
var
  W, H, i: Integer;
  Offset: Double;
begin
  Result := gtk_false;
  W := AWidget^.get_allocated_width;
  H := AWidget^.get_allocated_height;
  cairo_set_antialias(ACairo, CAIRO_ANTIALIAS_NONE);
  cairo_set_line_width(ACairo, 1.0);
  for i := 0 to 2 do
  begin
    Offset := (i + 1) * 4;
    //Shadow — dark line at position
    cairo_set_source_rgba(ACairo, 0.0, 0.0, 0.0, 0.5);
    cairo_move_to(ACairo, W - Offset, H - 2);
    cairo_line_to(ACairo, W - 2, H - Offset);
    cairo_stroke(ACairo);
    //Highlight — light line shifted 1px toward lower-right.
    cairo_set_source_rgba(ACairo, 1.0, 1.0, 1.0, 0.6);
    cairo_move_to(ACairo, W - Offset + 1, H - 2);
    cairo_line_to(ACairo, W - 2, H - Offset + 1);
    cairo_stroke(ACairo);
  end;
end;

class function TGtk3StatusBar.SizeGripButtonPress(AWidget: PGtkWidget;
  AEvent: PGdkEventButton; AData: gpointer): GBoolean; cdecl;
var
  ATopLevel: PGtkWidget;
begin
  Result := gtk_false;
  if AEvent^.button <> 1 then
    exit;
  ATopLevel := gtk_widget_get_toplevel(AWidget);
  if not Assigned(ATopLevel) or not gtk_widget_is_toplevel(ATopLevel) then
    exit;
  PGdkWindow(gtk_widget_get_window(ATopLevel))^.begin_resize_drag(GDK_WINDOW_EDGE_SOUTH_EAST, AEvent^.button,
    Round(AEvent^.x_root), Round(AEvent^.y_root), AEvent^.time);
  Result := gtk_true;
end;

class procedure TGtk3StatusBar.SizeGripRealize(AWidget: PGtkWidget;
  AData: gpointer); cdecl;
var
  ACursor: PGdkCursor;
begin
  ACursor := gdk_cursor_new_for_display(gdk_display_get_default,
    GDK_BOTTOM_RIGHT_CORNER);
  gdk_window_set_cursor(gtk_widget_get_window(AWidget), ACursor);
  g_object_unref(ACursor);
end;

procedure TGtk3StatusBar.SetSizeGrip(AValue: Boolean);
begin
  if AValue then
  begin
    if Assigned(FSizeGrip) then
      exit;
    FSizeGrip := PGtkWidget(TGtkDrawingArea.new);
    gtk_widget_set_size_request(FSizeGrip, GTKMINIMUMSIZE, -1);
    FSizeGrip^.set_events([GDK_BUTTON_PRESS_MASK]);
    g_signal_connect_data(PGObject(FSizeGrip), 'draw',
      TGCallback(@SizeGripDraw), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(FSizeGrip), 'button-press-event',
      TGCallback(@SizeGripButtonPress), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(FSizeGrip), 'realize',
      TGCallback(@SizeGripRealize), Self, nil, G_CONNECT_DEFAULT);
    gtk_box_pack_end(PGtkBox(FBox), FSizeGrip, False, False, 0);
    FSizeGrip^.show;
  end else
  begin
    if not Assigned(FSizeGrip) then
      exit;
    FSizeGrip^.destroy_;
    FSizeGrip := nil;
  end;
end;

procedure TGtk3StatusBar.FixLastPanelExpand;
begin
  if FPanels.Count = 0 then
    exit;
  PGtkBox(FBox)^.set_child_packing(
    PGtkWidget(FPanels.Panels[FPanels.Count - 1].FLabel),
    True, True, 2, GTK_PACK_START);
end;

procedure TGtk3StatusBar.ConnectPanelEvents(ALabel: PGtkLabel; APanelIndex: Integer);
begin
  g_object_set_data(PGObject(ALabel), 'lcl_statusbar_panel_index',
    Pointer(PtrInt(APanelIndex)));

  g_signal_connect_data(PGtkWidget(ALabel), 'draw',
    TGCallback(@StatusBarPanelDraw), Self, nil, G_CONNECT_DEFAULT);
end;

procedure TGtk3StatusBar.PanelUpdate(AStatusBar: TStatusBar; APanelIndex: Integer);
var
  Panel: TGtk3StatusBarPanel;
  APanel: TStatusPanel;
begin
  if (APanelIndex < 0) or (APanelIndex >= FPanels.Count) then
    Exit;
  Panel := FPanels.Panels[APanelIndex];
  APanel := AStatusBar.Panels[APanelIndex];
  Panel.FLabel^.set_text(PgChar(APanel.Text));
  case APanel.Alignment of
    taCenter: Panel.FLabel^.set_xalign(0.5);
    taRightJustify: Panel.FLabel^.set_xalign(1.0);
  else
    Panel.FLabel^.set_xalign(0.0);
  end;
  if APanel.Width > 0 then
  begin
    Panel.FLabel^.set_size_request(APanel.Width, -1);
    Panel.FLabel^.show;
  end else
  begin
    Panel.FLabel^.set_size_request(0, -1);
    Panel.FLabel^.hide;
  end;
  with gtk_widget_get_style_context(PGtkWidget(Panel.FLabel))^ do
  begin
    remove_class('statusbar-bevel-lowered');
    remove_class('statusbar-bevel-raised');
    case APanel.Bevel of
      pbLowered: add_class('statusbar-bevel-lowered');
      pbRaised: add_class('statusbar-bevel-raised');
    end;
  end;
end;

procedure TGtk3StatusBar.SetPanelText(const AText: string;
  const APanelIndex: integer);
begin
  with FPanels.Items[APanelIndex] as TGtk3StatusBarPanel do
    PanelText := AText;
end;

procedure TGtk3StatusBar.SetSimpleText(const AText: string);
begin
  {%H-}FSimplePanel^.set_text(PgChar(AText));
end;

procedure TGtk3StatusBar.UpdateStatusBar(AStatusBar: TStatusBar);
var
  i: Integer;
begin
  FPanels.Clear;
  if Assigned(FSimplePanel) then
  begin
    FSimplePanel^.hide;
    FSimplePanel^.destroy_;
    FSimplePanel := nil;
  end;
  if AStatusBar.SimplePanel then
  begin
    FSimplePanel := TGtkLabel.New(nil);
    gtk_widget_set_halign(FSimplePanel, GTK_ALIGN_START);
    gtk_widget_set_hexpand(FSimplePanel, True);
    FSimplePanel^.set_ellipsize(PANGO_ELLIPSIZE_END);
    ConnectPanelEvents(FSimplePanel, -1);
    gtk_box_pack_start(PGtkBox(FBox), FSimplePanel, True, True, 0);
    {%H-}FSimplePanel^.set_text(PgChar(AStatusBar.SimpleText));
    FSimplePanel^.show;
  end else
  begin
    for i := 0 to AStatusBar.Panels.Count - 1 do
      FPanels.AddPanel(AStatusBar.Panels[i], PGtkBox(FBox));
    FixLastPanelExpand;
  end;
end;

{ TGtk3Panel }

class procedure TGtk3Panel.PanelLayoutSizeAllocate(AWidget: PGtkWidget;
  AGdkRect: PGdkRectangle; Data: gpointer); cdecl;
var
  HSize,VSize: integer;
  uWidth, uHeight: guint;
  ACtl: TGtk3Widget;
begin

  if not AWidget^.get_mapped then
    exit;

  HSize := AGdkRect^.Width;
  VSize := AGdkRect^.Height;

  PGtkLayout(aWidget)^.get_size(@uWidth, @uHeight);
  ACtl := TGtk3Widget(Data);
  {$IFDEF GTK3DEBUGRESIZE}
  if Assigned(ACtl.LCLObject) then
    writeln(Format('PanelLayoutSizeAllocate %s gdk w=%d h=%d LCL w=%d h=%d InUpd=%s',
      [dbgsName(ACtl.LCLObject), AGdkRect^.width, AGdkRect^.height,
       ACtl.LCLObject.Width, ACtl.LCLObject.Height, BoolToStr(ACtl.InUpdate, True)]));
  {$ENDIF}
  {$IFDEF GTK3DEBUGLAYOUT}
  if Assigned(ACtl.LCLObject) and (ACtl is TGtk3StatusBar) then
    writeln(Format('PanelLayoutSizeAllocate[TStatusBar] %s  gdk w=%d h=%d  LCL H=%d  ClientH=%d  InUpd=%s  mapped=%s',
      [dbgsName(ACtl.LCLObject), AGdkRect^.width, AGdkRect^.height,
       ACtl.LCLObject.Height, ACtl.LCLObject.ClientHeight,
       BoolToStr(ACtl.InUpdate, True), BoolToStr(AWidget^.get_mapped, True)]));
  {$ENDIF}
  if (uWidth <> HSize) or (uHeight <> VSize) then
    PGtkLayout(aWidget)^.set_size(HSize, VSize);

  if not ACtl.InUpdate then
  begin
    if ACtl.LCLObject.ClientRectNeedsInterfaceUpdate or
       (guint(HSize) <> uWidth) or
       (guint(VSize) <> uHeight) then
    begin
      if not ACtl.LCLObject.ClientRectNeedsInterfaceUpdate then
        ACtl.LCLObject.InvalidateClientRectCache(False);
      {$IFDEF GTK3USEDEFERREDRESIZING}
      Gtk3SaveClientSizeNotification(ACtl.LCLObject);
      {$ELSE}
      {$IFDEF GTK3DEBUGRESIZE}
      writeln('===> PanelLayoutSizeAllocate is calling DoAdjustClientRectChange !!!! Visible=', ACtl.Visible);
      {$ENDIF}
      ACtl.LCLObject.DoAdjustClientRectChange;
      {$ENDIF GTK3USEDEFERREDRESIZING}
    end;
  end;
end;

procedure TGtk3Panel.SetBorderStyle(AValue: TBorderStyle);
begin
  if FBorderStyle = AValue then Exit;
  FBorderStyle := AValue;
  PGtkLayout(Widget)^.set_border_width(Ord(AValue));
end;

function TGtk3Panel.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AGdkRGBA: TGdkRGBA;
begin
  FHasPaint := True;
  FBorderStyle := bsNone;

  FWidgetType := [wtWidget, wtLayout, wtPanel];
  Result := PGtkWidget(LCLGtkLayoutNew);
  Result^.set_has_window(True);
  // as GtkFixed have no child control here - nobody triggers resizing
  // GNOME takes care of it, but other WM - not
  // this is here to make TGtk3Panel shown under Plasma
  //Result^.set_size_request(LCLObject.Width,LCLObject.Height);

  if not (csDesigning in LCLObject.ComponentState) then
    g_object_set(PGObject(Result), 'resize-mode', [GTK_RESIZE_QUEUE, nil]);
  PGtkLayout(Result)^.set_size(1, 1);


  // AColor := Result^.style^.bg[0];
  // writeln('BG COLOR R=',AColor.red,' G=',AColor.green,' B=',AColor.blue);
  // now we make panel completely transparent.
  // SetColor must usr override_background_color for panel
  // we must implement cairo_pattern_t since background can be brush
  AGdkRGBA.alpha := 0;
  AGdkRGBA.red := 0; // AColor.Red / 65535.00;
  AGdkRGBA.blue := 0; // AColor.Blue / 65535.00;
  AGdkRGBA.green := 0; // AColor.green / 65535.00;
  Result^.override_background_color(GTK_STATE_FLAG_NORMAL, @AGdkRGBA);
  Result^.override_background_color([GTK_STATE_FLAG_ACTIVE], @AGdkRGBA);
  Result^.override_background_color([GTK_STATE_FLAG_FOCUSED], @AGdkRGBA);
  Result^.override_background_color([GTK_STATE_FLAG_PRELIGHT], @AGdkRGBA);
  Result^.override_background_color([GTK_STATE_FLAG_SELECTED], @AGdkRGBA);
  Result^.show_all;
end;

procedure TGtk3Panel.DoBeforeLCLPaint;
var
  DC: TGtk3DeviceContext;
  NColor: TColor;
begin
  inherited DoBeforeLCLPaint;
  if not Visible then
    exit;
  DC := TGtk3DeviceContext(Context);
  NColor := LCLObject.Color;
  if (NColor <> clNone) and (NColor <> clDefault) then
  begin
    DC.CurrentBrush.Color := ColorToRGB(NColor);
    DC.fillRect(0, 0, LCLObject.Width, LCLObject.Height);
  end;

  if BorderStyle <> bsNone then
  begin
    DC.CurrentPen.Color := ColorToRGB(clBtnShadow); // not sure what color to use here?
    DC.drawRect(0, 0, LCLObject.Width, LCLObject.Height, False, True);
  end;
end;

procedure TGtk3Panel.setText(const AValue: String);
begin
  if FText = AValue then
    exit;
  FText := AValue;
  if Self.Visible then
    Widget^.queue_draw;
end;

procedure TGtk3Panel.preferredSize(var PreferredWidth,
  PreferredHeight: integer; WithThemeSpace: Boolean);
begin
  //inherited preferredSize(PreferredWidth, PreferredHeight, WithThemeSpace);
  PreferredWidth := 0;
  PreferredHeight := 0;
end;

procedure TGtk3Panel.ConnectSizeAllocateSignal(ToWidget: PGtkWidget);
begin
 g_signal_connect_data(ToWidget,'size-allocate',TGCallback(@PanelLayoutSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
end;

{ TGtk3WinControlPanel }

function TGtk3WinControlPanel.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  Result := inherited CreateWidget(Params);
  FHasPaint := True;
end;

{ TGtk3GroupBox }

class procedure TGtk3GroupBox.GroupBoxLayoutSizeAllocate(
  AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl;
var
  HSize,VSize: integer;
  uWidth, uHeight: guint;
  {$IFDEF GTK3DEBUGRESIZE}
  aCtl: TGtk3Widget;
  {$ENDIF}
begin
  if not AWidget^.get_mapped and
     ((AGdkRect^.width <= 1) or (AGdkRect^.height <= 1)) then
    Exit;

  HSize := AGdkRect^.Width;
  VSize := AGdkRect^.Height;

  PGtkLayout(aWidget)^.get_size(@uWidth, @uHeight);

  {$IFDEF GTK3DEBUGRESIZE}
  aCtl := TGtk3Widget(Data);
  if Assigned(ACtl.LCLObject) then
    writeln(Format('GroupBoxLayoutSizeAllocate %s gdk w=%d h=%d LCL w=%d h=%d InUpd=%s',
      [dbgsName(ACtl.LCLObject), AGdkRect^.width, AGdkRect^.height,
       ACtl.LCLObject.Width, ACtl.LCLObject.Height, BoolToStr(ACtl.InUpdate, True)]));
  {$ENDIF}

  if (uWidth <> HSize) or (uHeight <> VSize) then
    PGtkLayout(aWidget)^.set_size(HSize, VSize);

  if not TGtk3Widget(Data).InUpdate and TGtk3Widget(Data).LCLObject.ClientRectNeedsInterfaceUpdate then
  begin
    {$IFDEF GTK3USEDEFERREDRESIZING}
    Gtk3SaveClientSizeNotification(TGtk3Widget(Data).LCLObject);
    {$ELSE}
    {$IFDEF GTK3DEBUGRESIZE}
    writeln('===> GroupBoxLayoutSizeAllocate is calling  TGtk3Widget(Data).LCLObject.DoAdjustClientRectChange !!!! Visible=',TGtk3Widget(Data).Visible);
    {$ENDIF}
    TGtk3Widget(Data).LCLObject.DoAdjustClientRectChange;
    {$ENDIF GTK3USEDEFERREDRESIZING}
  end;
end;

function TGtk3GroupBox.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  FHasPaint := True;
  FGroupBoxType := gbtGroupBox;
  FWidgetType := [wtWidget, wtLayout, wtGroupBox];
  Result := LCLGtkFrameNew;
  FCentralWidget := PGtkWidget(LCLGtkLayoutNew);
  PGtkBin(Result)^.add(FCentralWidget);
  FCentralWidget^.set_has_window(True);
  //PGtkFrame(result)^.set_label_align(0.1,0.5);
  if not (csDesigning in LCLObject.ComponentState) then
    g_object_set(PGObject(FCentralWidget), 'resize-mode', [GTK_RESIZE_QUEUE, nil]);
  PGtkLayout(FCentralWidget)^.set_size(1, 1);
  Result^.show_all;
  Result^.hide;
end;

function TGtk3GroupBox.getText: String;
var
  ALabel: PGtkWidget;
begin
  Result := '';
  if IsWidgetOK then
  begin
    ALabel := PGtkFrame(Widget)^.get_label_widget;
    if (ALabel = nil) or
      not g_type_check_instance_is_a(PGTypeInstance(ALabel), gtk_label_get_type) then
      exit;
    Result := {%H-}ReplaceUnderscoresWithAmpersands(PGtkLabel(ALabel)^.get_label);
  end;
end;

procedure TGtk3GroupBox.setText(const AValue: String);
var
  ALabel: PGtkWidget;
begin
  if IsWidgetOK then
  begin
    if AValue = '' then
      PGtkFrame(Widget)^.set_label_widget(nil)
    else
    begin
      ALabel := PGtkFrame(Widget)^.get_label_widget;
      if (ALabel = nil) or
        not g_type_check_instance_is_a(PGTypeInstance(ALabel), gtk_label_get_type) then
      begin
        ALabel := TGtkLabel.new('');
        PGtkFrame(Widget)^.set_label_widget(ALabel);
        ALabel^.show;
      end;
      PGtkLabel(ALabel)^.set_text_with_mnemonic(PgChar({%H-}ReplaceAmpersandsWithUnderscores(AValue)));
    end;
  end;
end;

function TGtk3GroupBox.getClientOffset: TPoint;
var
  Allocation: TGtkAllocation;
  R: TRect;
begin
  Self.Widget^.get_allocation(@Allocation);
  Result.X := -Allocation.X;
  Result.Y := -Allocation.Y;
  R := getClientBounds;
  Result := Point(Result.x + R.Left, Result.y + R.Top);
end;

{$IF DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGGROUPBOX)}
procedure ContainerChildrenCallback(widget: PGtkWidget; data: gpointer); cdecl;
begin
  // This callback is called for each child of the GtkFixed container
  WriteLn('TGtk3GroupBox Child widget pointer: ', PtrUInt(widget),' ACtl=',dbgsName(TGtk3WIdget(data)));

  // Example: Print the widget type name
  WriteLn('TGtk3GroupBox Widget type: ', gtk_widget_get_name(widget));
end;
{$ENDIF}

class procedure TGtk3GroupBox.GroupBoxSizeAllocate(AWidget:PGtkWidget;AGdkRect:
  PGdkRectangle;Data:gpointer);cdecl;
var
  Msg: TLMSize;
  NewSize: TSize;
  ACtl: TGtk3GroupBox;
  AState: TGdkWindowState;
  Alloc: TGtkAllocation;
  AList:PGList;
  AFixed: PGtkFixed;
  i:Integer;
begin
  if AWidget=nil then ;

  ACtl := TGtk3GroupBox(Data);

  {$IF DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGGROUPBOX)}
  with AGdkRect^ do
    DebugLn('**** GroupBoxSizeAllocate **** ....',dbgsName(ACtl.LCLObject),
      ' ',Format('GTK x %d y %d w %d h %d',[x, y, width, height]),
      Format(' LCL W=%d H=%d LLW %d LLH %d upd=%s',[ACtl.LCLObject.Width, ACtl.LCLObject.Height, ACtl.LCLWidth, ACtl.LCLHeight, BoolToStr(ACtl.InUpdate, True)]));
  {$ENDIF}

  with Alloc do
  begin
    x := AGdkRect^.x;
    y := AGdkRect^.y;
    Width := AGdkRect^.width;
    Height := AGdkRect^.height;
  end;

  gtk_widget_set_clip(AWidget, @Alloc);

  if not Assigned(ACtl.LCLObject) then exit;

  // return size w/o frame
  NewSize.cx := AGdkRect^.width;
  NewSize.cy := AGdkRect^.height;

  if not (csDesigning in ACtl.LCLObject.ComponentState) then
  begin
    if ACtl.InUpdate then
      exit;
  end;

  if not AWidget^.get_mapped and
     ((AGdkRect^.width <= 1) or (AGdkRect^.height <= 1)) then
    Exit;

  {$IF DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGGROUPBOX)}
  if not ACtl.LCLObject.AutoSize and (ACtl.LCLWidth > 0) and (ACtl.LCLHeight > 0) and
    ACtl.LCLObject.ClientRectNeedsInterfaceUpdate then
  begin
    if (AGdkRect^.Width = ACtl.LCLWidth) and (AGdkRect^.Height = ACtl.LCLHeight) then
    begin
      //ACtl.LCLObject.DoAdjustClientRectChange;
      AFixed := PGtkFixed(ACtl.getContainerWidget);
      if AFixed^.compute_expand(GTK_ORIENTATION_VERTICAL) then
        AFixed^.resize_children;
      // PGtkLayout(AFixed)^.set_size(AFixed^.get_allocated_width, AFixed^.get_allocated_height);
      gtk_container_foreach(AFixed, @ContainerChildrenCallback, ACtl);
      exit;
    end;
  end;
  {$ENDIF}

  {$IFDEF GTK3USEDEFERREDRESIZING}
  if ACtl.LCLObject.ClientRectNeedsInterfaceUpdate then
    Gtk3SaveClientSizeNotification(ACtl.LCLObject);
  if (Word(NewSize.cx) <> Word(ACtl.LCLObject.Width)) or
     (Word(NewSize.cy) <> Word(ACtl.LCLObject.Height)) then
  begin
    Gtk3StorePendingOuterSize(ACtl.LCLObject, NewSize.cx, NewSize.cy);
    Gtk3SaveSizeNotification(ACtl.LCLObject);
  end;
  {$ELSE}
  if ACtl.LCLObject.ClientRectNeedsInterfaceUpdate then
  begin
    {$IFDEF GTK3DEBUGRESIZE}
    writeln('===> GroupBoxSizeAllocate is calling  TGtk3Widget(Data).LCLObject.DoAdjustClientRectChange !!!! Visible=',TGtk3Widget(Data).Visible);
    {$ENDIF}
    ACtl.LCLObject.DoAdjustClientRectChange;
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SIZE;
  Msg.SizeType := SIZE_RESTORED;

  Msg.SizeType := Msg.SizeType or Size_SourceIsInterface;

  Msg.Width := Word(NewSize.cx);
  Msg.Height := Word(NewSize.cy);

  if (Msg.Width = Word(ACtl.LCLObject.Width)) and
     (Msg.Height = Word(ACtl.LCLObject.Height)) then
    exit;

  ACtl.DeliverMessage(Msg);
  {$ENDIF GTK3USEDEFERREDRESIZING}
end;

{This routine is used as long as gtk3 is beta and getClientRect needs debugging}
function TGtk3GroupBox.GetInnerClientRect(Frame: PGtkWidget): TRect;
var
  Allocation: TGdkRectangle;
  AStyleContext: PGtkStyleContext;
  Padding, Border: TGtkBorder;
  LabelWidget: PGtkWidget;
  FinalRect: TGdkRectangle;
  minH:gint;
  natH:gint;
begin
  Result := Rect(0, 0, 0, 0);

  gtk_widget_get_allocation(Frame, @Allocation);
  LabelWidget := gtk_frame_get_label_widget(PGtkFrame(Frame));

  AStyleContext := gtk_widget_get_style_context(Frame);
  gtk_style_context_get_padding(AStyleContext, GTK_STATE_FLAG_NORMAL, @Padding);
  gtk_style_context_get_border(AStyleContext, GTK_STATE_FLAG_NORMAL, @Border);

  FinalRect.X := Allocation.X + Border.Left + Padding.Left;
  FinalRect.Y := Allocation.Y + Border.Top + Padding.Top;
  FinalRect.Width := Allocation.Width - Border.Left - Border.Right - Padding.Left - Padding.Right;
  FinalRect.Height := Allocation.Height - Border.Top - Border.Bottom - Padding.Top - Padding.Bottom;

  if PGtkFrame(Frame)^.get_shadow_type > GTK_SHADOW_NONE then
  begin
    // this looks like a bug in gtk3, that's why I separated this part of code. Zeljan.
    if (Border.left = 0) and (Border.Right = 0) then
      dec(FinalRect.Width, 2);
    if (Border.Top = 0) and (Border.Bottom = 0) then
      dec(FinalRect.Height, 2);
  end;

  if Assigned(LabelWidget) then
  begin
    PGtkLabel(LabelWidget)^.get_preferred_height(@minH, @natH);
    FinalRect.Y := FinalRect.Y + natH;
    FinalRect.Height := FinalRect.Height - natH;
    {$IF DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGGROUPBOX)}
    writeln('LabelAllocation  LCLObject.Caption=',LCLObject.Caption,' LabelText=',PGtkLabel(LabelWidget)^.get_text,' MinH=',MinH,' NatH=',NatH);
    {$ENDIF}
  end;

  Result := RectFromGdkRect(FinalRect);
end;

procedure TGtk3GroupBox.DoBeforeLCLPaint;
var
  DC: TGtk3DeviceContext;
  NColor: TColor;
begin
  inherited DoBeforeLCLPaint;
  if not Visible then
    exit;
  DC := TGtk3DeviceContext(Context);
  NColor := LCLObject.Color;
  if (NColor <> clNone) and (NColor <> clDefault) then
  begin
    DC.CurrentBrush.Color := ColorToRGB(NColor);
    DC.fillRect(0, 0, getContainerWidget^.get_allocated_width, getContainerWidget^.get_allocated_height);
  end;
end;

procedure TGtk3GroupBox.ConnectSizeAllocateSignal(ToWidget:PGtkWidget);
begin
  {TODO: Check if size-allocate is needed for both FWidget and FCentralWidget}
  g_signal_connect_data(ToWidget,'size-allocate',TGCallback(@GroupBoxSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FCentralWidget,'size-allocate',TGCallback(@GroupBoxLayoutSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
end;

function TGtk3GroupBox.getClientRect:TRect;
var
  Alloc:TGtkAllocation;
begin
  if Assigned(FCentralWidget) then
  begin
    FCentralWidget^.get_allocation(@Alloc);
    if (Alloc.width > 1) or (Alloc.height > 1) then
    begin
      Result := Rect(0, 0, Alloc.width, Alloc.height);
      exit;
    end;
  end;
  Result := GetInnerClientRect(Widget);
  Types.OffsetRect(Result, -Result.Left, -Result.Top);
end;

{ TGtk3Editable }

function gtk3EditableDelayedSelStart(AData: Pointer): gboolean; cdecl;
var
  AWidget: PGtkEditable;
  AEditable: TGtk3Editable;
begin
  Result := False;
  AEditable := TGtk3Editable(AData);
  AWidget := PGtkEditable(TGtk3Widget(AData).Widget);
  if (AEditable.PrivateCursorPos <> -1) and (AEditable.PrivateSelection <> -1) then
  begin
    gtk_editable_select_region(AWidget,AEditable.PrivateCursorPos, AEditable.PrivateSelection);
    // gtk_editable_set_position(AWidget, TGtk3Editable(AData).PrivateCursorPos);
  end;
  AEditable.PrivateCursorPos := -1;
  AEditable.PrivateSelection := -1;
  g_idle_remove_by_data(AData);
end;

function TGtk3Editable.GetReadOnly: Boolean;
begin
  Result := False;
  if IsWidgetOK then
    Result := not PGtkEditable(Widget)^.get_editable;
end;

procedure TGtk3Editable.SetReadOnly(AValue: Boolean);
begin
  if IsWidgetOK then
    PGtkEditable(Widget)^.set_editable(not AValue);
end;

function TGtk3Editable.getCaretPos: TPoint;
begin
  Result := Point(0, 0);
  if not IsWidgetOk then
    exit;
  Result.X := PGtkEditable(Widget)^.get_position;
end;

procedure TGtk3Editable.SetCaretPos(AValue: TPoint);
begin
  if not IsWidgetOk then
    exit;
  PGtkEditable(Widget)^.set_position(AValue.X);
end;

function TGtk3Editable.getSelStart: Integer;
var
  AStart: gint;
  AStop: gint;
begin
  Result := 0;
  if not IsWidgetOk then
    exit;
  if gtk_editable_get_selection_bounds(PGtkEditable(Widget), @AStart, @AStop) then
    Result := AStart
  else
    Result := gtk_editable_get_position(PGtkEditable(Widget));
end;

function TGtk3Editable.getSelLength: Integer;
var
  AStart: gint;
  AStop: gint;
begin
  Result := 0;
  if not IsWidgetOk then
    exit;
  if PGtkEditable(Widget)^.get_selection_bounds(@AStart, @AStop) then
  begin
    Result := AStop - AStart;
  end;
end;

procedure TGtk3Editable.setSelStart(AValue: Integer);
var
  ASelStart:gint;
  ASelStop:gint;
begin
  if not IsWidgetOk then
    exit;
  CaretPos := Point(AValue, 0);
  PGtkEditable(FWidget)^.get_selection_bounds(@ASelStart, @ASelStop);
  if ASelStop < AValue then
    ASelStop := AValue;

  if InUpdate then
  begin
    PrivateCursorPos := ASelStart;
    PrivateSelection := AValue;
  end;

  PGtkEditable(FWidget)^.select_region(AValue, ASelStop);
end;

procedure TGtk3Editable.setSelLength(AValue: Integer);
var
  AStart: gint;
  AStop: gint;
begin
  if not IsWidgetOk then
    exit;
  PGtkEditable(Widget)^.get_selection_bounds(@AStart, @AStop);
  AStart := CaretPos.X;
  // DebugLn('TGtk3Editable.SetSelLength ',dbgsName(LCLObject),' value=',dbgs(AValue),' AStart=',dbgs(AStart),' InUpdate ',dbgs(InUpdate));
  if InUpdate then
  begin
    PrivateCursorPos := AStart;
    PrivateSelection := AValue;
    // g_idle_add(@gtk3EditableDelayedSelStart, Self)
    // setDelayed later
    PGtkEditable(Widget)^.select_region(AStart, AStart + AValue)
  end else
    PGtkEditable(Widget)^.select_region(AStart, AStart + AValue);
end;

{ TGtk3Entry }

function TGtk3Entry.GetAlignment: TAlignment;
var
  AFloat: GFloat;
begin
  Result := taLeftJustify;
  if not IsWidgetOk then
    exit;
  AFloat := PGtkEntry(Widget)^.get_alignment;
  if AFloat = 1 then
    Result := taRightJustify
  else
  if AFloat = 0.5 then
    Result := taCenter;
end;

procedure TGtk3Entry.SetAlignment(AValue: TAlignment);
var
  AFloat: GFloat;
begin
  if not IsWidgetOk then
    exit;
  case AValue of
    taCenter: AFloat := 0.5;
    taRightJustify: AFloat := 1.0;
    else
      AFloat := 0;;
  end;
  PGtkEntry(Widget)^.set_alignment(AFloat);
end;

function TGtk3Entry.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := AKey in [VK_UP, VK_DOWN];
end;

class procedure TGtk3Entry.EntryChanged({%H-}AEntry: PGtkEntryBuffer; AData: GPointer); cdecl;
var
  Msg: TLMessage;
  S:String;
  I:Integer;
  ASpin: TGtk3SpinEdit;
  fl: double;
begin
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := CM_TEXTCHANGED;
  if [wtSpinEdit] * TGtk3Widget(AData).WidgetType <> [] then
  begin
    ASpin := TGtk3SpinEdit(AData);
    if not TGtk3Widget(AData).InUpdate  then
    begin
      S := TGtk3SpinEdit(adata).getText;
      I := 0;
      if (ASpin.NumDigits = 0) then
      begin
        if TryStrToInt(S, I) then
        begin
          if (I >= Round(ASpin.Minimum)) and (I <= Round(ASpin.Maximum)) then
            ASpin.Value := I;
        end;
      end else
      begin
        fl := 0;
        if TryStrToFloat(S, fl) then
        begin
          if (fl >= ASpin.Minimum) and (fl <= ASpin.Maximum) then
            ASpin.Value := fl;
        end;
      end;
    end;
    exit; // value-changed should trigger
  end;
  if not TGtk3Widget(AData).InUpdate then
    TGtk3Widget(AData).DeliverMessage(Msg);
end;

class procedure TGtk3Entry.InsertText(editable: PGtkEditable; aNewText: PgChar; anewtextlen: gint;
  var pos:Pgint; data: gpointer);cdecl;
var
  i:integer;
  edt:TGtk3Entry;
  //s: string;
begin
  if not Assigned(data) then
    exit;

  edt := TGtk3Entry(data);

  if not Assigned(edt.LCLObject) then
    exit;

  if [wtSpinEdit] * TGtk3Widget(data).WidgetType <> [] then
  begin
    (*
    if pos <> nil then
      s := pos^.ToString
    else
      s := 'nil';
    writeln('SpinEdit.InsertText text=',edt.getText,' newText="',aNewText,'"',' newLen=',anewTextLen,' pos=',s);
    *)
  end else
  if (edt.LCLObject as TCustomEdit).NumbersOnly then
  begin
    for i := 0 to anewtextlen-1 do
    begin
       if not (aNewText[i] in ['0'..'9']) then
       begin
         g_signal_stop_emission_by_name(PGObject(editable), 'insert-text');
         exit;
       end;
    end;
  end;
end;

class procedure TGtk3Entry.EntrySizeAllocate(AWidget:PGtkWidget;AGdkRect:
  PGdkRectangle;Data:gpointer);cdecl;
var
  Msg: TLMSize;
  NewSize: TSize;
  ACtl: TGtk3Entry;
  AState: TGdkWindowState;
  Alloc: TGtkAllocation;
begin
  if AWidget=nil then ;

  ACtl := TGtk3Entry(Data);

  if not AWidget^.get_mapped then Exit;

  {$IF DEFINED(GTK3DEBUGENTRY) OR DEFINED(GTK3DEBUGENTRY)}
  with AGdkRect^ do
    DebugLn('**** EntrySizeAllocate **** ....',dbgsName(ACtl.LCLObject),
      ' ',Format('GTK x %d y %d w %d h %d',[x, y, width, height]),
      Format(' LCL W=%d H=%d LLW %d LLH %d',[ACtl.LCLObject.Width, ACtl.LCLObject.Height, ACtl.LCLWidth, ACtl.LCLHeight]));
  {$ENDIF}

  with Alloc do
  begin
    x := AGdkRect^.x;
    y := AGdkRect^.y;
    Width := AGdkRect^.width;
    Height := AGdkRect^.height;
  end;

  //fix layout, especially for GtkSpinButton
  if [wtSpinEdit] * ACtl.WidgetType <> [] then
    gtk_widget_set_clip(AWidget, @Alloc);

  if not Assigned(ACtl.LCLObject) then exit;

  // return size w/o frame
  NewSize.cx := AGdkRect^.width;
  NewSize.cy := AGdkRect^.height;

  if Assigned(ACtl.LCLObject.Constraints) then
    with ACtl.LCLObject.Constraints do
    begin
      if (MaxWidth > 0)  and (NewSize.cx > MaxWidth)  then NewSize.cx := MaxWidth;
      if (MaxHeight > 0) and (NewSize.cy > MaxHeight) then NewSize.cy := MaxHeight;
      if (MinWidth > 0)  and (NewSize.cx < MinWidth)  then NewSize.cx := MinWidth;
      if (MinHeight > 0) and (NewSize.cy < MinHeight) then NewSize.cy := MinHeight;
    end;
  if (NewSize.cx <> AGdkRect^.width) or (NewSize.cy <> AGdkRect^.height) then
  begin
    AGdkRect^.width := NewSize.cx;
    AGdkRect^.height := NewSize.cy;
    Alloc.width := NewSize.cx;
    Alloc.height := NewSize.cy;
    AWidget^.set_size_request(NewSize.cx, NewSize.cy);
  end;

  if not (csDesigning in ACtl.LCLObject.ComponentState) then
  begin
    if ACtl.InUpdate then
      exit;
  end;

  {$IFDEF GTK3USEDEFERREDRESIZING}
  if ((NewSize.cx <> ACtl.LCLObject.Width) or (NewSize.cy <> ACtl.LCLObject.Height) or
     ACtl.LCLObject.ClientRectNeedsInterfaceUpdate) then
    Gtk3SaveClientSizeNotification(ACtl.LCLObject);
  if (Word(NewSize.cx) <> Word(ACtl.LCLObject.Width)) or
     (Word(NewSize.cy) <> Word(ACtl.LCLObject.Height)) then
  begin
    Gtk3StorePendingOuterSize(ACtl.LCLObject, NewSize.cx, NewSize.cy);
    Gtk3SaveSizeNotification(ACtl.LCLObject);
  end;
  {$ELSE}
  if ((NewSize.cx <> ACtl.LCLObject.Width) or (NewSize.cy <> ACtl.LCLObject.Height) or
     ACtl.LCLObject.ClientRectNeedsInterfaceUpdate) then
  begin
    {$IFDEF GTK3DEBUGRESIZE}
    writeln('===> EntrySizeAllocate is calling  TGtk3Widget(Data).LCLObject.DoAdjustClientRectChange !!!! Visible=',TGtk3Widget(Data).Visible);
    {$ENDIF}
    ACtl.LCLObject.DoAdjustClientRectChange;
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SIZE;
  Msg.SizeType := SIZE_RESTORED;

  Msg.SizeType := Msg.SizeType or Size_SourceIsInterface;

  Msg.Width := Word(NewSize.cx);
  Msg.Height := Word(NewSize.cy);

  if (Msg.Width = Word(ACtl.LCLObject.Width)) and
     (Msg.Height = Word(ACtl.LCLObject.Height)) then
    exit;

  ACtl.DeliverMessage(Msg);
  {$ENDIF GTK3USEDEFERREDRESIZING}
end;

procedure TGtk3Entry.ConnectSizeAllocateSignal(ToWidget:PGtkWidget);
begin
  g_signal_connect_data(ToWidget,'size-allocate',TGCallback(@EntrySizeAllocate), Self, nil, G_CONNECT_DEFAULT);
end;

function TGtk3Entry.getText: String;
begin
  if IsValidHandle and IsWidgetOk then
    Result := StrPas(PGtkEntry(Widget)^.get_text)
  else
    Result := '';
end;

procedure TGtk3Entry.setText(const AValue: String);
begin
  if IsValidHandle and IsWidgetOK then
    {%H-}PGtkEntry(Widget)^.set_text(PgChar(AValue));
end;

function TGtk3Entry.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  Result := LCLGtkEntryNew;
  FWidgetType := FWidgetType + [wtEntry];
  fText:=Params.Caption;
  PrivateCursorPos := -1;
  PrivateSelection := -1;
end;

procedure Gtk3ClampEntryPadding(AEntryWidget: PGtkWidget);
const
  cMaxPad = 4;
var
  Provider: PGtkCssProvider;
  Ctx: PGtkStyleContext;
  Padding: TGtkBorder;
  NewL, NewR: Integer;
  CSS: AnsiString;
begin
  if AEntryWidget = nil then
    exit;
  Ctx := gtk_widget_get_style_context(AEntryWidget);
  gtk_style_context_get_padding(Ctx, GTK_STATE_FLAG_NORMAL, @Padding);

  if (Padding.left <= cMaxPad) and (Padding.right <= cMaxPad) then
    exit;

  if Padding.left > cMaxPad then
    NewL := cMaxPad
  else
    NewL := Padding.left;

  if Padding.right > cMaxPad then
    NewR := cMaxPad
  else
    NewR := Padding.right;

  CSS := Format('entry { padding-left:%dpx; padding-right:%dpx; }', [NewL, NewR]);

  Provider := gtk_css_provider_new();
  gtk_css_provider_load_from_data(Provider, PChar(CSS), -1, nil);
  gtk_style_context_add_provider(Ctx,
    PGtkStyleProvider(Provider), GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  g_object_unref(Provider);
end;

procedure TGtk3Entry.InitializeWidget;
begin
  inherited InitializeWidget;

  Widget^.set_size_request(fParams.Width,fParams.Height);

  //TGtk3SpinEdit overrides CreateWidget to return a PGtkBox, not PGtkEntry.
  //Skip Entry-specific calls for non-Entry widgets.
  if not Gtk3IsEntry(PGObject(Widget)) then
    Exit;

  PgtkEntry(Widget)^.set_text(PgChar(fParams.Caption));

  Self.SetTextHint(TCustomEdit(Self.LCLObject).TextHint);
  Self.SetNumbersOnly(TCustomEdit(Self.LCLObject).NumbersOnly);
  Self.SetFrame(TCustomEdit(Self.LCLObject).BorderStyle <> bsNone);

  Gtk3ClampEntryPadding(Widget);

  g_signal_connect_data(Widget, 'changed', TGCallback(@EntryChanged), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Widget, 'insert-text', TGCallback(@InsertText), Self, nil, G_CONNECT_DEFAULT);
end;

procedure TGtk3Entry.preferredSize(var PreferredWidth,PreferredHeight:integer;
  WithThemeSpace:Boolean);
begin
  inherited preferredSize(PreferredWidth,PreferredHeight,WithThemeSpace);
  PreferredWidth := 0;
end;

procedure TGtk3Entry.SetPasswordChar(APasswordChar: Char);
var
  PWChar: Integer;
begin
  if IsWidgetOK then
  begin
    PWChar := ord(APasswordChar);
    if (PWChar < 192) or (PWChar = ord('*')) then
      PWChar := 9679;
    PGtkEntry(Widget)^.set_invisible_char(PWChar);
  end;
end;

procedure TGtk3Entry.SetNumbersOnly(ANumbersOnly:boolean);
const
  ips:array[boolean]of TGtkInputPurpose=(GTK_INPUT_PURPOSE_FREE_FORM,GTK_INPUT_PURPOSE_NUMBER);
begin
  // this is not enough for numeric input - it is just a hint for GUI
  if IsWidgetOK then
    PGtkEntry(Widget)^.set_input_purpose(ips[ANumbersOnly]);
end;

procedure TGtk3Entry.SetTextHint(const AHint: string);
begin
  if IsWidgetOK and (Ahint<>'') then
    PGtkEntry(Widget)^.set_placeholder_text(PgChar(AHint));
end;

procedure TGtk3Entry.SetFrame(const aborder: boolean);
var
  AProvider: PGtkCssProvider;
begin
  if not IsWidgetOk then
    exit;
  AProvider := PGtkCssProvider(g_object_get_data(PGObject(Widget), 'lcl-noframe-css'));
  if aborder then
  begin
    if Assigned(AProvider) then
    begin
      gtk_style_context_remove_provider(Widget^.get_style_context,
        PGtkStyleProvider(AProvider));
      g_object_unref(gpointer(AProvider));
      g_object_set_data(PGObject(Widget), 'lcl-noframe-css', nil);
    end;
  end else
  begin
    if not Assigned(AProvider) then
    begin
      AProvider := gtk_css_provider_new;
      gtk_css_provider_load_from_data(AProvider,
        'entry { border-style: none; box-shadow: none; }', -1, nil);
      gtk_style_context_add_provider(Widget^.get_style_context,
        PGtkStyleProvider(AProvider), GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
      g_object_set_data(PGObject(Widget), 'lcl-noframe-css', AProvider);
    end;
  end;
end;

procedure TGtk3Entry.SetSelText(const ASelText: string);
var
  AEditable: PGtkEditable;
  APos: gint;
begin
  if not IsWidgetOK then
    exit;
  AEditable := PGtkEditable(Widget);
  AEditable^.delete_selection;
  APos := AEditable^.get_position;
  AEditable^.insert_text(PgChar(ASelText), Length(ASelText), @APos);
  AEditable^.set_position(APos);
end;

function TGtk3Entry.GetTextHint:string;

begin
  if IsWidgetOK then
    Result:=PGtkEntry(Widget)^.get_placeholder_text()
  else
    Result:='';
end;

procedure TGtk3Entry.SetEchoMode(AVisible: Boolean);
begin
  if IsWidgetOK then
    PGtkEntry(Widget)^.set_visibility(AVisible);
end;

procedure TGtk3Entry.SetMaxLength(AMaxLength: Integer);
begin
  if IsWidgetOK then
  begin
    PGtkEntry(Widget)^.set_max_length(AMaxLength);
    PGtkEntry(Widget)^.set_width_chars(AMaxLength);
  end;

end;

function TGtk3Entry.IsWidgetOk: Boolean;
begin
  Result := (Widget <> nil) and Gtk3IsEntry(Widget);
end;

function disableMouseButtonEvent(widget: PGtkWidget; event: PGdkEvent; user_data: gpointer): gboolean; cdecl;
var
  AWinCtl: TWinControl;
  WSClass: TWSWinControlClass;
  Pt: TPoint;
begin
  if event^.type_ in [GDK_BUTTON_PRESS, GDK_BUTTON_RELEASE] then
  begin
    if Assigned(TGtk3Widget(user_data).LCLObject) and
       (TGtk3Widget(user_data).LCLObject is TWinControl) then
    begin
      AWinCtl := TWinControl(TGtk3Widget(user_data).LCLObject);
      WSClass := TWSWinControlClass(AWinCtl.WidgetSetClass);
      if Assigned(WSClass) then
      begin
        Pt.X := Round(event^.button.x);
        Pt.Y := Round(event^.button.y);
        TGtk3Widget(user_data).OffsetMousePos(event^.button.x_root, event^.button.y_root, @Pt);
        if WSClass.GetDesignInteractive(AWinCtl, Pt) then
        begin
          Result := False;
          Exit;
        end;
      end;
    end;
  end;
  Result := TGtk3Widget(user_data).GtkEventMouse(Widget, Event);
  if event^.type_ in [GDK_BUTTON_PRESS, GDK_BUTTON_RELEASE] then
    Result := True;
end;

function motionNotifyEvent(widget: PGtkWidget; event: PGdkEvent; user_data: gpointer): gboolean; cdecl;
begin
  TGtk3Widget(user_data).GtkEventMouseMove(widget, event);
  Result := True;
end;

function disableScrollEvent({%H-}widget: PGtkWidget; {%H-}event: PGdkEvent; {%H-}user_data: gpointer): gboolean; cdecl;
begin
  Result := True;
end;

procedure disableComboInternalButtonHandlers(combo: PGtkComboBox);
var
  button: PGtkWidget;
begin
  if combo = nil then exit;
  button := combo^.priv3^.button;
  if button = nil then exit;
  g_signal_handlers_block_matched(PGObject(button),
    [G_SIGNAL_MATCH_DATA], 0, 0, nil, nil, combo);
end;

{ TGtk3SpinEdit }

function TGtk3SpinEdit.GetAdjustment: PGtkAdjustment;
begin
  Result := LCLSpinEditGetAdjustment(Widget);
end;

function TGtk3SpinEdit.GetSpinData: PLCLSpinEditData;
begin
  Result := LCLSpinEditGetData(Widget);
end;

function TGtk3SpinEdit.GetMaximum: Double;
var
  Adj: PGtkAdjustment;
begin
  Result := 0;
  Adj := GetAdjustment;
  if Assigned(Adj) then
    Result := Adj^.get_upper;
end;

function TGtk3SpinEdit.GetMinimum: Double;
var
  Adj: PGtkAdjustment;
begin
  Result := 0;
  Adj := GetAdjustment;
  if Assigned(Adj) then
    Result := Adj^.get_lower;
end;

function TGtk3SpinEdit.GetNumDigits: Integer;
var
  Data: PLCLSpinEditData;
begin
  Result := 0;
  Data := GetSpinData;
  if Assigned(Data) then
    Result := Integer(Data^.Digits);
end;

function TGtk3SpinEdit.GetNumeric: Boolean;
var
  Data: PLCLSpinEditData;
begin
  Result := False;
  Data := GetSpinData;
  if Assigned(Data) then
    Result := Data^.Numeric;
end;

function TGtk3SpinEdit.GetStep: Double;
var
  Adj: PGtkAdjustment;
begin
  Result := 0;
  Adj := GetAdjustment;
  if Assigned(Adj) then
    Result := Adj^.get_step_increment;
end;

function TGtk3SpinEdit.GetValue: Double;
var
  Adj: PGtkAdjustment;
begin
  Result := 0;
  Adj := GetAdjustment;
  if Assigned(Adj) then
    Result := Adj^.get_value;
end;

procedure TGtk3SpinEdit.SetNumDigits(AValue: Integer);
var
  Data: PLCLSpinEditData;
begin
  Data := GetSpinData;
  if Assigned(Data) then
  begin
    Data^.Digits := guint(AValue);
    LCLSpinUpdateEntryFromAdj(Data);
  end;
end;

procedure TGtk3SpinEdit.SetNumeric(AValue: Boolean);
var
  Data: PLCLSpinEditData;
begin
  Data := GetSpinData;
  if Assigned(Data) then
    Data^.Numeric := AValue;
end;

procedure TGtk3SpinEdit.SetStep(AValue: Double);
var
  Adj: PGtkAdjustment;
begin
  Adj := GetAdjustment;
  if Assigned(Adj) then
    Adj^.set_step_increment(AValue);
end;

procedure TGtk3SpinEdit.SetValue(AValue: Double);
var
  Adj: PGtkAdjustment;
begin
  Adj := GetAdjustment;
  if Assigned(Adj) then
    Adj^.set_value(AValue);
end;

function TGtk3SpinEdit.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  ASpin: TCustomSpinEdit;
begin
  PrivateCursorPos := -1;
  PrivateSelection := -1;
  ASpin := TCustomSpinEdit(LCLObject);
  FWidgetType := FWidgetType + [wtSpinEdit];
  Result := PGtkWidget(LCLSpinEditNew(ASpin.MinValue, ASpin.MaxValue, ASpin.Increment));
end;

function TGtk3SpinEdit.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := False;
end;

function TGtk3SpinEdit.getText: String;
var
  Data: PLCLSpinEditData;
begin
  Data := GetSpinData;
  if Assigned(Data) and Assigned(Data^.Entry) then
    Result := Data^.Entry^.get_text
  else
    Result := '';
end;

procedure TGtk3SpinEdit.setText(const AValue: String);
var
  Data: PLCLSpinEditData;
  V: Double;
  S: String;
begin
  Data := GetSpinData;
  if not Assigned(Data) or not Assigned(Data^.Entry) then
    Exit;
  // Validate: try to parse as number, if invalid use current value
  if TryStrToFloat(AValue, V) then
    S := AValue
  else
    S := LCLSpinFormatValue(Data^.Adjustment^.get_value, Data^.Digits);
  Data^.UpdatingEntry := True;
  try
    Data^.Entry^.set_text(PgChar(S));
  finally
    Data^.UpdatingEntry := False;
  end;
end;

class procedure TGtk3SpinEdit.SpinValueChanged(AAdj: PGtkAdjustment;
  AData: gpointer); cdecl;
var
  Msg: TLMessage;
begin
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := CM_TEXTCHANGED;
  if not TGtk3Widget(AData).InUpdate then
    TGtk3Widget(AData).DeliverMessage(Msg);
end;

procedure TGtk3SpinEdit.InitializeWidget;
var
  Adj: PGtkAdjustment;
  Data: PLCLSpinEditData;
begin
  //TGtk3Entry.InitializeWidget has a guard, so exits early when Widget is not GtkEntry.
  inherited InitializeWidget;

  //HBox is the container, GtkEntry is the central focusable widget,
  //idea taken from Qt's focusProxy behaviour.
  Data := GetSpinData;
  if Assigned(Data) then
  begin
    FCentralWidget := PGtkWidget(Data^.Entry);

    Widget^.set_can_focus(False);
    g_object_set_data(PGObject(Data^.Entry), 'lclwidget', Self);
    g_object_set_data(PGObject(Data^.BtnUp), 'lclwidget', Self);
    g_object_set_data(PGObject(Data^.BtnDown), 'lclwidget', Self);
    g_object_set_data(PGObject(Data^.BtnBox), 'lclwidget', Self);

    g_signal_connect_data(PGObject(Data^.Entry), 'event',
      TGCallback(@TGtk3Widget.WidgetEvent), Self, nil, G_CONNECT_DEFAULT);

    g_signal_connect_data(PGObject(Data^.Entry), 'changed',
      TGCallback(@TGtk3Entry.EntryChanged), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.Entry), 'insert-text',
      TGCallback(@TGtk3Entry.InsertText), Self, nil, G_CONNECT_DEFAULT);

    g_signal_connect_data(PGObject(Data^.BtnUp), 'enter-notify-event',
      TGCallback(@LCLSpinEditChildEnterLeave), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.BtnUp), 'leave-notify-event',
      TGCallback(@LCLSpinEditChildEnterLeave), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.BtnDown), 'enter-notify-event',
      TGCallback(@LCLSpinEditChildEnterLeave), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.BtnDown), 'leave-notify-event',
      TGCallback(@LCLSpinEditChildEnterLeave), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.Entry), 'enter-notify-event',
      TGCallback(@LCLSpinEditChildEnterLeave), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.Entry), 'leave-notify-event',
      TGCallback(@LCLSpinEditChildEnterLeave), Self, nil, G_CONNECT_DEFAULT);

    Gtk3ClampEntryPadding(PGtkWidget(Data^.Entry));
  end;

  Widget^.set_size_request(fParams.Width, fParams.Height);

  Adj := GetAdjustment;
  if Assigned(Adj) then
    g_signal_connect_data(PGObject(Adj), 'value-changed',
      TGCallback(@SpinValueChanged), Self, nil, G_CONNECT_DEFAULT);

  if IsDesigning and Assigned(Data) then
  begin
    g_signal_connect_data(PGObject(Data^.BtnUp), 'button-press-event',
      TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.BtnUp), 'button-release-event',
      TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.BtnUp), 'motion-notify-event',
      TGCallback(@motionNotifyEvent), Self, nil, G_CONNECT_DEFAULT);

    g_signal_connect_data(PGObject(Data^.BtnDown), 'button-press-event',
      TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.BtnDown), 'button-release-event',
      TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.BtnDown), 'motion-notify-event',
      TGCallback(@motionNotifyEvent), Self, nil, G_CONNECT_DEFAULT);

    g_signal_connect_data(PGObject(Data^.Entry), 'button-press-event',
      TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.Entry), 'button-release-event',
      TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGObject(Data^.Entry), 'motion-notify-event',
      TGCallback(@motionNotifyEvent), Self, nil, G_CONNECT_DEFAULT);
    Data^.Entry^.set_can_focus(False);

    g_signal_handlers_block_matched(PGObject(Data^.Entry),
      [G_SIGNAL_MATCH_FUNC], 0, 0, nil, @LCLSpinEditEntryScroll, nil);
    g_signal_handlers_block_matched(PGObject(Data^.BtnBox),
      [G_SIGNAL_MATCH_FUNC], 0, 0, nil, @LCLSpinEditEntryScroll, nil);
    g_signal_handlers_block_matched(PGObject(Data^.BtnUp),
      [G_SIGNAL_MATCH_FUNC], 0, 0, nil, @LCLSpinEditEntryScroll, nil);
    g_signal_handlers_block_matched(PGObject(Data^.BtnDown),
      [G_SIGNAL_MATCH_FUNC], 0, 0, nil, @LCLSpinEditEntryScroll, nil);

    g_signal_handlers_block_matched(PGObject(Data^.BtnUp),
      [G_SIGNAL_MATCH_FUNC], 0, 0, nil, @LCLSpinEditUpButtonPress, nil);
    g_signal_handlers_block_matched(PGObject(Data^.BtnDown),
      [G_SIGNAL_MATCH_FUNC], 0, 0, nil, @LCLSpinEditDownButtonPress, nil);
  end;
end;

procedure TGtk3SpinEdit.DestroyWidget;
var
  Data: PLCLSpinEditData;
begin
  Data := LCLSpinEditGetData(Widget);
  if Assigned(Data) and (Widget <> nil) then
    g_object_set_data(PGObject(Widget), LCL_SPIN_DATA_KEY, nil);
  if Assigned(Data) then
  begin
    // the composite children carry a back reference to Self too, see CreateWidget
    Gtk3ClearLCLWidgetData(PGObject(Data^.Entry));
    Gtk3ClearLCLWidgetData(PGObject(Data^.BtnUp));
    Gtk3ClearLCLWidgetData(PGObject(Data^.BtnDown));
    Gtk3ClearLCLWidgetData(PGObject(Data^.BtnBox));
  end;
  inherited DestroyWidget;
  if Assigned(Data) then
    Dispose(Data);
end;

function TGtk3SpinEdit.CanFocus: Boolean;
var
  AEntry: PGtkEntry;
begin
  AEntry := GetInternalEntry;
  Result := Assigned(AEntry) and PGtkWidget(AEntry)^.get_can_focus;
end;

function TGtk3SpinEdit.IsWidgetOk: Boolean;
begin
  Result := (Widget <> nil) and Gtk3IsWidget(Widget) and
    Assigned(LCLSpinEditGetData(Widget));
end;

procedure TGtk3SpinEdit.SetRange(AMin, AMax: Double);
var
  Adj: PGtkAdjustment;
begin
  Adj := GetAdjustment;
  if Assigned(Adj) then
  begin
    Adj^.set_lower(AMin);
    Adj^.set_upper(AMax);
  end;
end;

procedure TGtk3SpinEdit.SetEditorEnabled(AValue: Boolean);
var
  Data: PLCLSpinEditData;
begin
  Data := GetSpinData;
  if Assigned(Data) then
  begin
    Data^.EditorEnabled := AValue;
    PGtkEditable(Data^.Entry)^.set_editable(AValue and not Data^.IsReadOnly);
  end;
end;

function TGtk3SpinEdit.GetInternalEntry: PGtkEntry;
var
  Data: PLCLSpinEditData;
begin
  Data := GetSpinData;
  if Assigned(Data) then
    Result := Data^.Entry
  else
    Result := nil;
end;

function TGtk3SpinEdit.getSelStart: Integer;
var
  AEntry: PGtkEntry;
  AStart, AStop: gint;
begin
  Result := 0;
  AEntry := GetInternalEntry;
  if AEntry = nil then Exit;
  if gtk_editable_get_selection_bounds(PGtkEditable(AEntry), @AStart, @AStop) then
    Result := AStart
  else
    Result := gtk_editable_get_position(PGtkEditable(AEntry));
end;

function TGtk3SpinEdit.getSelLength: Integer;
var
  AEntry: PGtkEntry;
  AStart, AStop: gint;
begin
  Result := 0;
  AEntry := GetInternalEntry;
  if AEntry = nil then Exit;
  if PGtkEditable(AEntry)^.get_selection_bounds(@AStart, @AStop) then
    Result := AStop - AStart;
end;

procedure TGtk3SpinEdit.setSelStart(AValue: Integer);
var
  AEntry: PGtkEntry;
begin
  AEntry := GetInternalEntry;
  if AEntry = nil then Exit;
  PGtkEditable(AEntry)^.set_position(AValue);
end;

procedure TGtk3SpinEdit.setSelLength(AValue: Integer);
var
  AEntry: PGtkEntry;
  AStart: gint;
begin
  AEntry := GetInternalEntry;
  if AEntry = nil then Exit;
  AStart := PGtkEditable(AEntry)^.get_position;
  PGtkEditable(AEntry)^.select_region(AStart, AStart + AValue);
end;

function TGtk3SpinEdit.getCaretPos: TPoint;
var
  AEntry: PGtkEntry;
begin
  Result := Point(0, 0);
  AEntry := GetInternalEntry;
  if AEntry <> nil then
    Result.X := PGtkEditable(AEntry)^.get_position;
end;

procedure TGtk3SpinEdit.SetCaretPos(AValue: TPoint);
var
  AEntry: PGtkEntry;
begin
  AEntry := GetInternalEntry;
  if AEntry <> nil then
    PGtkEditable(AEntry)^.set_position(AValue.X);
end;

procedure TGtk3SpinEdit.SetEchoMode(AVisible: Boolean);
var
  AEntry: PGtkEntry;
begin
  AEntry := GetInternalEntry;
  if AEntry <> nil then
    AEntry^.set_visibility(AVisible);
end;

procedure TGtk3SpinEdit.SetMaxLength(AMaxLength: Integer);
var
  AEntry: PGtkEntry;
begin
  AEntry := GetInternalEntry;
  if AEntry <> nil then
    AEntry^.set_max_length(gint(AMaxLength));
end;

procedure TGtk3SpinEdit.SetPasswordChar(APasswordChar: Char);
var
  AEntry: PGtkEntry;
  PWChar: Integer;
begin
  AEntry := GetInternalEntry;
  if AEntry = nil then Exit;
  PWChar := Ord(APasswordChar);
  if (PWChar < 192) or (PWChar = Ord('*')) then
    PWChar := 9679;
  AEntry^.set_invisible_char(PWChar);
end;

procedure TGtk3SpinEdit.SetFrame(const aborder: boolean);
var
  AEntry: PGtkEntry;
begin
  AEntry := GetInternalEntry;
  if AEntry <> nil then
    AEntry^.set_has_frame(aborder);
end;

procedure TGtk3SpinEdit.SetSelText(const ASelText: string);
var
  AEntry: PGtkEntry;
  AEditable: PGtkEditable;
  APos: gint;
begin
  AEntry := GetInternalEntry;
  if AEntry = nil then Exit;
  AEditable := PGtkEditable(AEntry);
  AEditable^.delete_selection;
  APos := AEditable^.get_position;
  AEditable^.insert_text(PgChar(ASelText), Length(ASelText), @APos);
  AEditable^.set_position(APos);
end;

function TGtk3SpinEdit.GetReadOnly: Boolean;
var
  Data: PLCLSpinEditData;
begin
  Data := GetSpinData;
  if Assigned(Data) then
    Result := Data^.IsReadOnly
  else
    Result := False;
end;

procedure TGtk3SpinEdit.SetReadOnly(AValue: Boolean);
var
  Data: PLCLSpinEditData;
begin
  Data := GetSpinData;
  if Assigned(Data) then
  begin
    Data^.IsReadOnly := AValue;
    PGtkEditable(Data^.Entry)^.set_editable(not AValue and Data^.EditorEnabled);
    PGtkWidget(Data^.BtnUp)^.set_sensitive(not AValue);
    PGtkWidget(Data^.BtnDown)^.set_sensitive(not AValue);
  end;
end;

function TGtk3SpinEdit.GetAlignment: TAlignment;
var
  AEntry: PGtkEntry;
  AFloat: gfloat;
begin
  Result := taLeftJustify;
  AEntry := GetInternalEntry;
  if AEntry = nil then Exit;
  AFloat := AEntry^.get_alignment;
  if AFloat >= 0.9 then
    Result := taRightJustify
  else if AFloat >= 0.4 then
    Result := taCenter;
end;

procedure TGtk3SpinEdit.SetAlignment(AValue: TAlignment);
const
  AGtkAlign: array[TAlignment] of gfloat = (0.0, 1.0, 0.5);
var
  AEntry: PGtkEntry;
begin
  AEntry := GetInternalEntry;
  if AEntry <> nil then
    AEntry^.set_alignment(AGtkAlign[AValue]);
end;

{ TGtk3Range }

class procedure TGtk3Range.RangeChanged({%H-}ARange: PGtkRange; AData: gPointer); cdecl;
var
  Msg: TLMessage;
begin
  if AData <> nil then
  begin
    if TGtk3Widget(AData).InUpdate then
      Exit;
    FillChar(Msg{%H-}, SizeOf(Msg), #0);
    Msg.Msg := LM_CHANGED;
    TGtk3Widget(AData).DeliverMessage(Msg);
  end;
end;

function TGtk3Range.GetPosition: Integer;
begin
  Result := 0;
  if IsWidgetOK and
     (g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_range_get_type)) then
    Result := Round(PGtkRange(Widget)^.get_value);
end;

function TGtk3Range.GetRange: TPoint;
begin
  Result := Point(0, 0);
  if IsWidgetOK and
     (g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_range_get_type)) then
    PGtkRange(Widget)^.get_slider_range(@Result.X, @Result.Y);
end;

procedure TGtk3Range.SetPosition(AValue: Integer);
begin
  if not IsWidgetOK then Exit;
  if g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_range_get_type) then
    PGtkRange(Widget)^.set_value(gDouble(AValue))
  else
    Widget^.queue_draw;
end;

procedure TGtk3Range.SetRange(AValue: TPoint);
var
  dx,dy: gdouble;
begin
  if not IsWidgetOK then
    exit;
  if g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_range_get_type) then
  begin
    dx := AValue.X;
    dy := AValue.Y;
    PGtkRange(Widget)^.set_range(dx, dy);
  end else
    Widget^.queue_draw;
end;

procedure TGtk3Range.InitializeWidget;
begin
  inherited InitializeWidget;
  if g_type_check_instance_is_a(PGTypeInstance(GetContainerWidget), gtk_range_get_type) then
    g_signal_connect_data(GetContainerWidget, 'value-changed', TGCallback(@RangeChanged), Self, nil, G_CONNECT_DEFAULT);
  if IsDesigning then
  begin
    g_signal_connect_data(GetContainerWidget, 'button-press-event', TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(GetContainerWidget, 'button-release-event', TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(GetContainerWidget, 'motion-notify-event', TGCallback(@motionNotifyEvent), Self, nil, G_CONNECT_DEFAULT);
  end;
end;

procedure TGtk3Range.SetStep(AStep: Integer; APageSize: Integer);
begin
  if IsWidgetOk and
     (g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_range_get_type)) then
    PGtkRange(Widget)^.set_increments(gDouble(AStep), gDouble(APageSize));
end;

{%region 'Custom imlpementation for TTrackbar'}
function LCLGtkScaleBuildSubContext(widget: PGtkWidget; AVertical: Boolean; const ANodeName, ASubNodeName: PChar): PGtkStyleContext;
var
  APath: PGtkWidgetPath;
  Pos: gint;
begin
  APath := gtk_widget_path_new;
  Pos := gtk_widget_path_append_type(APath, gtk_scale_get_type);
  gtk_widget_path_iter_set_object_name(APath, Pos, 'scale');
  if AVertical then
    gtk_widget_path_iter_add_class(APath, Pos, 'vertical')
  else
    gtk_widget_path_iter_add_class(APath, Pos, 'horizontal');
  Pos := gtk_widget_path_append_type(APath, G_TYPE_NONE);
  gtk_widget_path_iter_set_object_name(APath, Pos, ANodeName);
  if ASubNodeName <> nil then
  begin
    Pos := gtk_widget_path_append_type(APath, G_TYPE_NONE);
    gtk_widget_path_iter_set_object_name(APath, Pos, ASubNodeName);
  end;
  Result := gtk_style_context_new;
  gtk_style_context_set_path(Result, APath);
  gtk_style_context_set_state(Result, gtk_widget_get_state_flags(widget));
  gtk_widget_path_unref(APath);
end;

procedure LCLGtkScaleRender(Ctx: PGtkStyleContext; cr: Pcairo_t; X, Y, W, H: gdouble);
begin
  gtk_render_background(Ctx, cr, X, Y, W, H);
  gtk_render_frame(Ctx, cr, X, Y, W, H);
end;

function LCLGtkScaleDrawCB(widget: PGtkWidget; cr: Pcairo_t; data: gpointer): gboolean; cdecl;
var
  ALCL: TGtk3Widget;
  ATrack: TCustomTrackBar;
  AAlloc: TGtkAllocation;
  TroughCtx, SliderCtx, HighlightCtx, FocusCtx: PGtkStyleContext;
  FocusFlags: TGtkStateFlags;
  TroughX, TroughY, TroughW, TroughH: gdouble;
  KnobX, KnobY, KnobW, KnobH: gdouble;
  HiX, HiY, HiW, HiH: gdouble;
  Range, RelPos: gdouble;
  TroughThick: gint;
  KnobLong: gint;
  freq: Integer;
  aRange: Integer;
  TickPos: Integer;
  TickLen, TickThick: gint;
  TickXY, Frac, DpiScale: gdouble;
  TickColor: TColor;
  TopTickArea, BottomTickArea: gint;
  UsableY, UsableH: gdouble;
begin
  Result := gtk_false;

  ALCL := TGtk3Widget(g_object_get_data(PGObject(widget), 'lclwidget'));

  if not Assigned(ALCL) or not Assigned(ALCL.LCLObject) then
    exit;

  if not (ALCL.LCLObject is TCustomTrackBar) then
    exit;

  ATrack := TCustomTrackBar(ALCL.LCLObject);
  widget^.get_allocation(@AAlloc);
  if (AAlloc.width <= 0) or (AAlloc.height <= 0) then
    exit;

  if ATrack.Color <> clDefault then
  begin
    TickColor := ColorToRGB(ATrack.GetColorResolvingParent);
    cairo_set_source_rgba(cr,
      (TickColor and $FF) / 255,
      ((TickColor shr 8) and $FF) / 255,
      ((TickColor shr 16) and $FF) / 255,
      1.0);
    cairo_rectangle(cr, 0, 0, AAlloc.width, AAlloc.height);
    cairo_fill(cr);
  end;

  //Value label drawing is disabled, other widgetsets (qt5/qt6/win32/gtk2)
  //don't show a value either. ScalePos is gtk1/gtk2-only and ignored here.
  //Keep entire widget area usable for trough/knob/ticks.
  (*
  ValStr := IntToStr(ATrack.Position);
  ValLayout := pango_cairo_create_layout(cr);
  if (Screen <> nil) and (Screen.PixelsPerInch >= 96) then
    pango_cairo_context_set_resolution(pango_layout_get_context(ValLayout),
      Screen.PixelsPerInch);
  pango_layout_set_text(ValLayout, PChar(ValStr), Length(ValStr));
  ValFontDesc := pango_font_description_copy(pango_context_get_font_description(gtk_widget_get_pango_context(widget)));
  if (ATrack.Font.Name <> '') and not SameText(ATrack.Font.Name, 'default') then
    pango_font_description_set_family(ValFontDesc, PChar(ATrack.Font.Name));
  if ATrack.Font.Size > 0 then
    pango_font_description_set_size(ValFontDesc, ATrack.Font.Size * PANGO_SCALE)
  else
  if ATrack.Font.Height <> 0 then
    pango_font_description_set_size(ValFontDesc, Round(Abs(ATrack.Font.Height) * 72 * PANGO_SCALE / 96));
  if fsBold in ATrack.Font.Style then
    pango_font_description_set_weight(ValFontDesc, PANGO_WEIGHT_BOLD);
  if fsItalic in ATrack.Font.Style then
    pango_font_description_set_style(ValFontDesc, PANGO_STYLE_ITALIC);
  pango_layout_set_font_description(ValLayout, ValFontDesc);
  pango_layout_get_pixel_size(ValLayout, @ValTextW, @ValTextH);
  if ATrack.Font.Color = clDefault then
    TickColor := ColorToRGB(clWindowText)
  else
    TickColor := ColorToRGB(ATrack.Font.Color);
  cairo_set_source_rgba(cr, (TickColor and $FF) / 255, ((TickColor shr 8) and $FF) / 255,
    ((TickColor shr 16) and $FF) / 255, 1.0);
  cairo_move_to(cr, (AAlloc.width - ValTextW) / 2, 1);
  pango_cairo_show_layout(cr, ValLayout);
  pango_font_description_free(ValFontDesc);
  g_object_unref(ValLayout);
  *)

  TickLen := 6;
  DpiScale := gdk_screen_get_resolution(gdk_screen_get_default) / 96.0;
  if (DpiScale < 1) and (Screen <> nil) and (Screen.PixelsPerInch > 96) then
    DpiScale := Screen.PixelsPerInch / 96.0;
  if DpiScale < 1 then
    DpiScale := 1;

  UsableY := 0;
  UsableH := AAlloc.height;
  g_object_set_data(PGObject(widget), 'lcl-scale-usable-y', Pointer(PtrInt(Round(UsableY))));
  g_object_set_data(PGObject(widget), 'lcl-scale-usable-h', Pointer(PtrInt(Round(UsableH))));

  TroughThick := 6;
  KnobLong := PtrInt(g_object_get_data(PGObject(widget), 'lcl-scale-knob-size'));
  if KnobLong < GTKMINIMUMSIZE + 2 then KnobLong := GTKMINIMUMSIZE + 2;

  //Cross-axis layout: [border 1px][tickArea][trough+knob][tickArea][border 1px].
  //tickArea = TickLen + 2 (gap before tick + tick width itself + gap after).
  //tickArea is only reserved when TickMarks include that side AND TickStyle <> tsNone.
  TopTickArea := 0;
  BottomTickArea := 0;
  if ATrack.TickStyle <> tsNone then
  begin
    if ATrack.TickMarks in [tmTopLeft, tmBoth] then TopTickArea := TickLen + 2;
    if ATrack.TickMarks in [tmBottomRight, tmBoth] then BottomTickArea := TickLen + 2;
  end;

  if ATrack.Orientation = trVertical then
  begin
    TroughW := TroughThick;
    TroughH := UsableH;
    TroughX := TopTickArea + 1 + (AAlloc.width - TopTickArea - BottomTickArea - 2 - TroughW) / 2;
    TroughY := UsableY;
  end else
  begin
    TroughW := AAlloc.width;
    TroughH := TroughThick;
    TroughX := 0;
    TroughY := UsableY + TopTickArea + 1 + (UsableH - TopTickArea - BottomTickArea - 2 - TroughH) / 2;
  end;

  TroughCtx := LCLGtkScaleBuildSubContext(widget, ATrack.Orientation = trVertical, 'trough', nil);
  LCLGtkScaleRender(TroughCtx, cr, TroughX, TroughY, TroughW, TroughH);

  Range := ATrack.Max - ATrack.Min;
  if Range <= 0 then
    RelPos := 0
  else
    RelPos := (ATrack.Position - ATrack.Min) / Range;
  if ATrack.Reversed then
    RelPos := 1 - RelPos;
  if ATrack.Orientation = trVertical then
  begin
    KnobW := AAlloc.width - TopTickArea - BottomTickArea - 2;
    if KnobW > KnobLong then
      KnobW := KnobLong;
    if KnobW < 4 then
      KnobW := 4;
    KnobH := KnobLong;
    KnobX := TroughX + (TroughW - KnobW) / 2;
    KnobY := UsableY + RelPos * (UsableH - KnobH);
  end else
  begin
    KnobH := UsableH - TopTickArea - BottomTickArea - 2;
    if KnobH > KnobLong then
      KnobH := KnobLong;
    if KnobH < 4 then
      KnobH := 4;
    KnobW := KnobLong;
    KnobX := RelPos * (AAlloc.width - KnobW);
    KnobY := TroughY + (TroughH - KnobH) / 2;
  end;

  HighlightCtx := LCLGtkScaleBuildSubContext(widget, ATrack.Orientation = trVertical, 'trough', 'highlight');
  if ATrack.Orientation = trVertical then
  begin
    HiX := TroughX;
    HiW := TroughW;
    if ATrack.Reversed then
    begin
      HiY := KnobY + KnobH / 2;
      HiH := TroughY + TroughH - HiY;
    end else
    begin
      HiY := TroughY;
      HiH := KnobY + KnobH / 2 - TroughY;
    end;
  end else
  begin
    HiY := TroughY;
    HiH := TroughH;
    if ATrack.Reversed then
    begin
      HiX := KnobX + KnobW / 2;
      HiW := TroughX + TroughW - HiX;
    end else
    begin
      HiX := TroughX;
      HiW := KnobX + KnobW / 2 - TroughX;
    end;
  end;
  if (HiW > 0) and (HiH > 0) then
    LCLGtkScaleRender(HighlightCtx, cr, HiX, HiY, HiW, HiH);
  g_object_unref(HighlightCtx);

  if ATrack.TickStyle <> tsNone then
  begin
    freq := ATrack.Frequency;
    if freq <= 0 then
      freq := 1;
    aRange := ATrack.Max - ATrack.Min;
    if aRange > 0 then
    begin
      TickThick := 1;
      TickColor := ColorToRGB(clBtnShadow);
      cairo_set_source_rgba(cr, (TickColor and $FF) / 255, ((TickColor shr 8) and $FF) / 255, ((TickColor shr 16) and $FF) / 255, 1.0);
      cairo_save(cr);
      cairo_set_antialias(cr, CAIRO_ANTIALIAS_NONE);
      TickPos := ATrack.Min;
      while True do
      begin
        Frac := (TickPos - ATrack.Min) / aRange;
        if ATrack.Reversed then
          Frac := 1 - Frac;
        if ATrack.Orientation = trVertical then
        begin
          TickXY := Round(UsableY + Frac * (UsableH - KnobLong) + KnobLong / 2 - TickThick / 2);
          if ATrack.TickMarks in [tmTopLeft, tmBoth] then
            cairo_rectangle(cr, Round(TroughX - 1 - TickLen), TickXY, TickLen, TickThick);
          if ATrack.TickMarks in [tmBottomRight, tmBoth] then
            cairo_rectangle(cr, Round(TroughX + TroughW + 1), TickXY, TickLen, TickThick);
        end else
        begin
          TickXY := Round(Frac * (AAlloc.width - KnobLong) + KnobLong / 2 - TickThick / 2);
          if ATrack.TickMarks in [tmTopLeft, tmBoth] then
            cairo_rectangle(cr, TickXY, Round(TroughY - 1 - TickLen), TickThick, TickLen);
          if ATrack.TickMarks in [tmBottomRight, tmBoth] then
            cairo_rectangle(cr, TickXY, Round(TroughY + TroughH + 1), TickThick, TickLen);
        end;
        cairo_fill(cr);
        if TickPos = ATrack.Max then
          break;
        Inc(TickPos, freq);
        if TickPos > ATrack.Max then
          TickPos := ATrack.Max;
      end;
      cairo_restore(cr);
    end;
  end;

  g_object_unref(TroughCtx);

  SliderCtx := LCLGtkScaleBuildSubContext(widget, ATrack.Orientation = trVertical, 'trough', 'slider');
  LCLGtkScaleRender(SliderCtx, cr, KnobX, KnobY, KnobW, KnobH);
  g_object_unref(SliderCtx);

  if widget^.has_focus then
  begin
    FocusCtx := LCLGtkScaleBuildSubContext(widget, ATrack.Orientation = trVertical, 'trough', 'slider');
    FocusFlags := gtk_widget_get_state_flags(widget) + [GTK_STATE_FLAG_FOCUSED];
    gtk_style_context_set_state(FocusCtx, FocusFlags);
    gtk_render_focus(FocusCtx, cr, KnobX - 1, KnobY - 1, KnobW + 2, KnobH + 2);
    g_object_unref(FocusCtx);
  end;

  Result := gtk_true;
end;

function LCLGtkScaleGetTrack(widget: PGtkWidget): TCustomTrackBar;
var
  ALCL: TGtk3Widget;
begin
  Result := nil;
  ALCL := TGtk3Widget(g_object_get_data(PGObject(widget), 'lclwidget'));
  if not Assigned(ALCL) or not Assigned(ALCL.LCLObject) then
    exit;
  if ALCL.LCLObject is TCustomTrackBar then
    Result := TCustomTrackBar(ALCL.LCLObject);
end;

function LCLGtkScalePosFromCoord(widget: PGtkWidget; ATrack: TCustomTrackBar; x, y: gdouble): Integer;
var
  AAlloc: TGtkAllocation;
  KnobLong: gint;
  Frac, UsableY, UsableH: gdouble;
  ARange: Integer;
begin
  Result := ATrack.Position;
  ARange := ATrack.Max - ATrack.Min;
  if ARange <= 0 then
    exit;
  widget^.get_allocation(@AAlloc);

  KnobLong := PtrInt(g_object_get_data(PGObject(widget), 'lcl-scale-knob-size'));

  if KnobLong < GTKMINIMUMSIZE + 2 then
    KnobLong := GTKMINIMUMSIZE + 2;

  UsableY := PtrInt(g_object_get_data(PGObject(widget), 'lcl-scale-usable-y'));
  UsableH := PtrInt(g_object_get_data(PGObject(widget), 'lcl-scale-usable-h'));

  if UsableH <= 0 then
  begin
    UsableY := 0;
    UsableH := AAlloc.height;
  end;
  if ATrack.Orientation = trVertical then
  begin
    if UsableH - KnobLong <= 0 then
      exit;
    Frac := (y - UsableY - KnobLong / 2) / (UsableH - KnobLong);
  end else
  begin
    if AAlloc.width - KnobLong <= 0 then
      exit;
    Frac := (x - KnobLong / 2) / (AAlloc.width - KnobLong);
  end;
  if Frac < 0 then
    Frac := 0;
  if Frac > 1 then
    Frac := 1;
  if ATrack.Reversed then
    Frac := 1 - Frac;
  Result := ATrack.Min + Round(Frac * ARange);
end;

procedure LCLGtkScaleApplyPosition(widget: PGtkWidget; ATrack: TCustomTrackBar; NewPos: Integer);
begin
  if NewPos < ATrack.Min then
    NewPos := ATrack.Min;
  if NewPos > ATrack.Max then
    NewPos := ATrack.Max;
  if NewPos <> ATrack.Position then
  begin
    ATrack.Position := NewPos;
    widget^.queue_draw;
  end;
end;

function LCLGtkScaleButtonPressCB(widget: PGtkWidget; event: PGdkEventButton; data: gpointer): gboolean; cdecl;
var
  ATrack: TCustomTrackBar;
begin
  Result := gtk_false;

  ATrack := LCLGtkScaleGetTrack(widget);

  if ATrack = nil then
    exit;

  if csDesigning in ATrack.ComponentState then
    exit;

  if event^.button <> 1 then
    exit;

  if widget^.get_can_focus then
    widget^.grab_focus;

  g_object_set_data(PGObject(widget), 'lcl-scale-dragging', Pointer(PtrUInt(1)));

  LCLGtkScaleApplyPosition(widget, ATrack, LCLGtkScalePosFromCoord(widget, ATrack, event^.x, event^.y));

  Result := gtk_true;
end;

function LCLGtkScaleButtonReleaseCB(widget: PGtkWidget; event: PGdkEventButton; data: gpointer): gboolean; cdecl;
var
  ATrack: TCustomTrackBar;
begin
  Result := gtk_false;

  ATrack := LCLGtkScaleGetTrack(widget);

  if (ATrack <> nil) and (csDesigning in ATrack.ComponentState) then
    exit;

  if event^.button <> 1 then
    exit;

  g_object_set_data(PGObject(widget), 'lcl-scale-dragging', nil);

  Result := gtk_true;
end;

function LCLGtkScaleMotionCB(widget: PGtkWidget; event: PGdkEventMotion; data: gpointer): gboolean; cdecl;
var
  ATrack: TCustomTrackBar;
begin
  Result := gtk_false;

  if g_object_get_data(PGObject(widget), 'lcl-scale-dragging') = nil then
    exit;

  ATrack := LCLGtkScaleGetTrack(widget);

  if ATrack = nil then
    exit;

  if csDesigning in ATrack.ComponentState then
    exit;

  LCLGtkScaleApplyPosition(widget, ATrack, LCLGtkScalePosFromCoord(widget, ATrack, event^.x, event^.y));

  Result := gtk_true;
end;

function LCLGtkScaleScrollCB(widget: PGtkWidget; event: PGdkEventScroll; data: gpointer): gboolean; cdecl;
var
  ATrack: TCustomTrackBar;
  AStep, NewPos: Integer;
  Up: Boolean;
begin
  Result := gtk_false;

  ATrack := LCLGtkScaleGetTrack(widget);

  if ATrack = nil then
    exit;

  if csDesigning in ATrack.ComponentState then
    exit;

  case event^.direction of
    GDK_SCROLL_UP, GDK_SCROLL_LEFT: Up := True;
    GDK_SCROLL_DOWN, GDK_SCROLL_RIGHT: Up := False;
  else
    exit;
  end;

  AStep := ATrack.LineSize;

  if AStep <= 0 then AStep := 1;
  if Up = ATrack.Reversed then
    NewPos := ATrack.Position + AStep
  else
    NewPos := ATrack.Position - AStep;

  LCLGtkScaleApplyPosition(widget, ATrack, NewPos);

  Result := gtk_true;
end;

function LCLGtkScaleKeyPressCB(widget: PGtkWidget; event: PGdkEventKey; data: gpointer): gboolean; cdecl;
var
  ATrack: TCustomTrackBar;
  AStep, NewPos: Integer;
  Decrease, Increase: Boolean;
begin
  Result := gtk_false;
  ATrack := LCLGtkScaleGetTrack(widget);

  if ATrack = nil then
    exit;

  if csDesigning in ATrack.ComponentState then
    exit;

  AStep := ATrack.LineSize;
  if AStep <= 0 then
    AStep := 1;

  Decrease := False;
  Increase := False;
  case event^.keyval of
    GDK_KEY_Up:
      if ATrack.Orientation = trVertical then
        Decrease := True
      else
        exit(gtk_true);
    GDK_KEY_Down:
      if ATrack.Orientation = trVertical then
        Increase := True
      else
        exit(gtk_true);
    GDK_KEY_Left:
      if ATrack.Orientation = trHorizontal then
        Decrease := True
      else
        exit(gtk_true);
    GDK_KEY_Right:
      if ATrack.Orientation = trHorizontal then
        Increase := True
      else
        exit(gtk_true);
    GDK_KEY_Page_Up:
      Decrease := True;
    GDK_KEY_Page_Down:
      Increase := True;
    GDK_KEY_Home:
      begin
        LCLGtkScaleApplyPosition(widget, ATrack, ATrack.Min);
        exit(gtk_true);
      end;
    GDK_KEY_End:
      begin
        LCLGtkScaleApplyPosition(widget, ATrack, ATrack.Max);
        exit(gtk_true);
      end;
  else
    exit;
  end;

  if ATrack.Reversed then
  begin
    if Decrease then
      NewPos := ATrack.Position + AStep
    else
    if Increase then
      NewPos := ATrack.Position - AStep
    else
      NewPos := ATrack.Position;
  end else
  begin
    if Decrease then
      NewPos := ATrack.Position - AStep
    else
    if Increase then
      NewPos := ATrack.Position + AStep
    else
      NewPos := ATrack.Position;
  end;

  if (event^.keyval = GDK_KEY_Page_Up) or (event^.keyval = GDK_KEY_Page_Down) then
    if ATrack.Reversed then
    begin
      if event^.keyval = GDK_KEY_Page_Up then
        NewPos := ATrack.Position + ATrack.PageSize
      else
        NewPos := ATrack.Position - ATrack.PageSize;
    end else
    begin
      if event^.keyval = GDK_KEY_Page_Up then
        NewPos := ATrack.Position - ATrack.PageSize
      else
        NewPos := ATrack.Position + ATrack.PageSize;
    end;

  LCLGtkScaleApplyPosition(widget, ATrack, NewPos);
  Result := gtk_true;
end;

function LCLGtkScaleQueryKnobSize(AOrientation: TGtkOrientation): gint;
var
  TmpWin: PGtkWidget;
  TmpScale: PGtkWidget;
  TmpAdj: PGtkAdjustment;
  Ctx: PGtkStyleContext;
  Path: PGtkWidgetPath;
  Pos: gint;
  KnobMinW, KnobMinH: gint;
begin
  if Gtk3WidgetSet.TrackBarKnobSize > 0 then
    exit(Gtk3WidgetSet.TrackBarKnobSize);

  TmpAdj := gtk_adjustment_new(0, 0, 100, 1, 10, 0);
  TmpScale := gtk_scale_new(AOrientation, TmpAdj);

  TmpWin := gtk_offscreen_window_new;
  gtk_container_add(PGtkContainer(TmpWin), TmpScale);
  gtk_widget_realize(TmpScale);
  Path := gtk_widget_path_copy(PGtkWidget(TmpScale)^.get_path);
  Pos := gtk_widget_path_append_type(Path, G_TYPE_NONE);
  gtk_widget_path_iter_set_object_name(Path, Pos, 'trough');
  Pos := gtk_widget_path_append_type(Path, G_TYPE_NONE);
  gtk_widget_path_iter_set_object_name(Path, Pos, 'slider');
  Ctx := gtk_style_context_new;
  gtk_style_context_set_path(Ctx, Path);
  KnobMinW := 0;
  KnobMinH := 0;
  gtk_style_context_get(Ctx, GTK_STATE_FLAG_NORMAL, ['min-width', @KnobMinW, 'min-height', @KnobMinH, nil]);
  g_object_unref(Ctx);
  gtk_widget_path_unref(Path);
  gtk_widget_destroy(TmpWin);
  Result := Max(KnobMinW, KnobMinH);

  if Result < GTKMINIMUMSIZE + 2 then
    Result := GTKMINIMUMSIZE + 2;

  Gtk3WidgetSet.TrackBarKnobSize := Result;
end;

function LCLGtkScaleFocusCB(widget: PGtkWidget; event: PGdkEventFocus; data: gpointer): gboolean; cdecl;
begin
  Result := gtk_false;
  widget^.queue_draw;
end;

function LCLGtkScaleEventCB(widget: PGtkWidget; event: PGdkEvent; data: gpointer): gboolean; cdecl;
begin
  Result := gtk_false;

  if (event = nil) or (event^.type_ <> GDK_KEY_PRESS) then
    exit;

  case event^.key.keyval of
    GDK_KEY_Up, GDK_KEY_Down, GDK_KEY_Left, GDK_KEY_Right,
    GDK_KEY_Page_Up, GDK_KEY_Page_Down, GDK_KEY_Home, GDK_KEY_End:
      Result := LCLGtkScaleKeyPressCB(widget, @event^.key, nil);
  end;

end;

function LCLGtkScaleNew(AOrientation: TGtkOrientation; ACanFocus: Boolean): PGtkWidget;
var
  KnobSize: gint;
begin
  Result := PGtkWidget(TGtkDrawingArea.new);
  Result^.add_events(1 shl Ord(GDK_BUTTON_PRESS_MASK) or
    1 shl Ord(GDK_BUTTON_RELEASE_MASK) or 1 shl Ord(GDK_POINTER_MOTION_MASK) or
    1 shl Ord(GDK_SCROLL_MASK) or 1 shl Ord(GDK_KEY_PRESS_MASK) or
    1 shl Ord(GDK_FOCUS_CHANGE_MASK) or 1 shl Ord(GDK_ENTER_NOTIFY_MASK) or 1 shl Ord(GDK_LEAVE_NOTIFY_MASK));

  Result^.set_can_focus(ACanFocus);
  if AOrientation = GTK_ORIENTATION_HORIZONTAL then
    gtk_style_context_add_class(Result^.get_style_context, 'horizontal')
  else
    gtk_style_context_add_class(Result^.get_style_context, 'vertical');

  gtk_style_context_add_class(Result^.get_style_context, 'scale');

  KnobSize := LCLGtkScaleQueryKnobSize(AOrientation);
  g_object_set_data(PGObject(Result), 'lcl-scale-knob-size', Pointer(PtrInt(KnobSize)));

  g_signal_connect_data(Result, 'event', TGCallback(@LCLGtkScaleEventCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'draw', TGCallback(@LCLGtkScaleDrawCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'button-press-event', TGCallback(@LCLGtkScaleButtonPressCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'button-release-event', TGCallback(@LCLGtkScaleButtonReleaseCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'motion-notify-event', TGCallback(@LCLGtkScaleMotionCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'scroll-event', TGCallback(@LCLGtkScaleScrollCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'key-press-event', TGCallback(@LCLGtkScaleKeyPressCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'focus-in-event', TGCallback(@LCLGtkScaleFocusCB), nil, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'focus-out-event', TGCallback(@LCLGtkScaleFocusCB), nil, nil, G_CONNECT_DEFAULT);
end;

{ TGtk3TrackBar }

function TGtk3TrackBar.GetReversed: Boolean;
begin
  Result := False;
  if IsWidgetOK and
     (g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_scale_get_type)) then
    Result := PGtkScale(Widget)^.get_inverted
  else
  if Assigned(LCLObject) and (LCLObject is TCustomTrackBar) then
    Result := TCustomTrackBar(LCLObject).Reversed;
end;

procedure TGtk3TrackBar.SetReversed(AValue: Boolean);
begin
  if IsWidgetOK and
     (g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_scale_get_type)) then
    PGtkScale(Widget)^.set_inverted(AValue)
  else
  if IsWidgetOK then
    Widget^.queue_draw;
end;

function TGtk3TrackBar.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  ATrack: TCustomTrackBar;
begin
  ATrack := TCustomTrackBar(LCLObject);
  FWidgetType := FWidgetType + [wtTrackBar];
  FOrientation := ATrack.Orientation;
  Result := LCLGtkScaleNew(TGtkOrientation(ATrack.Orientation), not (csNoFocus in ATrack.ControlStyle));
end;

procedure TGtk3TrackBar.SetBounds(ALeft, ATop, AWidth, AHeight: integer);
begin
  inherited SetBounds(ALeft, ATop, AWidth, AHeight);
end;

function TGtk3TrackBar.GetTrackBarOrientation: TTrackBarOrientation;
begin
  Result := FOrientation;
end;

procedure TGtk3TrackBar.SetScalePos(AValue: TTrackBarScalePos);
begin
  if IsWidgetOK and
     (g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_scale_get_type)) then
    PGtkScale(Widget)^.set_value_pos(TGtkPositionType(AValue))
  else
  if IsWidgetOK then
    Widget^.queue_draw;
end;

procedure TGtk3TrackBar.SetShowSelRange(AValue: Boolean);
begin
  if IsWidgetOK and
     (g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_scale_get_type)) then
    PGtkScale(Widget)^.set_has_origin(AValue)
  else
  if IsWidgetOK then
    Widget^.queue_draw;
end;

procedure TGtk3TrackBar.SetTickMarks(AValue: TTickMark; ATickStyle: TTickStyle);
var
  i, freq, cnt, fldw: Integer;
  Track: TCustomTrackbar;
  AddMarks: Boolean;
const
  tick_map:array[TTrackBarOrientation,0..1] of TGtkPositionType =
    ((GTK_POS_TOP,GTK_POS_BOTTOM), // trHorizontal
     (GTK_POS_LEFT,GTK_POS_RIGHT) // trVertical
    );

  procedure AddMark(AVal: Integer);
  begin
    if AValue in [tmBoth, tmTopLeft] then
      PGtkScale(Widget)^.add_mark(gDouble(AVal), tick_map[Track.Orientation, 0], nil);
    if AValue in [tmBoth, tmBottomRight] then
      PGtkScale(Widget)^.add_mark(gDouble(AVal), tick_map[Track.Orientation, 1], nil);
  end;

begin
  if not IsWidgetOK then
    Exit;
  if not g_type_check_instance_is_a(PGTypeInstance(Widget), gtk_scale_get_type) then
  begin
    Widget^.queue_draw;
    exit;
  end;
  PGtkScale(Widget)^.set_draw_value(ATickStyle <> tsNone);
  PGtkScale(Widget)^.clear_marks;
  if ATickStyle <> tsNone then
  begin
    Track := TCustomTrackbar(LCLObject);
    if Track.Frequency > 0 then
      freq := Track.Frequency
    else
      freq := 1;
    cnt := round(abs(Track.Max - Track.Min) / freq);
    if Track.Orientation = trHorizontal then
      fldw := Track.Width
    else
      fldw := Track.Height;
    AddMarks := cnt * freq < fldw;
    if AddMarks then
    begin
      i := Track.Min;
      while i <= Track.Max do
      begin
        AddMark(i);
        Inc(i, freq);
      end;
    end else
    begin
      AddMark(Track.Min);
      AddMark(Track.Max);
    end;
  end;
end;

{%endregion 'Custom imlpementation for TTrackbar'}

{ TGtk3ScrollBar }
class procedure TGtk3ScrollBar.ScrollBarValueChanged(adjustment:PGtkAdjustment;data:
  gpointer);cdecl;
var
  scr: TCustomScrollBar;
  Msg: TLMScroll;
begin
  if TGtk3Widget(data).InUpdate then Exit;
  scr := TCustomScrollBar(TGtk3Widget(data).LCLObject);
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  if scr.Kind = sbHorizontal then
    Msg.Msg := LM_HSCROLL
  else
    Msg.Msg := LM_VSCROLL;
  Msg.ScrollCode := SB_THUMBTRACK;
  Msg.Pos := Round(adjustment^.value);
  Msg.ScrollBar := HWND(TGtk3Widget(data));
  TGtk3Widget(data).DeliverMessage(Msg);
end;

function TGtk3ScrollBar.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AScrollbar: TCustomScrollBar;
  ARange: PGtkRange;
begin
  AScrollBar := TCustomScrollBar(LCLObject);
  FWidgetType := FWidgetType + [wtScrollBar];
  Result := PGtkWidget(gtk_scrollbar_new(TGtkOrientation(AScrollBar.Kind), nil));
  ARange := PGtkRange(Result);
  with AScrollBar do
  begin
    ARange^.adjustment^.configure(Position, Min, Max + PageSize,
      SmallChange, LargeChange, PageSize);
    ARange^.adjustment^.set_value(Position);
    g_signal_connect_data(ARange^.adjustment,
         'value-changed', TGCallback(@ScrollBarValueChanged), Self, nil, G_CONNECT_DEFAULT);
  end;
end;

procedure TGtk3ScrollBar.SetParams;
var
  ARange: PGtkRange;
begin
  if not IsWidgetOk then
    exit;
  ARange := PGtkRange(Widget);
  with TCustomScrollbar(LCLObject) do
  begin
    ARange^.adjustment^.configure(Position, Min, Max,
      SmallChange, LargeChange, PageSize);
    ARange^.adjustment^.set_value(Position);
    ARange^.adjustment^.changed;
  end;
end;

{ TGtk3Calendar }

function TGtk3Calendar.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  FWidgetType := [wtWidget, wtCalendar];
  Result := TGtkFrame.new(nil);
  FCentralWidget := TGtkCalendar.new;
  PGtkContainer(Result)^.add(FCentralWidget);
  FCentralWidget^.set_can_focus(True);
end;

procedure TGtk3Calendar.GetDate(out AYear, AMonth, ADay: LongWord);
begin
  AYear := 0;
  AMonth := 0;
  ADay := 0;
  if IsWidgetOk then
    PGtkCalendar(GetContainerWidget)^.get_date(@AYear, @AMonth, @ADay);
end;

procedure TGtk3Calendar.SetDate(const AYear, AMonth, ADay: LongWord);
begin
  if IsWidgetOK then
  begin
    BeginUpdate;
    try
      PGtkCalendar(GetContainerWidget)^.select_month(AMonth, AYear);
      PGtkCalendar(GetContainerWidget)^.select_day(ADay);
    finally
      EndUpdate;
    end;
  end;
end;

procedure TGtk3Calendar.SetDisplayOptions(
  const ADisplayOptions: TGtkCalendarDisplayOptions);
begin
  if IsWidgetOK then
    PGtkCalendar(GetContainerWidget)^.set_display_options(ADisplayOptions);
end;

procedure TGtk3Calendar.OffsetMousePos(const aGlobalX, aGlobalY: double;
  APoint: PPoint);
var
  AToplevel: PGtkWidget;
  OfsX, OfsY, WinX, WinY: gint;
begin
  if not IsWidgetOK then
    Exit;
  AToplevel := GetContainerWidget^.get_toplevel;
  if Assigned(AToplevel) and Gtk3IsGdkWindow(AToplevel^.get_window) and
    GetContainerWidget^.translate_coordinates(AToplevel, 0, 0, @OfsX, @OfsY) and
    Gtk3SafeWindowOrigin(AToplevel^.get_window, @WinX, @WinY) then
  begin
    APoint^.X := Trunc(aGlobalX) - (WinX + OfsX);
    APoint^.Y := Trunc(aGlobalY) - (WinY + OfsY);
  end
  else
    inherited OffsetMousePos(aGlobalX, aGlobalY, APoint);
end;

class procedure TGtk3Calendar.Gtk3CalendarDaySelected({%H-}AWidget: PGtkWidget;
  AData: gpointer); cdecl;
var
  Msg: TLMessage;
begin
  if (AData = nil) or TGtk3Widget(AData).InUpdate then
    Exit;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_CHANGED;
  TGtk3Widget(AData).DeliverMessage(Msg, False);
end;

procedure TGtk3Calendar.InitializeWidget;
begin
  inherited InitializeWidget;
  if not IsDesigning then
    g_signal_connect_data(GetContainerWidget, 'day-selected',
      TGCallback(@Gtk3CalendarDaySelected), Self, nil, G_CONNECT_DEFAULT);
end;

{ TGtk3StaticText }

class function TGtk3StaticText.Gtk3StaticTextDrawBackground(aWidget: PGtkWidget; cr: Pcairo_t; data: gpointer): gboolean; cdecl;
var
  ALCL: TGtk3Widget;
  BgColor: LongWord;
  W, H: gint;
begin
  Result := False;
  ALCL := TGtk3Widget(data);
  if not Assigned(ALCL) or not Assigned(ALCL.LCLObject) then
    exit;
  W := aWidget^.get_allocated_width;
  H := aWidget^.get_allocated_height;
  if (W <= 0) or (H <= 0) then
    exit;
  if csOpaque in ALCL.LCLObject.ControlStyle then
    BgColor := ColorToRGB(ALCL.LCLObject.GetColorResolvingParent)
  else
  if ALCL.LCLObject.Parent <> nil then
    BgColor := ColorToRGB(ALCL.LCLObject.Parent.GetColorResolvingParent)
  else
    BgColor := ColorToRGB(clBtnFace);
  cairo_set_source_rgba(cr, (BgColor and $FF) / 255, ((BgColor shr 8) and $FF) / 255,
    ((BgColor shr 16) and $FF) / 255, 1.0);
  cairo_rectangle(cr, 0, 0, W, H);
  cairo_fill(cr);
end;

procedure TGtk3StaticText.InitializeWidget;
begin
  inherited InitializeWidget;
  g_signal_connect_data(GetContainerWidget, 'draw',
    TGCallback(@Gtk3StaticTextDrawBackground), Self, nil, G_CONNECT_DEFAULT);
end;

function TGtk3StaticText.GetAlignment: TAlignment;
var
  X: gfloat;
  Y: gfloat;
begin
  Result := taLeftJustify;
  if IsWidgetOK then
  begin
    GetLabelWidget^.get_alignment(@X, @Y);
    if X = 1 then
      Result := taRightJustify
    else
    if X = 0.5 then
      Result := taCenter;
  end;
end;

function TGtk3StaticText.GetLabelWidget: PGtkLabel;
begin
  Result := PGtkLabel(PGtkBin(GetContainerWidget)^.get_child);
end;

procedure TGtk3StaticText.OffsetMousePos(const aGlobalX, aGlobalY: double;
  APoint: PPoint);
var
  AWindow: PGdkWindow;
  WinX, WinY: gint;
begin
  AWindow := GetContainerWidget^.get_window;
  if Gtk3IsGdkWindow(AWindow) then
  begin
    Gtk3SafeWindowOrigin(AWindow, @WinX, @WinY);
    APoint^.x := Trunc(aGlobalX) - WinX;
    APoint^.y := Trunc(aGlobalY) - WinY;
  end else
    inherited OffsetMousePos(aGlobalX, aGlobalY, APoint);
end;

function TGtk3StaticText.GetStaticBorderStyle: TStaticBorderStyle;
var
  AShadowType: TGtkShadowType;
begin
  Result := sbsNone;
  if IsWidgetOK then
  begin
    AShadowType := PGtkFrame(Widget)^.get_shadow_type;
    if AShadowType = GTK_SHADOW_ETCHED_IN then
      Result := sbsSingle
    else
    if AShadowType = GTK_SHADOW_IN then
      Result := sbsSunken;
  end;
end;

procedure TGtk3StaticText.SetAlignment(AValue: TAlignment);
begin
  if IsWidgetOk then
    GetLabelWidget^.set_alignment(AGtkJustificationF[AValue], 0);
end;

procedure TGtk3StaticText.SetStaticBorderStyle(AValue: TStaticBorderStyle);
begin
  if IsWidgetOK then
    PGtkFrame(Widget)^.set_shadow_type(StaticBorderShadowMap[AValue]);
end;

function TGtk3StaticText.getText: String;
begin
  Result := '';
  if IsWidgetOk then
    Result := GetLabelWidget^.get_text;
end;

procedure TGtk3StaticText.setText(const AValue: String);
begin
  if IsWidgetOk then
    GetLabelWidget^.set_text(PgChar(AValue));
end;

function TGtk3StaticText.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AStaticText: TCustomStaticText;
  ALabel: PGtkWidget;
begin
  FWidgetType := FWidgetType + [wtStaticText];
  AStaticText := TCustomStaticText(LCLObject);
  Result := TGtkFrame.new('');
  PGtkFrame(Result)^.set_shadow_type(StaticBorderShadowMap[AStaticText.BorderStyle]);
  PGtkFrame(Result)^.set_label_widget(nil);
  FCentralWidget := TGtkEventBox.new;
  PGtkFrame(Result)^.add(FCentralWidget);
  ALabel := TGtkLabel.new('');
  PGtkEventBox(FCentralWidget)^.add(ALabel);
  PGtkLabel(ALabel)^.set_alignment(AGtkJustificationF[AStaticText.Alignment], 0.0);
end;

{ TGtk3ProgressBar }

function TGtk3ProgressBar.GetOrientation: TProgressBarOrientation;
var
  AOrientation: TGtkOrientation;
begin
  Result := pbHorizontal;
  if IsWidgetOk then
  begin
    AOrientation := PGtkOrientable(getContainerWidget)^.get_orientation;
    if AOrientation = GTK_ORIENTATION_HORIZONTAL then
    begin
      if PGtkProgressBar(getContainerWidget)^.get_inverted then
        Result := pbRightToLeft
      else
        Result := pbHorizontal;
    end else
    begin
      if PGtkProgressBar(getContainerWidget)^.get_inverted then
        Result := pbTopDown
      else
        Result := pbVertical;
    end;
  end;
end;

function TGtk3ProgressBar.GetPosition: Integer;
begin
  Result := 0;
  if IsWidgetOk then
    Result := Round(PGtkProgressBar(GetContainerWidget)^.get_fraction);
end;

function TGtk3ProgressBar.GetShowText: Boolean;
begin
  Result := False;
  if IsWidgetOK then
    Result := PGtkProgressBar(GetContainerWidget)^.get_show_text;
end;

function TGtk3ProgressBar.GetStyle: TProgressBarStyle;
begin
  Result := pbstNormal;
  if Assigned(LCLObject) and IsWidgetOk then
    Result := TCustomProgressBar(LCLObject).Style;
end;

procedure TGtk3ProgressBar.SetOrientation(AValue: TProgressBarOrientation);
begin
  if IsWidgetOk then
  begin
    case AValue of
      pbHorizontal,pbRightToLeft:
      begin
        PGtkOrientable(GetContainerWidget)^.set_orientation(GTK_ORIENTATION_HORIZONTAL);
        PGtkProgressBar(GetContainerWidget)^.set_inverted(AValue = pbRightToLeft);
      end;
      pbVertical, pbTopDown:
      begin
        PGtkOrientable(GetContainerWidget)^.set_orientation(GTK_ORIENTATION_VERTICAL);
        PGtkProgressBar(GetContainerWidget)^.set_inverted(AValue = pbVertical);
      end;
    end;
  end;
end;

procedure TGtk3ProgressBar.SetPosition(AValue: Integer);
var
  ABar: TCustomProgressBar;
  fraction: gDouble;
begin
  if not Assigned(LCLObject) or not IsWidgetOK then
    exit;
  ABar := TCustomProgressBar(LCLObject);
  if ((ABar.Max - ABar.Min) <> 0) then
    fraction := (AValue - ABar.Min) / (ABar.Max - ABar.Min)
  else
    fraction := 0;
  PGtkProgressBar(GetContainerWidget)^.set_fraction(fraction);
end;

procedure TGtk3ProgressBar.SetShowText(AValue: Boolean);
begin
  if IsWidgetOK then
    PGtkProgressBar(GetContainerWidget)^.set_show_text(AValue);
end;

function ProgressPulseTimeout(data: gpointer): gboolean; cdecl;
begin
  Result := {%H-}PtrUInt(g_object_get_data(data, 'lclprogressbarstyle')) = 1;
  if Result then
    PGtkProgressBar(Data)^.pulse;
end;

procedure ProgressDestroy(data: gpointer); cdecl;
begin
  g_source_remove({%H-}PtrUInt(data));
end;

procedure TGtk3ProgressBar.SetStyle(AValue: TProgressBarStyle);
begin
  if IsWidgetOk then
  begin
    g_object_set_data(GetContainerWidget,'lclprogressbarstyle', {%H-}Pointer(PtrUInt(Ord(AValue))));
    if AValue = pbstNormal then
    begin
      Position := TCustomProgressBar(LCLObject).Position;
    end else
    begin
      g_object_set_data_full(GetContainerWidget, 'timeout',
        {%H-}Pointer(PtrUInt(g_timeout_add(100, @ProgressPulseTimeout, GetContainerWidget))), @ProgressDestroy);
      PGtkProgressBar(GetContainerWidget)^.pulse;
    end;
  end;
end;

{we must override preferred width since gtk3 have strange opinion about minimum width of progress bar}
procedure get_progress_preferred_width(widget: PGtkWidget; minimum_width: Pgint; natural_width: Pgint); cdecl;
var
  Handle: HWND;
begin
  Handle := HwndFromGtkWidget(Widget);
  if Handle <> 0 then
  begin
    minimum_width^ := TGtk3Widget(Handle).LCLObject.Width;
    natural_width^ := TGtk3Widget(Handle).LCLObject.Width;
  end else
  begin
    minimum_width^ := 0;
    natural_width^ := 0;
    DebugLn('ERROR: get_progress_preferred_width cannot find GtkWidget LCL Handle ....');
  end;
end;

{we must override preferred height since gtk3 have strange opinion about height of progress bar}
procedure get_progress_preferred_height(widget: PGtkWidget; minimum_height: Pgint; natural_height: Pgint); cdecl;
var
  Handle: HWND;
begin
  Handle := HwndFromGtkWidget(Widget);
  if Handle <> 0 then
  begin
    minimum_height^ := TGtk3Widget(Handle).LCLObject.Height;
    natural_height^ := TGtk3Widget(Handle).LCLObject.Height;
    // TODO: get spacing from style property
    // Widget^.get_style_context^.get_style_property();
  end else
  begin
    minimum_height^ := 0;
    natural_height^ := 0;
    DebugLn('ERROR: get_progress_preferred_height cannot find GtkWidget LCL Handle ....');
  end;
end;

function TGtk3ProgressBar.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AProgress: TCustomProgressBar;
begin
  AProgress := TCustomProgressBar(LCLObject);
  if AProgress=nil then ;
  FWidgetType := FWidgetType + [wtProgressBar];
  Result := TGtkEventBox.new;
  FCentralWidget := TGtkProgressBar.new;
  PGtkEventBox(Result)^.add(FCentralWidget);
  FCentralWidget^.set_can_focus(True);
end;

var
  AProgressClassHookInitialized: Boolean = False;

procedure TGtk3ProgressBar.InitializeWidget;
var
  AClass: PGTypeClass;
begin
  inherited InitializeWidget;
  //TODO: move hook check variable code into Gtk3WidgetSet.
  if not AProgressClassHookInitialized then
  begin
    AProgressClassHookInitialized := True;
    AClass := g_type_class_ref(gtk_progress_bar_get_type);
    PGtkWidgetClass(AClass)^.get_preferred_width := @get_progress_preferred_width;
    PGtkWidgetClass(AClass)^.get_preferred_height := @get_progress_preferred_height;
    g_type_class_unref(AClass);
  end;
end;

{ TGtk3Container }

procedure TGtk3Container.SetVisible(AValue: Boolean);
begin
  if not AValue then
  begin
    if [wtNotebook, wtWindow] * WidgetType = [] then
    begin
      Widget^.set_no_show_all(True);
      Widget^.hide;
    end;
  end else
    Widget^.set_no_show_all(False);
  inherited SetVisible(AValue);
end;

procedure TGtk3Container.InitializeWidget;
begin
  inherited InitializeWidget;
  if IsDesigning then
  begin
    g_signal_connect_data(GetContainerWidget, 'button-press-event', TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(GetContainerWidget, 'button-release-event', TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(GetContainerWidget, 'motion-notify-event', TGCallback(@motionNotifyEvent), Self, nil, G_CONNECT_DEFAULT);
  end;
end;

{ TGtk3Page }

procedure TGtk3Page.DoBeforeLCLPaint;
var
  DC: TGtk3DeviceContext;
  NColor: TColor;
begin
  inherited DoBeforeLCLPaint;
  if not Visible then
    exit;
  DC := TGtk3DeviceContext(Context);
  NColor := LCLObject.GetRGBColorResolvingParent;
  if NColor <> clNone then
  begin
    DC.CurrentBrush.Color := NColor;
    DC.fillRect(0, 0, LCLObject.Width, LCLObject.Height);
  end;
end;

procedure TGtk3Page.setText(const AValue: String);
var
  bs:string;
begin
  inherited;
  if Assigned(FPageLabel) then
  begin
    bs:=ReplaceAmpersandsWithUnderscores(Avalue);
    FPageLabel^.set_text_with_mnemonic(PChar(bs));
  end;
end;

function TGtk3Page.GetCloseButtonVisible: boolean;
begin
  Result := Assigned(FCloseButton) and FCloseButton^.is_visible;
end;

procedure TGtk3Page.SetCloseButtonVisible(AValue: boolean);
begin
  if AValue then
  begin
    EnsureCloseButton;
    FCloseButton^.set_visible(True);
  end else
  begin
    if FCloseButton <> nil then
      FCloseButton^.set_visible(False);
  end;
end;

class procedure TGtk3Page.TabSheetLayoutSizeAllocate(
  AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl;
var
  HSize,VSize: integer;
  uWidth, uHeight: guint;
  aCtl: TGtk3Widget;
  {$IF DEFINED(GTK3DEBUGLAYOUT) OR DEFINED(GTK3DEBUGRESIZE)}
  FWAlloc: TGtkAllocation;
  {$ENDIF}
begin
  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(TGtk3Widget(Data).LCLObject) then
    writeln(Format('TabSheetLayoutSizeAllocate %s alloc=%dx%d mapped=%s',
      [dbgsName(TGtk3Widget(Data).LCLObject), AGdkRect^.width, AGdkRect^.height,
       BoolToStr(AWidget^.get_mapped, True)]));
  {$ENDIF}
  if not AWidget^.get_mapped then
    exit;

  HSize := AGdkRect^.Width;
  VSize := AGdkRect^.Height;

  PGtkLayout(aWidget)^.get_size(@uWidth, @uHeight);
  aCtl := TGtk3Widget(Data);

  {$IF DEFINED(GTK3DEBUGLAYOUT) OR DEFINED(GTK3DEBUGRESIZE)}
  if Assigned(ACtl.LCLObject) then
  begin
    TGtk3Page(ACtl).FWidget^.get_allocation(@FWAlloc);
    writeln(Format('TabSheetLayoutSizeAllocate %s  FCentral(gdk) w=%d h=%d  FWidget(Box) w=%d h=%d  LCL ClientH=%d',
      [dbgsName(ACtl.LCLObject), AGdkRect^.width, AGdkRect^.height,
       FWAlloc.width, FWAlloc.height,
       ACtl.LCLObject.ClientHeight]),' InUpdate=',ACtl.InUpdate);
  end;
  {$ENDIF}

  if (uWidth <> HSize) or (uHeight <> VSize) then
  begin
    PGtkLayout(aWidget)^.set_size(HSize, VSize);
    // Calling TabSheet.DoAdjustClientRectChange is wrong: TGtk3Page.getClientRect
    // delegates to TGtk3NoteBook.getClientRect, but LCL FClientRect for the
    // TabSheet is never updated from the page side. Call Parent (TPageControl)
    // .DoAdjustClientRectChange instead, because GtkLayout size IS actually changed.
    if not ACtl.InUpdate and Assigned(ACtl.LCLObject.Parent) then
    begin
      ACtl.LCLObject.InvalidateClientRectCache(True);
      {$IFDEF GTK3USEDEFERREDRESIZING}
      Gtk3SaveClientSizeNotification(ACtl.LCLObject.Parent);
      {$ELSE}
      ACtl.LCLObject.Parent.DoAdjustClientRectChange(True);
      {$ENDIF GTK3USEDEFERREDRESIZING}
    end;
  end;
end;

class procedure TGtk3Page.CentralWidgetMapped(AWidget: PGtkWidget; Data: gpointer); cdecl;
var
  ACtl: TGtk3Widget;
  AAlloc: TGtkAllocation;
begin
  ACtl := TGtk3Widget(Data);
  if ACtl.InUpdate then
    Exit;
  AWidget^.get_allocation(@AAlloc);
  if (AAlloc.width <= 1) or (AAlloc.height <= 1) then
    Exit;
  if ACtl.LCLObject.ClientRectNeedsInterfaceUpdate then
    ACtl.LCLObject.DoAdjustClientRectChange;
end;

class function TGtk3Page.TabCloseClicked(aWidget: PGtkWidget; aEvent: PGdkEvent;
  aData: gPointer): gboolean; cdecl;
begin
  Result := False;
  if (aEvent <> nil) and (aEvent^.type_ = GDK_BUTTON_PRESS) and
     (aEvent^.button.button = 1) then
  begin
    with TCustomTabControl(TCustomPage(TGtk3Page(aData).LCLObject).Parent) do
      DoCloseTabClicked(TCustomPage(TGtk3Page(aData).LCLObject));
    Result := True;
  end;
end;

class function TGtk3Page.TabCloseEnter(aWidget: PGtkWidget;
  aEvent: PGdkEventCrossing; aData: gPointer): gboolean; cdecl;
begin
  gtk_widget_set_state_flags(aWidget, [GTK_STATE_FLAG_PRELIGHT], False);
  Result := False;
end;

class function TGtk3Page.TabCloseLeave(aWidget: PGtkWidget;
  aEvent: PGdkEventCrossing; aData: gPointer): gboolean; cdecl;
begin
  gtk_widget_unset_state_flags(aWidget, [GTK_STATE_FLAG_PRELIGHT]);
  Result := False;
end;

procedure TGtk3Page.ConnectSizeAllocateSignal(ToWidget: PGtkWidget);
begin
  g_signal_connect_data(FCentralWidget,'size-allocate',TGCallback(@TabSheetLayoutSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FCentralWidget,'map',TGCallback(@CentralWidgetMapped), Self, nil, G_CONNECT_DEFAULT);
end;

procedure TGtk3Page.EnsureCloseButton;
var
  image: PGtkImage;
  AMonitor: PGdkMonitor;
  AScaleFactor: gint;
  AIconSize: TGtkIconSize;
  ACSSProvider: PGtkCssProvider;
  AStyleCtx: PGtkStyleContext;
begin
  if FCloseButton <> nil then
    exit;
  AScaleFactor := 1;
  AMonitor := gdk_display_get_primary_monitor(gdk_display_get_default);
  if Assigned(AMonitor) then
    AScaleFactor := AMonitor^.get_scale_factor;
  if (AScaleFactor > 1) or (Screen.PixelsPerInch > 100) then
    AIconSize := GTK_ICON_SIZE_LARGE_TOOLBAR
  else
    AIconSize := GTK_ICON_SIZE_SMALL_TOOLBAR;
  image := gtk_image_new_from_icon_name('window-close', AIconSize);
  FCloseButton := PGtkWidget(gtk_event_box_new);
  gtk_event_box_set_visible_window(PGtkEventBox(FCloseButton), True);
  gtk_event_box_set_above_child(PGtkEventBox(FCloseButton), True);
  gtk_container_add(PGtkContainer(FCloseButton), image);
  gtk_widget_set_name(FCloseButton, 'tab-close-button');
  gtk_widget_add_events(FCloseButton,
    Ord(GDK_BUTTON_PRESS_MASK) or
    Ord(GDK_ENTER_NOTIFY_MASK) or
    Ord(GDK_LEAVE_NOTIFY_MASK));
  ACSSProvider := gtk_css_provider_new;
  gtk_css_provider_load_from_data(ACSSProvider,
    '#tab-close-button { background-color: rgba(0,0,0,0); border-radius: 3px; transition: none; }' +
    '#tab-close-button:hover { background-color: alpha(@theme_fg_color, 0.15); transition: none; }', -1, nil);
  AStyleCtx := FCloseButton^.get_style_context;
  AStyleCtx^.add_provider(PGtkStyleProvider(ACSSProvider), GTK_STYLE_PROVIDER_PRIORITY_USER);
  g_object_unref(ACSSProvider);
  g_object_set_data(FCloseButton, 'lclwidget', Self);
  g_signal_connect_data(FCloseButton, 'button-press-event', TGCallback(@TabCloseClicked), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FCloseButton, 'enter-notify-event', TGCallback(@TabCloseEnter), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FCloseButton, 'leave-notify-event', TGCallback(@TabCloseLeave), Self, nil, G_CONNECT_DEFAULT);
  FPageBox^.pack_end(FCloseButton, False, False, 0);
  FCloseButton^.show_all;
end;

procedure TGtk3Page.EnsureImageWidget;
begin
  if FImageWidget <> nil then
    exit;
  FImageWidget := TGtkImage.new;
  g_object_set_data(FImageWidget, 'lclwidget', Self);
  FPageBox^.pack_start(FImageWidget, False, False, 0);
  gtk_box_reorder_child(PGtkBox(FPageBox), PGtkWidget(FImageWidget), 0);
  FImageWidget^.show;
end;

function TGtk3Page.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  FWidgetType := FWidgetType + [wtLayout];
  FPageBox := TGtkBox.new(GTK_ORIENTATION_HORIZONTAL, 4);
  FImageWidget := nil;
  FCloseButton := nil;

  if Params.Caption <> '' then
    FPageLabel := TGtkLabel.new(PChar(ReplaceAmpersandsWithUnderscores(Params.Caption)))
  else
    FPageLabel := TGtkLabel.new(' ');
  FPageLabel^.set_use_underline(True);
  FPageBox^.pack_start(FPageLabel, False, False, 0);
  FPageLabel^.show;
  FPageBox^.show;

  Self.FHasPaint := True;
  FPageBox^.ref;

  g_object_set_data(FPageBox, 'lclwidget', Self);
  g_object_set_data(FPageLabel, 'lclwidget', Self);

  Result := TGtkBox.new(GTK_ORIENTATION_HORIZONTAL, 0);
  Result^.ref;
  FCentralWidget := PGtkWidget(LCLGtkLayoutNew);
  FCentralWidget^.set_app_paintable(True);
  PGtkBox(Result)^.pack_start(FCentralWidget, True, True, 0);
  FCentralWidget^.set_has_window(True);
  if not (csDesigning in LCLObject.ComponentState) then
    g_object_set(PGObject(FCentralWidget), 'resize-mode', [GTK_RESIZE_QUEUE, nil]);
  gtk_layout_set_size(PGtkLayout(FCentralWidget), 1, 1);

  if Assigned(LCLObject.Parent) then
    SetLabelAngle(TCustomTabControl(LCLObject.Parent).TabPosition);
end;

procedure TGtk3Page.DestroyWidget;
var
  AContent: PGtkWidget;
begin
  // the tab widgets carry a back reference to Self too
  Gtk3ClearLCLWidgetData(FPageBox);
  Gtk3ClearLCLWidgetData(FPageLabel);
  Gtk3ClearLCLWidgetData(FImageWidget);
  Gtk3ClearLCLWidgetData(FCloseButton);
  // unref it to allow it to be destroyed
  FPageBox^.unref;
  AContent := FWidget;
  inherited DestroyWidget;
  if AContent <> nil then
    g_object_unref(PGObject(AContent));
end;

destructor TGtk3Page.Destroy;
begin
  g_idle_remove_by_data(fCentralWidget);
  inherited Destroy;
end;

function TGtk3Page.ClientToScreen(var P: TPoint): boolean;
begin
  //parent already contains correct clientRect
  if Assigned(LCLObject.Parent) then
    Result := TGtk3Widget(LCLObject.Parent.Handle).ClientToScreen(P)
  else
    Result := inherited ClientToScreen(P);
end;

function TGtk3Page.getClientOffset: TPoint;
begin
  Result := Point(0, 0);
end;

function TGtk3Page.getClientRect: TRect;
var
  AParent: PGtkWidget;
  AParentObject, ACtl: TGtk3Widget;
  Notebook: PGtkWidget;
  OuterNotebook: PGtkWidget;
  Alloc: TGtkAllocation;
  vX, vY: integer;
  Translated: Boolean;
begin
  Alloc := Default(TGtkAllocation);
  Notebook := nil;
  OuterNotebook := nil;
  AParent := nil;
  AParentObject := nil;
  vX := 0;
  vY := 0;
  Translated := False;

  Result := Rect(0, 0, 0, 0);

  //20260307 - finally fixed discrepancy, let always parent notebook
  //return clientRect which is 100% accurate, because of triggering
  //Parent.DoAdjustClientRect change when content size is changed in TabSheetLayoutSizeAllocate.
  //If Parent is not TCustomTabControl, then nuclear option below should trigger. zeljan
  if (not WidgetMapped) or (Assigned(LCLObject.Parent) and (LCLObject.Parent is TCustomTabControl)) then
  begin
    if Assigned(LCLObject.Parent) and LCLObject.Parent.HandleAllocated then
      Exit(TGtk3Widget(LCLObject.Parent.Handle).getClientRect);
    AParent := Widget^.get_parent;
    AParentObject := TGtk3Widget(HwndFromGtkWidget(AParent));
    if AParentObject <> nil then
      Result := AParentObject.getClientRect
    else
      Result := inherited getClientRect;
    Exit;
  end;

  if not Assigned(FCentralWidget) then
  begin
    Result := inherited getClientRect;
    Exit;
  end;

  gtk_widget_get_allocation(FCentralWidget, @Alloc);

  (*This killed me for weeks:
   Translate (0,0) of FCentralWidget into the GtkNotebook coordinate system.
   (vX, vY) is where the content area starts relative to the notebook origin,
   i.e. the tab-bar width (LEFT tabs) or height (TOP tabs) including CSS borders.
   GTK3 over-allocates FCentralWidget to the full notebook rect when the tab bar
   precedes the content (TOP: vY > 0, LEFT: vX > 0). Subtracting the offsets
   gives the true client dimensions available to LCL children.
   For BOTTOM/RIGHT tabs the content starts at (0,0) so vX=vY=0 and the
   allocation is already correct - the subtraction is a no-op. zeljan*)
  Notebook := gtk_widget_get_ancestor(FCentralWidget, gtk_notebook_get_type());
  OuterNotebook := nil;
  {Gtk reports wrong size if we have GtkNotebook inside GtkNotebook,
  so translation MUST be called ONLY in case our notebook parent is
  another GtkNotebok direct parent. This is gtk bug, so this is how we pass it.}
  if Assigned(Notebook) then
    OuterNotebook := gtk_widget_get_ancestor(
      gtk_widget_get_parent(Notebook), gtk_notebook_get_type());
  Translated := Assigned(Notebook) and Assigned(OuterNotebook) and
      gtk_widget_translate_coordinates(FCentralWidget, Notebook, 0, 0, @vX, @vY);
  if Translated then
  begin
    Result := Rect(0, 0, Alloc.width - vX, Alloc.height - vY);
  end else
    Result := Rect(0, 0, Alloc.width, Alloc.height);

  {$IFDEF GTK3DEBUGLAYOUT}
  writeln(Format('getClientRect[TGtk3Page] %s: ' +
    'CW_w=%d CW_h=%d  NB=%s OutNB=%s  vX=%d vY=%d  translated=%s  -> w=%d h=%d',
    [dbgsName(LCLObject), Alloc.width, Alloc.height,
     dbghex(PtrUInt(Notebook)), dbghex(PtrUInt(OuterNotebook)),
     vX, vY, BoolToStr(Translated, 'YES', 'no'),
     Result.Right, Result.Bottom]));
  {$ENDIF}
end;

procedure TGtk3Page.setTabImage(aBitmap: TBitmap);
var
  APixBuf: PGdkPixbuf;
begin
  if Assigned(aBitmap) then
    APixBuf := TGtk3Image(aBitmap.Handle).Handle^.copy
  else
    APixBuf := nil;
  if APixBuf = nil then
  begin
    if FImageWidget <> nil then
    begin
      FImageWidget^.set_from_pixbuf(nil);
      FImageWidget^.set_visible(False);
    end;
  end else
  begin
    EnsureImageWidget;
    FImageWidget^.set_from_pixbuf(APixBuf);
    FImageWidget^.set_visible(True);
    APixBuf^.unref;
  end;
end;

procedure TGtk3Page.SetLabelAngle(const ATabPosition: TTabPosition);
begin
  if not Assigned(FPageLabel) then
    exit;
  case ATabPosition of
    tpLeft:   FPageLabel^.set_angle(90.0);
    tpRight:  FPageLabel^.set_angle(270.0);
  else
    FPageLabel^.set_angle(0.0);
  end;
  case ATabPosition of
    tpLeft, tpRight:
    begin
      FPageLabel^.set_margin_start(0);
      FPageLabel^.set_margin_end(0);
      FPageLabel^.set_margin_top(4);
      FPageLabel^.set_margin_bottom(4);
    end;
  else
    FPageLabel^.set_margin_top(0);
    FPageLabel^.set_margin_bottom(0);
    FPageLabel^.set_margin_start(4);
    FPageLabel^.set_margin_end(4);
  end;
end;

{ TGtk3NoteBook }

function NotebookPageRealToLCLIndex(const ATabControl: TCustomTabControl; AIndex: integer): integer;
var
  I: Integer;
begin
  Result := AIndex;
  if csDesigning in ATabControl.ComponentState then exit;
  I := 0;
  while (I < ATabControl.PageCount) and (I <= Result) do
  begin
    if not ATabControl.Page[I].TabVisible then Inc(Result);
    Inc(I);
  end;
end;

//Issue 42065:Called via g_idle_add after GtkNotebookAfterSwitchPage returns.
//AData is FCentralWidget (GtkLayout) of the notebook; the flag and target
//focus widget are stored on it via g_object_set_data. FCentralWidget was
//g_object_ref'd before g_idle_add so its memory is valid here even if the
//widget was destroyed. Always unref at the end.
function Gtk3FocusAfterTabSwitch(AData: Pointer): gboolean; cdecl;
var
  ACentralWidget: PGtkWidget;
  W: PGtkWidget;
begin
  Result := False;
  ACentralWidget := PGtkWidget(AData);
  if ACentralWidget = nil then
    exit;
  try
    //Always clear in-progress flag first so MoveTabFocus is re-enabled.
    if not Gtk3IsWidget(ACentralWidget) then
      exit;
    g_object_set_data(ACentralWidget, 'lcl-tab-switch-active', nil);
    W := PGtkWidget(g_object_get_data(ACentralWidget, 'lcl-tab-focus-widget'));
    g_object_set_data(ACentralWidget, 'lcl-tab-focus-widget', nil);
    if W = nil then
      exit;
    if not (W^.get_realized and W^.get_visible) then
      exit;
    if W^.has_focus then
      exit;
    W^.grab_focus;
  finally
    if W <> nil then
      g_object_unref(PGObject(W));
    g_object_unref(PGObject(ACentralWidget));
  end;
end;

procedure GtkNotebookAfterSwitchPage(widget: PGtkWidget; {%H-}page: PGtkWidget; pagenum: integer; data: gPointer); cdecl;
var
  Mess: TLMNotify;
  NMHdr: tagNMHDR;
  LCLPageIndex: Integer;
  ATabCtl: TCustomTabControl;
  AParentForm: TCustomForm;
  Pg: TCustomPage;
  ACtl: TWinControl;
  W: PGtkWidget;
  OldW: PGtkWidget;
begin
  if widget=nil then ;
  if TGtk3Widget(Data).InUpdate then
    exit;
  {page is deleted}
 { DebugLn('GtkNotebookAfterSwitchPage ');
  if TGtk3NoteBook(Data).getPagesCount < TCustomTabControl(TGtk3NoteBook(Data).LCLObject).PageCount then
  begin
    DebugLn('GtkNotebookAfterSwitchPage PageIsDeleted');
    exit;
  end;}
  FillChar(Mess{%H-}, SizeOf(Mess), 0);
  Mess.Msg := LM_NOTIFY;
  FillChar(NMHdr{%H-}, SizeOf(NMHdr), 0);
  NMHdr.code := TCN_SELCHANGE;
  NMHdr.hwndFrom := HWND(TGtk3Widget(Data));
  LCLPageIndex := NotebookPageRealToLCLIndex(TCustomTabControl(TGtk3Widget(Data).LCLObject), pagenum);  //use this to set pageindex to the correct page.
  NMHdr.idFrom := LCLPageIndex;
  Mess.NMHdr := @NMHdr;
  TGtk3Widget(Data).DeliverMessage(Mess);
  {Issue #42065:Capture the target widget NOW synchronously before GTK3's post-switch-page
   processing can move focus to the notebook and override ActiveControl.}
  W := nil;
  ATabCtl := TCustomTabControl(TGtk3NoteBook(Data).LCLObject);
  AParentForm := GetParentForm(ATabCtl);
  if Assigned(AParentForm) and (AParentForm.ActiveControl is TWinControl) then
  begin
    if ATabCtl.PageIndex >= 0 then
      Pg := ATabCtl.Page[ATabCtl.PageIndex]
    else
      Pg := nil;
    if Assigned(Pg) then
    begin
      ACtl := TWinControl(AParentForm.ActiveControl);
      if Pg.ContainsControl(ACtl) and ACtl.HandleAllocated and not (ACtl is TCustomPage) then
        W := TGtk3Widget(ACtl.Handle).GetContainerWidget;
    end;
  end;
  {Issue #42065: Always set flag and idle regardless of W: suppresses MoveTabFocus->PerformTab
   during the GTK class handler AND during WMSetFocus's inherited delegation.
   Without this, a second visit to an empty tab leaves ActiveControl outside the
   TabControl, and on the return switch the flag is absent -> MoveTabFocus fires
   and corrupts focus before MaybeSelectFirstControlOnPage can correct it.
   Gtk3FocusAfterTabSwitch handles W=nil correctly (clears flag and exits).}
  g_object_set_data(TGtk3NoteBook(Data).FCentralWidget,
    'lcl-tab-switch-active', Pointer(1));
  OldW := PGtkWidget(g_object_get_data(TGtk3NoteBook(Data).FCentralWidget, 'lcl-tab-focus-widget'));
  if OldW <> nil then
    g_object_unref(PGObject(OldW));
  g_object_set_data(TGtk3NoteBook(Data).FCentralWidget,
    'lcl-tab-focus-widget', W);
  if W <> nil then
    g_object_ref(PGObject(W));
  g_object_ref(PGObject(TGtk3NoteBook(Data).FCentralWidget));
  g_idle_add(@Gtk3FocusAfterTabSwitch, TGtk3NoteBook(Data).FCentralWidget);
end;

function BackNoteBookSignal(AData: Pointer): gboolean; cdecl;
var
  AWidget: PGtkNotebook;
  {$IFDEF GTK3DEBUGNOTEBOOK}
  APageNum: PtrInt;
  {$ENDIF}
  ACurrentPage: gint;
begin
  Result := False;
  AWidget := PGtkNoteBook(AData);
  //AWidget was g_object_ref'd before g_idle_add so its memory is valid here
  //even if the GTK widget was destroyed before the idle fired. Always unref.
  try
    if not Gtk3IsWidget(AWidget) then
      exit;
    if g_object_get_data(AWidget,'switch-page-signal-stopped') <> nil then
    begin
      Result := True;
      {$IFDEF GTK3DEBUGNOTEBOOK}
      APageNum := {%H-}PtrInt(g_object_get_data(AWidget,'switch-page-signal-stopped'));
      {$ENDIF}
      ACurrentPage := AWidget^.get_current_page;
      g_object_set_data(AWidget,'switch-page-signal-stopped', nil);
      {$IFDEF GTK3DEBUGNOTEBOOK}
      DebugLn('BackNoteBookSignal back notebook switch-page signal currpage=',dbgs(AWidget^.get_current_page),' blockedPage ',dbgs(APageNum));
      {$ENDIF}
      if ACurrentPage<0 then ;
      // must hook into notebook^.priv to unlock APageNum
      // AWidget^.set_current_page(AWidget^.get_current_page);
      // g_object_thaw_notify(AWidget^.get_nth_page(AWidget^.get_current_page));
      // PGtkFixed(AWidget^.get_nth_page(AWidget^.get_current_page))^.
      // g_signal_emit_by_name(AWidget,'switch-page',[AWidget^.get_nth_page(APageNum), APageNum, gPointer(HwndFromGtkWidget(AWidget)), nil{AWidget, True, gPointer(HwndFromGtkWidget(AWidget))}]);
      // AWidget^.notify('page');
      // g_signal_stop_emission_by_name(AWidget, 'switch-page');
      // g_signal_emit_by_name(AWidget,'switch-page',[G_TYPE_NONE, AWidget, AWidget^.get_nth_page(AWidget^.get_current_page), AWidget^.get_current_page, gPointer(HwndFromGtkWidget(AWidget))]);
    end;
    g_idle_remove_by_data(AData);
  finally
    g_object_unref(PGObject(AWidget));
  end;
end;

procedure GtkNotebookSwitchPage(widget: PGtkWidget; {%H-}page: PGtkWidget; pagenum: integer; data: gPointer); cdecl;
var
  Mess: TLMNotify;
  NMHdr: tagNMHDR;
  c1,c2:integer;
begin
  if TGtk3Widget(Data).InUpdate then
    exit;
  {$IFDEF GTK3DEBUGNOTEBOOK}
  DebugLn('GtkNotebookSwitchPage Data ',dbgHex({%H-}PtrUInt(Data)),' Realized ',dbgs(Widget^.get_realized),' pageNum=',dbgs(pageNum));
  {$ENDIF}

  {page is deleted}
 { c1:=TGtk3NoteBook(Data).getPagesCount;
  c2:=TCustomTabControl(TGtk3NoteBook(Data).LCLObject).PageCount;
  if c1 < c2 then
  begin
    DebugLn('GtkNotebookSwitchPage PageIsDeleted ');
    exit;
  end;}

  FillChar(Mess{%H-}, SizeOf(Mess), 0);
  Mess.Msg := LM_NOTIFY;
  FillChar(NMHdr{%H-}, SizeOf(NMHdr), 0);
  NMHdr.code := TCN_SELCHANGING;
  NMHdr.hwndFrom := HWND(TGtk3Widget(Data));
  NMHdr.idFrom := NotebookPageRealToLCLIndex(TCustomTabControl(TGtk3Widget(Data).LCLObject), pagenum);  //use this to set pageindex to the correct page.
  // DebugLn('LCLObject ',dbgsName(TGtk3Widget(Data).LCLObject),' IdFrom ',dbgs(NMHdr.idFrom));
  Mess.NMHdr := @NMHdr;
  Mess.Result := 0;
  // DebugLn('LCLObject ',dbgsName(TGtk3Widget(Data).LCLObject),' sending message ....');
  TGtk3Widget(Data).DeliverMessage(Mess);
  if Mess.Result <> 0 then
  begin
    g_object_set_data(Widget,'switch-page-signal-stopped', {%H-}GPointer(pageNum));
    g_signal_stop_emission_by_name(PGObject(Widget), 'switch-page');
    // GtkNotebookAfterSwitchPage(Widget, page, pagenum, data);
    g_object_ref(PGObject(Widget));
    g_idle_add(@BackNoteBookSignal, Widget);
    Exit;
  end;
end;

class function TGtk3NoteBook.NotebookMouseScroll(AWidget: PGtkWidget;
  AEvent: PGdkEventScroll; AData: gpointer): gboolean; cdecl;
var
  Notebook: PGtkNotebook;
begin
  Notebook := PGtkNotebook(AWidget);
  // Check the scroll direction
  case AEvent^.direction of
    GDK_SCROLL_UP: Notebook^.prev_page;
    GDK_SCROLL_DOWN: Notebook^.next_page;
  end;
  Result := True;
end;

function TGtk3NoteBook.GtkEventMouse(Sender: PGtkWidget; Event: PGdkEvent): Boolean; cdecl;
var
  ActiveSheet: TTabSheet;
  P: TPoint;
  PM: TPopupMenu;
  MsgUp: TLMMouse;
  NoteBookWidget: PGtkNotebook;
  ContentPage: PGtkWidget;
  cx, cy: gint;
begin
  // Fix for GDK_BUTTON_RELEASE: if we already synthesised LM_RBUTTONUP from
  // the press handler, consume the real release (which may arrive if the gesture
  // theory is wrong or the GTK version differs) to prevent a double OnMouseUp.
  if (Event^.type_ = GDK_BUTTON_RELEASE) and (Event^.button.button = 3) and
     (LCLObject is TPageControl) and FRightClickUpPending then
  begin
    FRightClickUpPending := False;
    Exit(True); // synthetic up was already delivered from button-press
  end;

  Result := inherited GtkEventMouse(Sender, Event);

  if (Event^.type_ = GDK_BUTTON_PRESS) and (Event^.button.button = 3) and
     (LCLObject is TPageControl) then
  begin
    if not Result and (TCustomTabControl(LCLObject).PopupMenu = nil)
      and (LCLObject is TPageControl) then
    begin
      ActiveSheet := TPageControl(LCLObject).ActivePage;
      if Assigned(ActiveSheet) then
      begin
        PM := ActiveSheet.PopupMenu;
        if Assigned(PM) and PM.AutoPopup then
        begin
          PM.PopupComponent := ActiveSheet;
          P := Point(Round(Event^.button.x_root), Round(Event^.button.y_root));
          PM.Popup(P.X, P.Y);
          Result := True; // popup handled from button-press
        end;
      end;
    end;

    if not Result then
    begin
      //Synthesise LM_RBUTTONUP with LCL-client coords (same convention as
      //OffsetMousePos override). Subtract the content-area offset so that
      //IndexOfPageAt(X,Y) in NotebookMouseUp receives the same coordinate
      //space that GetTabIndexAtPos class function expects.
      NoteBookWidget := PGtkNotebook(GetContainerWidget);
      cx := 0;
      cy := 0;
      if (NoteBookWidget <> nil) and (NoteBookWidget^.get_n_pages > 0) then
      begin
        ContentPage := NoteBookWidget^.get_nth_page(NoteBookWidget^.get_current_page);
        if Assigned(ContentPage) then
          ContentPage^.translate_coordinates(PGtkWidget(NoteBookWidget), 0, 0, @cx, @cy);
      end;
      FillChar(MsgUp{%H-}, SizeOf(MsgUp), 0);
      MsgUp.Msg := LM_RBUTTONUP;
      MsgUp.Keys := MK_RBUTTON;
      MsgUp.XPos := SmallInt(Round(Event^.button.x) - cx);
      MsgUp.YPos := SmallInt(Round(Event^.button.y) - cy);
      FRightClickUpPending := True;
      DeliverMessage(MsgUp, True);
      FRightClickUpPending := False;
    end;

    Result := True;
  end;
end;

function TGtk3NoteBook.GetTabIndexAtPos(const AWidgetPos: TPoint; out APageIndex: integer): TWinControl;
var
  NoteBookWidget: PGtkNotebook;
  TabWidget, PageWidget: PGtkWidget;
  i: integer;
  AList: PGList;
  Allocation: TGtkAllocation;
  gx, gy: gint;
  ARect: TRect;
  APageHandle: HWND;
begin
  Result := nil;
  APageIndex := -1;
  NoteBookWidget := PGtkNotebook(GetContainerWidget);
  if (NotebookWidget=nil) then
    exit;
  Result := nil;
  AList := NoteBookWidget^.get_children;
  try
    for i := 0 to g_list_length(AList) - 1 do
    begin
      PageWidget := NoteBookWidget^.get_nth_page(i);
      if (PageWidget<>nil) then
      begin
        TabWidget := NoteBookWidget^.get_tab_label(PageWidget);
        if TabWidget <> nil then
        begin
          gtk_widget_get_allocation(TabWidget, @Allocation);
          gx := 0;
          gy := 0;
          TabWidget^.translate_coordinates(PGtkWidget(NoteBookWidget), 0, 0, @gx, @gy);
          ARect := Rect(gx, gy, gx + Allocation.width, gy + Allocation.height);
          if PtInRect(ARect, AWidgetPos) then
          begin
            APageHandle := HwndFromGtkWidget(TabWidget);
            if APageHandle > 0 then
              Result := TGtk3Page(APageHandle).LCLObject;
            APageIndex := I;
            break;
          end;
        end;
      end;
    end;
  finally
    if AList <> nil then
      g_list_free(Alist);
  end;
end;

procedure TGtk3NoteBook.OffsetMousePos(const aGlobalX, aGlobalY: double; APoint: PPoint);
var
  NoteBookWidget: PGtkNotebook;
  ContentPage: PGtkWidget;
  cx, cy: gint;
begin
  inherited;
  // Subtract content area origin so that delivered mouse event coords are in
  // LCL-client space (origin = content area top-left), matching what
  // ScreenToClient returns.
  NoteBookWidget := PGtkNotebook(GetContainerWidget);
  if (NoteBookWidget <> nil) and (NoteBookWidget^.get_n_pages > 0) then
  begin
    ContentPage := NoteBookWidget^.get_nth_page(NoteBookWidget^.get_current_page);
    if Assigned(ContentPage) then
    begin
      cx := 0;
      cy := 0;
      ContentPage^.translate_coordinates(PGtkWidget(NoteBookWidget), 0, 0, @cx, @cy);
      dec(APoint^.X, cx);
      dec(APoint^.Y, cy);
    end;
  end;
end;

function TGtk3NoteBook.ClientToScreen(var P: TPoint): Boolean;
var
  NoteBookWidget: PGtkNotebook;
  ContentPage: PGtkWidget;
  cx, cy: gint;
begin
  Result := inherited ClientToScreen(P);
  //Shift by content-area origin so that P=(0,0) maps to the screen position
  //of the tab content area below the tab bar, not the notebook widget top-left.
  //This makes GetClientOrigin return the correct value, which in turn makes
  //TControl.ScreenToClient (used by FindControlAtPosition and NotebookShowTabHint)
  //produce true LCL-client coords instead of widget-local coords.
  NoteBookWidget := PGtkNotebook(GetContainerWidget);
  if (NoteBookWidget <> nil) and (NoteBookWidget^.get_n_pages > 0) then
  begin
    ContentPage := NoteBookWidget^.get_nth_page(NoteBookWidget^.get_current_page);
    if Assigned(ContentPage) then
    begin
      cx := 0;
      cy := 0;
      ContentPage^.translate_coordinates(PGtkWidget(NoteBookWidget), 0, 0, @cx, @cy);
      inc(P.X, cx);
      inc(P.Y, cy);
    end;
  end;
end;

function TGtk3NoteBook.ScreenToClient(var P: TPoint): Integer;
var
  NoteBookWidget: PGtkNotebook;
  ContentPage: PGtkWidget;
  cx, cy: gint;
  {$IFDEF GTK3DEBUGHINTS}
  PBefore: TPoint;
  {$ENDIF}
begin
  {$IFDEF GTK3DEBUGHINTS}
  PBefore := P;
  {$ENDIF}
  Result := inherited ScreenToClient(P);
  //Subtract content-area origin so coords are in LCL-client space
  //(origin = content area top-left, below tab bar), same as OffsetMousePos.
  //NotebookShowTabHint calls IndexOfPageAt(ScreenToClient(Mouse.CursorPos))
  //which then calls GetTabIndexAtPos; GetTabIndexAtPos adds cy back to convert
  //LCL-client => widget-local for tab label hit-testing.
  NoteBookWidget := PGtkNotebook(GetContainerWidget);
  if (NoteBookWidget <> nil) and (NoteBookWidget^.get_n_pages > 0) then
  begin
    ContentPage := NoteBookWidget^.get_nth_page(NoteBookWidget^.get_current_page);
    if Assigned(ContentPage) then
    begin
      cx := 0;
      cy := 0;
      ContentPage^.translate_coordinates(PGtkWidget(NoteBookWidget), 0, 0, @cx, @cy);
      dec(P.X, cx);
      dec(P.Y, cy);
    end;
  end;
  {$IFDEF GTK3DEBUGHINTS}
  writeln('TGtk3NoteBook.ScreenToClient: screenIn=',PBefore.X,',',PBefore.Y,
    ' cx=',cx,' cy=',cy,' clientOut=',P.X,',',P.Y);
  {$ENDIF}
end;

function TGtk3NoteBook.GtkEventMouseMove(Sender: PGtkWidget; Event: PGdkEvent
  ): Boolean; cdecl;
var
  Msg: TLMMouseMove;
  MousePos, WidgetPos: TPoint;
  ADisplay: PGdkDisplay;
  ASeat: PGdkSeat;
  ADevice: PGdkDevice;
  X, Y: gint;
  AMask: TGdkModifierType;
  ATabIndex, HoveredIdx: integer;
  ATabSheet, HoveredPage: TWinControl;
  {$IFDEF GTK3DEBUGEVENTS}
  R: TRect;
  {$ENDIF}
begin
  Result := False;

  {$IFDEF GTK3DEBUGEVENTS}
  R := GetClientBounds;
  DebugLn(['GtkEventMouseMove: ',dbgsName(LCLObject),' Send=',dbgs(Event^.motion.send_event),
  ' state=',dbgs(LongInt(event^.motion.state)),
  ' x=',dbgs(Round(event^.motion.x)),
  ' y=',dbgs(Round(event^.motion.y)),
  ' x_root=',dbgs(Round(event^.motion.x_root)),
  ' y_root=',dbgs(Round(event^.motion.y_root)),
  ' STOP PROCESSING ? ',dbgs(Event^.motion.send_event = NO_PROPAGATION_TO_PARENT),
  ' GtkBounds ',dbgs(R),' LCLBounds ',dbgs(LCLObject.BoundsRect),' W=',dbgs(LCLObject.Width)]
  );
  {$ENDIF}

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  if Event^.motion.send_event = NO_PROPAGATION_TO_PARENT then
  begin
    //Event propagated up from a child (e.g. SynEdit) with NO_PROPAGATION flag.
    //Only notify when cursor is actually over a tab label so the hint mechanism
    //can start the hint timer for TPageControl. Ignore content-area events.
    WidgetPos := Point(Round(Event^.motion.x), Round(Event^.motion.y));
    HoveredPage := GetTabIndexAtPos(WidgetPos, HoveredIdx);
    if Assigned(HoveredPage) then
    begin
      Msg.Msg := LM_MOUSEMOVE;
      Msg.XPos := SmallInt(WidgetPos.X);
      Msg.YPos := SmallInt(WidgetPos.Y);
      NotifyApplicationUserInput(LCLObject, PLMessage(@Msg)^);
    end;
    Exit;
  end;

  //we use GDK_POINTER_MOTION_HINT_MASK, so we cannot trust Event^.motion position
  if Event^.motion.is_hint = 1 then
  begin
    ADisplay := gtk_widget_get_display(Sender);
    ASeat := gdk_display_get_default_seat(ADisplay);
    ADevice := gdk_seat_get_pointer(ASeat);
    gdk_window_get_device_position(Event^.motion.window, ADevice, @X, @Y, @AMask);
  end else
  begin
    X := Round(Event^.motion.x);
    Y := Round(Event^.motion.y);
    AMask := Event^.motion.state;
  end;

  MousePos.x := X;
  MousePos.y := Y;

  OffsetMousePos(Event^.motion.x_root, Event^.motion.y_root, @MousePos);

  Msg.XPos := SmallInt(MousePos.X);
  Msg.YPos := SmallInt(MousePos.Y);

  Msg.Keys := GdkModifierStateToLCL(aMask, False);

  if FHasLastMove and (FLastMovePos = MousePos) and (FLastMoveKeys = Msg.Keys) then
  begin
    if Widget^.get_parent <> nil then
      Event^.motion.send_event := NO_PROPAGATION_TO_PARENT;
    exit;
  end;
  FHasLastMove := True;
  FLastMovePos := MousePos;
  FLastMoveKeys := Msg.Keys;

  Msg.Msg := LM_MOUSEMOVE;

  //Use pre-OffsetMousePos widget-local coords for the instance method which
  //compares against GTK tab-label allocations (also in widget-local space).
  ATabSheet := GetTabIndexAtPos(Point(X, Y), ATabIndex);
  {$IFDEF GTK3DEBUGHINTS}
  writeln('GtkEventMouseMove NoteBook: X=',X,' Y=',Y,
    ' MousePos=',MousePos.X,',',MousePos.Y,
    ' ATabIndex=',ATabIndex,' ATabSheet=',DbgSName(ATabSheet),
    ' NoteBook=',DbgSName(LCLObject));
  {$ENDIF}
  if Assigned(ATabSheet) and (gtk_grab_get_current <> GetContainerWidget) then
  begin
    NotifyApplicationUserInput(ATabSheet, PLMessage(@Msg)^);
    if Widget^.get_parent <> nil then
      Event^.motion.send_event := NO_PROPAGATION_TO_PARENT;
    TGtk3Page(ATabSheet.Handle).DeliverMessage(Msg, True);
  end else
  begin
    NotifyApplicationUserInput(LCLObject, PLMessage(@Msg)^);
    if Widget^.get_parent <> nil then
      Event^.motion.send_event := NO_PROPAGATION_TO_PARENT;
    DeliverMessage(Msg, True);
  end;
end;

function TGtk3NoteBook.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  Alloc: TGtkAllocation;
begin
  FWidgetType := FWidgetType + [wtNotebook];
  Result := PGtkWidget(LCLGtkNotebookNew());
  FCentralWidget := Result;

  if (nboHidePageListPopup in TCustomTabControl(LCLObject).Options) then
    PGtkNoteBook(FCentralWidget)^.popup_disable
  else
    PGtkNoteBook(FCentralWidget)^.popup_enable;

  Alloc.x := Params.X;
  Alloc.y := Params.Y;
  Alloc.Width := Params.Width;
  Alloc.Height := Params.Height;

  g_signal_connect_data(FCentralWidget,'switch-page', TGCallback(@GtkNotebookSwitchPage), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FCentralWidget,'switch-page', TGCallback(@GtkNotebookAfterSwitchPage), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FCentralWidget,'scroll-event', TGCallback(@NotebookMouseScroll), Self, nil, [G_CONNECT_AFTER]);
  PGtkNotebook(Result)^.set_scrollable(True);

  FCentralWidget^.show_all;
  FCentralWidget^.size_allocate(@Alloc);
end;

procedure TGtk3NoteBook.InitializeWidget;
begin
  FDefaultClientRect := Rect(0, 0, 0, 0);
  inherited;
  SetTabPosition(TCustomTabControl(LCLObject).TabPosition);
end;

function TGtk3NoteBook.GetTabSize(AWinControl:TWinControl):integer;
var
  R:TRect;
begin
  Result := 0;
  if not WidgetMapped then
  begin
    if not IsRectEmpty(FDefaultClientRect) then
      if PGtkNotebook(GetContainerWidget)^.tab_pos in [GTK_POS_LEFT, GTK_POS_RIGHT] then
        Result := LCLObject.Width - FDefaultClientRect.Width
      else
        Result := LCLObject.Height - FDefaultClientRect.Height;
  end else
  begin
    R := getClientRect;
    if PGtkNotebook(GetContainerWidget)^.tab_pos in [GTK_POS_TOP, GTK_POS_BOTTOM] then
      Result := GetContainerWidget^.get_allocated_height - R.Height
    else
      Result := GetContainerWidget^.get_allocated_width - R.Width;
  end;
end;

function TGtk3NoteBook.getClientRect: TRect;
var
  AAlloc: TGtkAllocation;
  ACurrentPage: gint;
  APage: PGtkWidget;
begin
  Result := Rect(0, 0, 0, 0);
  ACurrentPage := -1;
  {$IFDEF GTK3DEBUGLAYOUT}
  writeln('Tgtk3Notebook.GetClientRect: Mapped=',WidgetMapped,' DefaultClientRect=',dbgs(DefaultClientRect));
  {$ENDIF}
  if not WidgetMapped then
  begin
    if not IsRectEmpty(FDefaultClientRect) then
      Result := DefaultClientRect
    else
      exit;
  end else
  if PGtkNoteBook(GetContainerWidget)^.get_n_pages = 0 then
  begin
    if not IsRectEmpty(FDefaultClientRect) then
    begin
      Result := FDefaultClientRect;
      exit;
    end;
    GetContainerWidget^.get_allocation(@AAlloc);
    Result := RectFromGtkAllocation(AAlloc);
    Types.OffsetRect(Result, -Result.Left, -Result.Top);
    {$IFDEF GTK3DEBUGLAYOUT}
    writeln('TGtk3Notebook.GetClientRect(2): Result=',dbgs(Result));
    {$ENDIF}
  end else
  begin
    ACurrentPage := PGtkNoteBook(GetContainerWidget)^.get_current_page;
    if (ACurrentPage >= 0) then
    begin
      APage := PGtkNoteBook(GetContainerWidget)^.get_nth_page(ACurrentPage);
      APage^.get_allocation(@AAlloc);
      if AAlloc.width <= 1 then
        GetContainerWidget^.get_allocation(@AAlloc);
      Result := RectFromGtkAllocation(AAlloc);
      Types.OffsetRect(Result, -Result.Left, -Result.Top);
      Self.DefaultClientRect := Result;
      {$IFDEF GTK3DEBUGSIZE}
      writeln(Format('TGtk3Notebook.getClientRect page=%d/%d pageAllocWxH %dx%d -> ClientRect %s',[ACurrentPage, PGtkNoteBook(GetContainerWidget)^.get_n_pages, AAlloc.width, AAlloc.height, dbgs(Result)]));
      {$ENDIF}
      {$IFDEF GTK3DEBUGLAYOUT}
      writeln('TGtk3Notebook.GetClientRect(3): Result=',dbgs(Result));
      {$ENDIF}
    end;
  end;
end;

function TGtk3NoteBook.getPagesCount: integer;
begin
  Result := 0;
  if IsWidgetOk then
    Result := PGtkNoteBook(GetContainerWidget)^.get_n_pages;
end;

//debugging
procedure EnumerateChildren(ANotebook: PGtkNoteBook);
var
  AList: PGList;
  i: Integer;
  AWidget: PGtkWidget;
  AMinimumH, ANaturalH, ANaturalW, AMinimumW: gint;
begin
  AList := ANoteBook^.get_children;
  for i := 0 to g_list_length(AList) - 1 do
  begin
    AWidget := PGtkWidget(g_list_nth_data(AList, I));
    AWidget^.get_preferred_height(@AMinimumH, @ANaturalH);
    AWidget^.get_preferred_width(@AMinimumW, @ANaturalW);
    DebugLn(Format('Child[%d] MinH %d NatH %d MinW %d NatW %d ALLOCW %d ALLOCH %d child_type %s',
      [I, AMinimumH, ANaturalH, AMinimumW, ANaturalW,
      AWidget^.get_allocated_width, AWidget^.get_allocated_height, g_type_name(ANotebook^.child_type)]));
  end;
  g_list_free(AList);
end;

procedure TGtk3NoteBook.InsertPage(ACustomPage: TCustomPage; AIndex: Integer);
var
  Gtk3Page: TGtk3Page;
  Bmp: TBitmap;
  ImageIndex:integer;
  HasIcon: Boolean;
  IconSize: Types.TSize;
  TheNotebook:TCustomTabControl;
  Appi:integer;
begin
  if IsWidgetOK then
  begin
    Gtk3Page := TGtk3Page(ACustomPage.Handle);
    Gtk3Page.CloseButtonVisible := nboShowCloseButtons in TCustomTabControl(LCLObject).Options;

    TheNoteBook:=TCustomTabControl(LCLObject);
    HasIcon:=false;
    IconSize:=Size(0,0);
    ImageIndex := TheNoteBook.GetImageIndex(ACustomPage.PageIndex);
    Appi:=TheNoteBook.Font.PixelsPerInch;
    if (TheNoteBook.Images<>nil)
    and (ImageIndex >= 0)
    and (ImageIndex < TheNoteBook.Images.Count) then
    begin
      // page has valid image
      IconSize := TheNoteBook.Images.SizeForPPI[TheNoteBook.ImagesWidth, Appi];
      HasIcon := (IconSize.cx>0) and (IconSize.cy>0);
    end;
    if HasIcon then
    begin
      Bmp := TBitmap.Create;
      TCustomTabControl(LCLObject).Images.ResolutionForPPI[IconSize.cx,Appi,1].GetBitmap(ImageIndex, Bmp);
      Gtk3Page.setTabImage(Bmp);
      Bmp.Free;
    end else
      Gtk3Page.setTabImage(nil);
    with PGtkNoteBook(GetContainerWidget)^ do
      insert_page(Gtk3Page.Widget, Gtk3Page.FPageBox, AIndex);
  end;
end;

procedure TGtk3NoteBook.MovePage(ACustomPage: TCustomPage; ANewIndex: Integer);
begin
  if IsWidgetOK then
    PGtkNoteBook(GetContainerWidget)^.reorder_child(TGtk3Widget(ACustomPage.Handle).Widget, ANewIndex);
end;

procedure TGtk3NoteBook.RemovePage(AIndex: Integer);
begin
  if IsWidgetOK then
    PGtkNotebook(GetContainerWidget)^.remove_page(AIndex);
end;

procedure TGtk3NoteBook.SetPageIndex(AIndex: Integer);
var
  NB: PGtkNotebook;
  APage: TCustomPage;
  ARealIndex: gint;
begin
  if not IsWidgetOK then
    exit;
  NB := PGtkNotebook(GetContainerWidget);
  if (AIndex < 0) or (AIndex >= TCustomTabControl(LCLObject).PageCount) then
    exit;
  APage := TCustomTabControl(LCLObject).Page[AIndex];
  if not Assigned(APage) or not APage.HandleAllocated then
    exit;
  ARealIndex := NB^.page_num(TGtk3Widget(APage.Handle).Widget);
  if ARealIndex < 0 then
    exit;
  if NB^.get_current_page <> ARealIndex then
    NB^.set_current_page(ARealIndex);
end;

procedure TGtk3NoteBook.SetShowTabs(const AShowTabs: Boolean);
begin
  if IsWidgetOK then
    PGtkNoteBook(GetContainerWidget)^.set_show_tabs(AShowTabs);
end;

procedure TGtk3NoteBook.SetTabPosition(const ATabPosition: TTabPosition);
const
  GtkPositionTypeMap: array[TTabPosition] of TGtkPositionType =
  (
    { tpTop    } GTK_POS_TOP,
    { tpBottom } GTK_POS_BOTTOM,
    { tpLeft   } GTK_POS_LEFT,
    { tpRight  } GTK_POS_RIGHT
  );
var
  i: Integer;
  APage: TCustomPage;
begin
  if not IsWidgetOK then
    exit;
  PGtkNoteBook(GetContainerWidget)^.set_tab_pos(GtkPositionTypeMap[ATabPosition]);
  for i := 0 to TCustomTabControl(LCLObject).PageCount - 1 do
  begin
    APage := TCustomTabControl(LCLObject).Page[i];
    if APage.HandleAllocated then
      TGtk3Page(APage.Handle).SetLabelAngle(ATabPosition);
  end;
end;

procedure TGtk3NoteBook.SetTabLabelText(AChild: TCustomPage; const AText: String);
begin
  if IsWidgetOK then
    TGtk3Widget(AChild.Handle).setText(AText);
end;

function TGtk3NoteBook.GetTabLabelText(AChild: TCustomPage): String;
begin
  if IsWidgetOK then
    Result := TGtk3Widget(AChild.Handle).getText
  else
    Result := '';
end;

{ TGtk3MenuShell }

procedure TGtk3MenuShell.Insert(AMenuShell: PGtkMenuShell; APosition: Integer);
begin
  if IsWidgetOK then
    PGtkMenuShell(Widget)^.insert(AMenuShell, APosition);
end;

constructor TGtk3MenuShell.Create(const AMenu: TMenu; AMenuBar: PGtkMenuBar);
begin
  inherited Create;
  Gtk3WidgetSet.AddHandle(Self);
  MenuObject := AMenu;
  FCentralWidget := nil;
  if AMenuBar <> nil then
  begin
    FOwnWidget := False;
    FWidget := AMenuBar;
  end else
    FOwnWidget := True;
  // Initializes the properties
  // FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  // FHasPaint := False;

  // FParams := AParams;
  InitializeWidget;
end;

procedure TGtk3MenuShell.InitializeWidget;
begin
  if FOwnWidget then
  begin
    FWidget := CreateWidget(FParams);
    g_object_ref_sink(PGObject(FWidget));
  end;

  LCLIntf.SetProp(HWND(Self),'lclwidget',Self);
  g_signal_connect_data(FWidget, 'destroy', TGCallback(@DestroyWidgetEvent), Self, nil, G_CONNECT_DEFAULT);
end;

procedure TGtk3MenuShell.DestroyWidget;
var
  AOwned: PGtkWidget;
begin
  AOwned := nil;
  if FOwnWidget then
    AOwned := FWidget
  else
  if IsWidgetOk then
  begin
    g_signal_handlers_disconnect_matched(PGObject(FWidget), [G_SIGNAL_MATCH_DATA], 0, 0, nil, nil, Self);
    if Gtk3WidgetSet.MenuPopupWidget = FWidget then
      Gtk3WidgetSet.MenuPopupWidget := nil;
  end;
  inherited DestroyWidget;
  if AOwned <> nil then
    g_object_unref(PGObject(AOwned));
end;

{ TGtk3MenuBar }

function TGtk3MenuBar.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  FWidgetType := [wtWidget, wtMenuBar];
  Result := TGtkMenuBar.new;
  PGtkMenuBar(Result)^.set_pack_direction(MenuDirection[TMenu(MenuObject).UseRightToLeftAlignment]);
end;

{ TGtk3Menu }

function TGtk3Menu.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  FWidgetType := [wtWidget, wtMenu];
  Result := TGtkMenu.new;
end;

constructor TGtk3Menu.CreateFromMenuItem(const AMenuItem: TMenuItem);
begin
  inherited Create(AMenuItem.GetParentMenu, nil);
end;

{ TGtk3MenuItemHelper }

function TGtk3MenuItemHelper.GTK3DrawItem(ACanvas: TCanvas; ARect: TRect;
  AState: TOwnerDrawState): Boolean;
begin
  Result := DoDrawItem(ACanvas, ARect, AState);
end;

function TGtk3MenuItemHelper.GTK3MeasureItem(ACanvas: TCanvas;
  var AWidth, AHeight: Integer): Boolean;
begin
  Result := DoMeasureItem(ACanvas, AWidth, AHeight);
end;

{ TGtk3MenuItem }

function TGtk3MenuItem.GetCaption: string;
begin
  Result := '';
  if IsWidgetOK then
    Result := {%H-}ReplaceUnderscoresWithAmpersands(PGtkMenuItem(FWidget)^.get_label);
end;

procedure TGtk3MenuItem.SetCaption(const AValue: string);
begin
  if IsWidgetOK then
  begin
    PGtkMenuItem(FWidget)^.use_underline := True;
    PGtkMenuItem(FWidget)^.set_label(PgChar({%H-}ReplaceAmpersandsWithUnderscores(AValue)));
  end;
end;

function TGtk3MenuItem.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  ndx:integer;
  pl:PGsList;
  parentMenu:TMenuItem;
  picon:PGtkImage;
  pmenu:PGtkMenuItem;
  pimgmenu:PgtkImageMenuItem absolute pmenu;
  img:TGtk3Image;
  iml: TCustomImageList;
  imw, APPI: Integer;
  ASF: Double;
  AForm: TCustomForm;
  LMenu: TMenu;
  Res: TScaledImageListResolution;
  ImgPixbuf: PGdkPixbuf;
begin
  Result:=nil;
  FWidgetType := [wtWidget, wtMenuItem];
  if MenuItem.Caption = cLineCaption then
    Result := TGtkSeparatorMenuItem.new
  else
  if (MenuItem.HasIcon) then
  begin
    pimgmenu := LCLGtkImageMenuItemNew();
    ImgPixbuf := nil;
    iml := nil;
    imw := 0;
    MenuItem.GetImageList(iml, imw);
    if (iml <> nil) and (MenuItem.ImageIndex >= 0)
       and (MenuItem.ImageIndex < iml.Count) then
    begin
      if imw <= 0 then
        imw := iml.Width;
      APPI := 96;
      ASF := 1;
      AForm := nil;
      LMenu := MenuItem.GetParentMenu;
      if LMenu <> nil then
      begin
        if LMenu.Owner is TCustomForm then
          AForm := TCustomForm(LMenu.Owner)
        else
        if LMenu.Parent is TCustomForm then
          AForm := TCustomForm(LMenu.Parent);
      end;
      if AForm = nil then
        AForm := Screen.ActiveCustomForm;
      if AForm <> nil then
      begin
        APPI := AForm.PixelsPerInch;
        ASF := AForm.GetCanvasScaleFactor;
      end;
      Res := iml.ResolutionForPPI[imw, APPI, ASF];
      if Res.Resolution <> nil then
      begin
        if FImage = nil then
          FImage := TBitmap.Create
        else
          FImage.Clear;
        Res.Resolution.GetBitmap(MenuItem.ImageIndex, FImage);
        if not FImage.Empty then
          ImgPixbuf := TGtk3Image(FImage.Handle).Handle;
      end;
    end;
    if ImgPixbuf = nil then
    begin
      MenuItem.UpdateImage(true);
      img := Tgtk3Image(MenuItem.Bitmap.Handle);
      ImgPixbuf := img.Handle;
    end;
    picon := TGtkImage.new_from_pixbuf(ImgPixbuf);
    pimgmenu^.set_image(picon);
    pimgmenu^.set_always_show_image(true);
    Result:=pimgmenu;
  end else
  if MenuItem.RadioItem and not MenuItem.HasIcon then
  begin
    Result := PGtkWidget(LCLGtkRadioMenuItemNew());
    if Assigned(menuItem.Parent) then
    begin
      //Scan backwards to find any sibling radio item with the same GroupIndex
      //not just ndx-1, which misses non-adjacent groups or separators between
      ndx := menuItem.Parent.IndexOf(MenuItem) - 1;
      while ndx >= 0 do
      begin
        ParentMenu := menuItem.Parent.Items[ndx];
        if ParentMenu.RadioItem and (ParentMenu.GroupIndex = MenuItem.GroupIndex) and
           ParentMenu.HandleAllocated and
           Gtk3IsRadioMenuItem(PGObject(TGtk3MenuItem(ParentMenu.Handle).Widget)) then
        begin
          pl := PGtkRadioMenuItem(TGtk3MenuItem(ParentMenu.Handle).Widget)^.get_group;
          PGtkRadioMenuItem(Result)^.set_group(pl);
          break;
        end;
        dec(ndx);
      end;
    end;
    //Safe here: signals are not connected yet, InitializeWidget connects them after CreateWidget.
    PGtkRadioMenuItem(Result)^.set_active(MenuItem.Checked);
  end
  else
  if MenuItem.IsCheckItem and not MenuItem.HasIcon then
  begin
    Result := PGtkWidget(LCLGtkCheckMenuItemNew());
    PGtkCheckMenuItem(Result)^.set_active(MenuItem.Checked);
  end
  else
    Result := PGtkWidget(LCLGtkMenuItemNew());

  if Assigned(Result) and (MenuItem.Caption <> cLineCaption) {and not MenuItem.HasIcon} then
  begin
    PGtkMenuItem(Result)^.use_underline := True;
    PGtkMenuItem(Result)^.set_label(PgChar(ReplaceAmpersandsWithUnderscores(MenuItem.Caption)));
    PGtkMenuItem(Result)^.set_sensitive(MenuItem.Enabled);
  end;
end;

constructor TGtk3MenuItem.Create(const AMenuItem: TMenuItem);
begin
  inherited Create;
  Gtk3WidgetSet.AddHandle(Self);
  MenuItem := AMenuItem;
  FOwnWidget := True;
  // Initializes the properties
  // FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  // FHasPaint := False;

  // FParams := AParams;
  InitializeWidget;
end;

destructor TGtk3MenuItem.Destroy;
begin
  FreeAndNil(FImage);
  inherited Destroy;
end;

class function TGtk3MenuItem.MenuItemEvent({%H-}AWidget: PGtkWidget; event: PGdkEvent; {%H-}data: GPointer): gboolean; cdecl;
begin
  Result := False;

  if not Assigned(Application) or (Assigned(Application) and Application.Terminated) then
      exit;

  //DebugLn('TGtk3MenuItem.MenuItemEvent triggered ',dbgsName(TGtk3MenuItem(Data).MenuItem),
  //  ' ',Gtk3EventToStr(event^.type_));

  case event^.type_ of
  GDK_DELETE:
    begin
      // DebugLn('****** GDK_DELETE FOR ',dbgsName(TGtk3Widget(Data).LCLObject),' main_level=',dbgs(gtk_main_level));
    end;
  GDK_DESTROY:
    begin
     // DebugLn('****** GDK_DESTROY FOR ' + dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_EXPOSE:
    begin
      // DebugLn('****** GDK_EXPOSE FOR ' + dbgsName(TGtk3Widget(Data).LCLObject));
      // TGtk3Widget.DrawWidget is attached to 'draw' signal, Expose event doesn't trigger
      // under gtk3.
       // we use 'draw' signal Gtk3DrawEvent()
      // Result := TGtk3Widget(Data).GtkEventPaint(Widget, Event);
    end;
  GDK_MOTION_NOTIFY:
    begin
      // Result := TGtk3Widget(Data).GtkEventMouseMove(Widget, Event);
    end;
  GDK_BUTTON_PRESS:
    begin
      // Result := TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_2BUTTON_PRESS:
    begin
      // if not TGtk3Widget(Data).LCLObject.Focused and TGtk3Widget(Data).LCLObject.CanFocus then
      //  LCLIntf.SetFocus(HWND(TGtk3Widget(Data)));
      // Result := TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_3BUTTON_PRESS:
    begin
      // if not TGtk3Widget(Data).LCLObject.Focused and TGtk3Widget(Data).LCLObject.CanFocus then
      //  LCLIntf.SetFocus(HWND(TGtk3Widget(Data)));
      // Result := TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_BUTTON_RELEASE:
    begin
      // Result := TGtk3Widget(Data).GtkEventMouse(Widget , Event);
    end;
  GDK_KEY_PRESS:
    begin
      // if Widget^.has_focus then // or (Widget = TGtk3Widget(data).GetContainerWidget) then
      //  Result := TGtk3Widget(Data).GtkEventKey(Widget, Event, True);
    end;
  GDK_KEY_RELEASE:
    begin
      // if Widget^.has_focus then // or (Widget = TGtk3Widget(data).GetContainerWidget) then
      //  Result := TGtk3Widget(Data).GtkEventKey(Widget, Event, False);
    end;

  GDK_ENTER_NOTIFY:
    begin
      // TGtk3Widget(Data).GtkEventMouseEnterLeave(Widget, Event);
    end;
  GDK_LEAVE_NOTIFY:
    begin
      // TGtk3Widget(Data).GtkEventMouseEnterLeave(Widget, Event);
    end;
  GDK_FOCUS_CHANGE:
    begin
      //
    end;
  GDK_CONFIGURE:
    begin
      // GDK_CONFIGURE
    end;
  GDK_MAP:
    begin
      // DebugLn('****** GDK_MAP FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_UNMAP:
    begin
      // DebugLn('****** GDK_UNMAP FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_PROPERTY_NOTIFY:
    begin
      // DebugLn('****** GDK_PROPERTY_NOTIFY FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_CLIENT_EVENT:
    begin
      // DebugLn('****** GDK_CLIENT_EVENT FOR ',dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_VISIBILITY_NOTIFY:
    begin
      // Result := TGtk3Widget(Data).GtkEventShowHide(Widget, Event);
      // DebugLn('****** GDK_VISIBILITY_NOTIFY FOR ' + dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  GDK_SCROLL:
    begin
      // DebugLn('****** GDK_SCROLL ' + dbgsName(TGtk3Widget(Data).LCLObject));
    end;
  else
    begin
      {$IFDEF GTK3DEBUGMENU}
      DebugLn('TGtk3MenuItem.MenuItemEvent unhandled event: ', Gtk3EventToStr(event^.type_));
      {$ENDIF}
    end;
  end;
end;

class procedure TGtk3MenuItem.MenuItemActivated({%H-}AItem: PGtkMenuItem; AData: GPointer); cdecl;
var
  Msg: TLMessage;
  GtkItem: TGtk3MenuItem;
begin
  GtkItem := TGtk3MenuItem(AData);
  if not Assigned(GtkItem.MenuItem) or (GtkItem.Lock > 0) then
    Exit;
  if GtkItem.MenuItem.RadioItem and  Gtk3IsRadioMenuItem(AItem) and
     not PGtkCheckMenuItem(AItem)^.active then
    Exit;
  inc(GtkItem.Lock);
  try
    try
      FillChar(Msg{%H-}, SizeOf(Msg), #0);
      Msg.Msg := LM_ACTIVATE;
      GtkItem.MenuItem.Dispatch(Msg);
    except
      Application.HandleException(nil);
    end;
  finally
    dec(GtkItem.Lock);
  end;
end;

class procedure TGtk3MenuItem.MenuItemToggled(AItem: PGtkCheckMenuItem; AData: GPointer); cdecl;
var
  GtkItem: TGtk3MenuItem;
begin
  GtkItem := TGtk3MenuItem(AData);
  if not Assigned(GtkItem) or not Assigned(GtkItem.MenuItem) or (GtkItem.Lock > 0) then
    Exit;
  if GtkItem.MenuItem.AutoCheck or Gtk3IsRadioMenuItem(PGObject(AItem)) then
    Exit;
  if AItem^.active = GtkItem.MenuItem.Checked then
    Exit;
  inc(GtkItem.Lock);
  try
    AItem^.active := GtkItem.MenuItem.Checked;
  finally
    dec(GtkItem.Lock);
  end;
end;

class procedure TGtk3MenuItem.MenuItemSelect({%H-}AItem: PGtkMenuItem; AData: GPointer); cdecl;
var
  GtkItem: TGtk3MenuItem;
begin
  GtkItem := TGtk3MenuItem(AData);
  if Assigned(GtkItem) and Assigned(GtkItem.MenuItem) then
    GtkItem.MenuItem.IntfDoSelect;
end;

class procedure TGtk3MenuItem.MenuItemDeselect({%H-}AItem: PGtkMenuItem; {%H-}AData: GPointer); cdecl;
begin
  if Assigned(Application) then
    Application.Hint := '';
end;

class function TGtk3MenuItem.MenuItemDraw(AWidget: PGtkWidget; cr: Pcairo_t;
  AData: GPointer): gboolean; cdecl;
var
  GtkItem: TGtk3MenuItem;
  AMenuItem: TMenuItem;
  AParentMenu: TMenu;
  ADC: TGtk3DeviceContext;
  ACanvas: TCanvas;
  AAlloc: TGtkAllocation;
  ARect: TRect;
  AState: TOwnerDrawState;
  GtkState: TGtkStateFlags;
begin
  Result := gboolean(False);

  GtkItem := TGtk3MenuItem(HwndFromGtkWidget(AWidget));
  if not Assigned(GtkItem) or not Assigned(GtkItem.MenuItem) then
    Exit;
  AMenuItem := GtkItem.MenuItem;

  if not Assigned(AMenuItem.OnDrawItem) then
  begin
    AParentMenu := AMenuItem.GetParentMenu;
    if not Assigned(AParentMenu) or not Assigned(AParentMenu.OnDrawItem) then
      Exit;
  end;


  AWidget^.get_allocation(@AAlloc);
  ARect := Rect(0, 0, AAlloc.width, AAlloc.height);

  GtkState := AWidget^.get_state_flags;
  AState := [];
  if GTK_STATE_FLAG_PRELIGHT in GtkState then
    Include(AState, odSelected);
  if GTK_STATE_FLAG_INSENSITIVE in GtkState then
  begin
    Include(AState, odDisabled);
    Include(AState, odGrayed);
  end;
  if GTK_STATE_FLAG_FOCUSED in GtkState then
    Include(AState, odFocused);

  if not AMenuItem.Enabled then
  begin
    Include(AState, odDisabled);
    Include(AState, odGrayed);
  end;
  if AMenuItem.Checked then
    Include(AState, odChecked);

  ADC := TGtk3DeviceContext.CreateFromCairo(AWidget, cr);
  ACanvas := TCanvas.Create;
  ACanvas.Handle := HDC(ADC);
  try
    if AMenuItem.GTK3DrawItem(ACanvas, ARect, AState) then
      Result := gboolean(True);
  finally
    ACanvas.Handle := 0;
    ACanvas.Free;
    ADC.Free;
  end;
end;

procedure TGtk3MenuItem.ConnectMenuSignals;
begin
  if not gtk_widget_get_realized(FWidget) then
    FWidget^.set_events(GDK_DEFAULT_EVENTS_MASK);

  g_signal_connect_data(FWidget, 'destroy', TGCallback(@DestroyWidgetEvent), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget, 'event', TGCallback(@MenuItemEvent), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget, 'activate', TGCallback(@MenuItemActivated), Self, nil, G_CONNECT_DEFAULT);
  if Gtk3WidgetIsA(FWidget, gtk_check_menu_item_get_type) then
    g_signal_connect_data(FWidget, 'toggled', TGCallback(@MenuItemToggled), Self, nil, [G_CONNECT_AFTER]);
  g_signal_connect_data(FWidget, 'select', TGCallback(@MenuItemSelect), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(FWidget, 'deselect', TGCallback(@MenuItemDeselect), Self, nil, G_CONNECT_DEFAULT);

  if not Gtk3WidgetIsA(FWidget, gtk_separator_menu_item_get_type) then
    g_signal_connect_data(FWidget, 'draw', TGCallback(@MenuItemDraw), Self, nil, G_CONNECT_DEFAULT);
end;

procedure TGtk3MenuItem.InitializeWidget;
begin
  FWidget := CreateWidget(FParams);
  LCLIntf.SetProp(HWND(Self),'lclwidget',Self);
  ConnectMenuSignals;
end;

procedure TGtk3MenuItem.SetCheck(ACheck: boolean);
begin
  if not Self.IsValidHandle then
    Exit;
  if not Gtk3WidgetIsA(FWidget, gtk_check_menu_item_get_type) then
    Exit;
  inc(Lock);
  try
    PGtkCheckMenuItem(FWidget)^.active := ACheck;
  finally
    dec(Lock);
  end;
end;

procedure TGtk3MenuItem.ReplaceWidget;
var
  AParent: PGtkMenuShell;
  AChildren: PGList;
  ANode: PGList;
  APosition: gint;
  AVisible: gboolean;
  OldWidget: PGtkWidget;
  OldSubmenu: PGtkWidget;
begin
  if not Assigned(FWidget) then
    Exit;
  if not Gtk3WidgetIsA(FWidget, gtk_menu_item_get_type) then
    Exit;

  OldWidget := FWidget;
  AParent := PGtkMenuShell(OldWidget^.get_parent);
  AVisible := OldWidget^.get_visible;

  OldSubmenu := PGtkMenuItem(OldWidget)^.get_submenu;
  if OldSubmenu <> nil then
  begin
    g_object_ref(PGObject(OldSubmenu));
    PGtkMenuItem(OldWidget)^.set_submenu(nil);
  end;

  APosition := -1;
  if Assigned(AParent) then
  begin
    AChildren := PGtkContainer(AParent)^.get_children;
    ANode := AChildren;
    APosition := 0;
    while Assigned(ANode) do
    begin
      if ANode^.data = OldWidget then
        break;
      Inc(APosition);
      ANode := ANode^.next;
    end;
    if not Assigned(ANode) then
      APosition := -1; //not found, so append
    g_list_free(AChildren);
  end;

  //issue #42555
  g_signal_handlers_disconnect_matched(PGObject(OldWidget), [G_SIGNAL_MATCH_DATA], 0, 0, nil, nil, Self);
  Gtk3ClearLCLWidgetData(PGObject(OldWidget));

  g_object_ref(PGObject(OldWidget));
  try
    if Assigned(AParent) then
      AParent^.remove(OldWidget)
    else
      OldWidget^.destroy_;
  finally
    g_object_unref(PGObject(OldWidget));
  end;
  FWidget := nil;

  FWidget := CreateWidget(FParams);

  g_object_set_data(PGObject(FWidget), 'lclwidget', Self);

  ConnectMenuSignals;

  if OldSubmenu <> nil then
  begin
    PGtkMenuItem(FWidget)^.set_submenu(PGtkMenu(OldSubmenu));
    g_object_set_data(PGObject(FWidget), 'ContainerMenu', OldSubmenu);
    g_object_unref(PGObject(OldSubmenu));
  end;

  if Assigned(AParent) and (APosition >= 0) then
    AParent^.insert(FWidget, APosition);

  if Assigned(MenuItem) and (MenuItem.ShortCut <> 0) then
    SetShortCut(MenuItem.ShortCut, MenuItem.ShortCutKey2);

  if AVisible then
    FWidget^.show;
end;

procedure TGtk3MenuItem.SetShortCut(AShortCut, {%H-}AShortCutKey2: TShortCut);
var
  CurKey: Word;
  CurShift: TShiftState;
  GdkKey: guint;
  GdkMods: TGdkModifierType;
  LabelChild: PGtkAccelLabel;
begin
  if not IsWidgetOK then
    Exit;

  if Gtk3WidgetIsA(FWidget, gtk_separator_menu_item_get_type) then
    Exit;
  LabelChild := PGtkAccelLabel(PGtkBin(FWidget)^.get_child);
  if not Assigned(LabelChild) then
    Exit;
  if not Gtk3WidgetIsA(PGtkWidget(LabelChild), gtk_accel_label_get_type) then
    Exit;

  if AShortCut = 0 then
  begin
    LabelChild^.set_accel(0, []);
    Exit;
  end;

  ShortCutToKey(AShortCut, CurKey, CurShift);

  case CurKey of
    VK_A..VK_Z: GdkKey := CurKey;
    VK_0..VK_9: GdkKey := CurKey;
    VK_SPACE: GdkKey := GDK_KEY_space;
    VK_RETURN: GdkKey := GDK_KEY_Return;
    VK_TAB: GdkKey := GDK_KEY_Tab;
    VK_ESCAPE: GdkKey := GDK_KEY_Escape;
    VK_BACK: GdkKey := GDK_KEY_BackSpace;
    VK_DELETE: GdkKey := GDK_KEY_Delete;
    VK_INSERT: GdkKey := GDK_KEY_Insert;
    VK_HOME: GdkKey := GDK_KEY_Home;
    VK_END: GdkKey := GDK_KEY_End;
    VK_PRIOR: GdkKey := GDK_KEY_Prior;
    VK_NEXT: GdkKey := GDK_KEY_Next;
    VK_LEFT: GdkKey := GDK_KEY_Left;
    VK_RIGHT: GdkKey := GDK_KEY_Right;
    VK_UP: GdkKey := GDK_KEY_Up;
    VK_DOWN: GdkKey := GDK_KEY_Down;
    VK_F1..VK_F24: GdkKey := GDK_KEY_F1 + (CurKey - VK_F1);
    VK_OEM_1: GdkKey := GDK_KEY_semicolon;
    VK_OEM_PLUS: GdkKey := GDK_KEY_plus;
    VK_OEM_COMMA: GdkKey := GDK_KEY_comma;
    VK_OEM_MINUS: GdkKey := GDK_KEY_minus;
    VK_OEM_PERIOD: GdkKey := GDK_KEY_period;
    VK_OEM_2: GdkKey := GDK_KEY_slash;
    VK_OEM_3: GdkKey := GDK_KEY_grave;
    VK_OEM_4: GdkKey := GDK_KEY_bracketleft;
    VK_OEM_5: GdkKey := GDK_KEY_backslash;
    VK_OEM_6: GdkKey := GDK_KEY_bracketright;
    VK_OEM_7: GdkKey := GDK_KEY_apostrophe;
  else
    GdkKey := 0;
  end;

  GdkMods := [];
  if ssShift in CurShift then
    Include(GdkMods, GDK_SHIFT_MASK);
  if ssCtrl in CurShift then
    Include(GdkMods, GDK_CONTROL_MASK);
  if ssAlt in CurShift then
    Include(GdkMods, GDK_MOD1_MASK);
  if ssMeta in CurShift then
    Include(GdkMods, GDK_SUPER_MASK);

  if GdkKey <> 0 then
    LabelChild^.set_accel(GdkKey, GdkMods);
end;

{ TGtk3ScrollableWin}

function TGtk3ScrollableWin.GetHScrollBarPolicy: TGtkPolicyType;
var
  AScrollWin: PGtkScrolledWindow;
  APolicy: TGtkPolicyType;
begin
  Result := GTK_POLICY_AUTOMATIC;
  AScrollWin := getScrolledWindow;
  if not Gtk3IsScrolledWindow(AScrollWin) then
    exit;
  AScrollWin^.get_policy(@Result, @APolicy);
end;

function TGtk3ScrollableWin.GetVScrollBarPolicy: TGtkPolicyType;
var
  AScrollWin: PGtkScrolledWindow;
  APolicy: TGtkPolicyType;
begin
  Result := GTK_POLICY_AUTOMATIC;
  AScrollWin := getScrolledWindow;
  if not Gtk3IsScrolledWindow(AScrollWin) then
    exit;
  AScrollWin^.get_policy(@APolicy, @Result);
end;

procedure TGtk3ScrollableWin.SetBorderStyle(AValue: TBorderStyle);
begin
  if FBorderStyle=AValue then Exit;
  FBorderStyle:=AValue;
  if IsWidgetOK then
  begin
    if AValue = bsNone then
      getScrolledWindow^.set_shadow_type(GTK_SHADOW_NONE)
    else
      getScrolledWindow^.set_shadow_type(GTK_SHADOW_ETCHED_IN);
  end;
end;

procedure TGtk3ScrollableWin.SetHScrollBarPolicy(AValue: TGtkPolicyType);
var
  AScrollWin: PGtkScrolledWindow;
  APolicyH, APolicyV: TGtkPolicyType;
begin
  AScrollWin := getScrolledWindow;
  if not Gtk3IsScrolledWindow(AScrollWin) or IsDesigning then
    exit;
  AScrollWin^.get_policy(@APolicyH, @APolicyV);
  if APolicyH <> AValue then
    AScrollWin^.set_policy(AValue, APolicyV);
end;

procedure TGtk3ScrollableWin.SetVScrollBarPolicy(AValue: TGtkPolicyType);
var
  AScrollWin: PGtkScrolledWindow;
  APolicyH, APolicyV: TGtkPolicyType;
begin
  AScrollWin := getScrolledWindow;
  if not Gtk3IsScrolledWindow(AScrollWin) or IsDesigning then
    exit;
  AScrollWin^.get_policy(@APolicyH, @APolicyV);
  if APolicyV <> AValue then
    AScrollWin^.set_policy(APolicyH, AValue);
end;

class procedure TGtk3ScrollableWin.ScrolledLayoutSizeAllocate(
  AWidget: PGtkWidget; AGdkRect: PGdkRectangle; Data: gpointer); cdecl;
var
  hadj, vadj: PGtkAdjustment;
  HSize, VSize: integer;
  uWidth, uHeight: guint;
  aCtl: TGtk3Widget;
  ViewportChanged, ClientRectMismatch: boolean;
  ASW: PGtkScrolledWindow;
  HPolicy, VPolicy: TGtkPolicyType;
begin
  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(TGtk3Widget(Data).LCLObject) then
    writeln(Format('ScrolledLayoutSizeAllocate %s alloc=%dx%d mapped=%s',
      [dbgsName(TGtk3Widget(Data).LCLObject), AGdkRect^.width, AGdkRect^.height,
       BoolToStr(AWidget^.get_mapped, True)]));
  {$ENDIF}

  if not AWidget^.get_mapped then Exit;

  {Note: Gtk expects that we set content size and then it calculates scrollbar values. LCL
   is doing opposite, it sets scrollbar values eg via SetScrollInfo and then content should
   be automatically calculated by widgetset. Gtk is crazy about it.
   So, we are in charge here to help both. We save adjusted values
   in setscrollinfo in LCLVAdj and LCLHAdj, so after GtkLayout sends size-allocate with accurate
   content size we apply LCL values to adjustments and everybody is happy.
   TODO: eg TTreeView editor, if scrollbar position is not at lower pos, showing
   editor moves scrollbar to pos 0, if we apply LCL saved value here, then
   editor won't show at all. Maybe moving editor and showing should take into
   account scrollbar position and calculate x,y offset.}

  hadj := PGtkScrollable(aWidget)^.get_hadjustment;
  vadj := PGtkScrollable(aWidget)^.get_vadjustment;

  aCtl := TGtk3Widget(Data);

  HPolicy := GTK_POLICY_AUTOMATIC;
  VPolicy := GTK_POLICY_AUTOMATIC;
  ASW := PGtkScrolledWindow(AWidget^.get_parent);
  if Gtk3IsScrolledWindow(ASW) then
    gtk_scrolled_window_get_policy(ASW, @HPolicy, @VPolicy);
  if HPolicy = GTK_POLICY_NEVER then
    HSize := AGdkRect^.Width
  else
  if Assigned(TGtk3ScrollableWin(aCtl).LCLHAdj) and (TGtk3ScrollableWin(aCtl).LCLHAdj^.upper > 0) then
    HSize := Max(AGdkRect^.Width, Round(TGtk3ScrollableWin(aCtl).LCLHAdj^.upper))
  else
    HSize := Max(AGdkRect^.Width, Round(hAdj^.upper));

  if VPolicy = GTK_POLICY_NEVER then
    VSize := AGdkRect^.Height
  else
    VSize := Max(AGdkRect^.Height, Round(vAdj^.upper));

  PGtkLayout(aWidget)^.get_size(@uWidth, @uHeight);

  ViewportChanged := (AGdkRect^.height <> Round(vadj^.page_size)) or
                    (AGdkRect^.width  <> Round(hadj^.page_size));

  {$IFDEF GTK3DEBUGRESIZE}
  if Assigned(ACtl.LCLObject) then
    writeln(Format('[%d] ScrolledLayoutSizeAllocate %s gdk w=%d h=%d LCL w=%d h=%d InUpd=%s VPChg=%s',
      [GetTickCount64, dbgsName(ACtl.LCLObject), AGdkRect^.width, AGdkRect^.height,
       ACtl.LCLObject.Width, ACtl.LCLObject.Height, BoolToStr(ACtl.InUpdate, True),
       BoolToStr(ViewportChanged, True)]));
  {$ENDIF}
  {$IFDEF GTK3DEBUGSCROLLEDWIN}
  if Assigned(ACtl.LCLObject) and (wtScrollingWinControl in ACtl.FWidgetType) then
    writeln(Format('[%d] ScrolledLayoutSizeAllocate %s gdk_h=%d vadj_upper=%.1f vadj_page=%.1f VSize=%d uHeight=%d VPChg=%s HSize=%d uWidth=%d',
      [GetTickCount64, dbgsName(ACtl.LCLObject), AGdkRect^.height, vadj^.upper, vadj^.page_size,
       VSize, uHeight, BoolToStr(ViewportChanged, True), HSize, uWidth]));
  {$ENDIF}
  if (uWidth <> HSize) or (uHeight <> VSize) then
    PGtkLayout(aWidget)^.set_size(HSize, VSize);

  ClientRectMismatch := (AGdkRect^.width > 1) and (AGdkRect^.height > 1) and
    ((aCtl.LCLObject.ClientWidth <> AGdkRect^.width) or
     (aCtl.LCLObject.ClientHeight <> AGdkRect^.height));

  if Gtk3IsScrolledWindow(ASW) and (g_object_get_data(PGObject(ASW), 'lcl-gsw-clamping') <> nil) then
    exit;

  if not aCtl.InUpdate and (ViewportChanged or ClientRectMismatch) then
  begin
    {$IFDEF GTK3USEDEFERREDRESIZING}
    Gtk3SaveClientSizeNotification(aCtl.LCLObject);
    {$ELSE}
    aCtl.LCLObject.DoAdjustClientRectChange(True);
    {$ENDIF GTK3USEDEFERREDRESIZING}
  end;
end;

class function TGtk3ScrollableWin.CheckIfScrollbarPressed(scrollbar: PGtkWidget; out AMouseOver: boolean;
  const ACheckModifier: TGdkModifierTypeIdx): boolean;
var
  display: PGdkDisplay;
  seat: PGdkSeat;
  pointer: PGdkDevice;
  screen: PGdkScreen;
  x, y, win_x, win_y: gint;
  allocation: TGtkAllocation;
  state: TGdkModifierType;
  AWindow: PGdkWindow;
begin
  Result := False;
  AMouseOver := False;

  display := gdk_display_get_default();
  seat := gdk_display_get_default_seat(display);

  // Get the pointer device (mouse)
  pointer := gdk_seat_get_pointer(seat);

  if pointer = nil then
  begin
    DebugLn('WARNING: No pointer device available');
    Exit;
  end;

  AWindow := gtk_widget_get_window(scrollbar);

  screen := scrollbar^.get_screen;
  if (screen = nil) then
    screen := gdk_screen_get_default;

  gdk_device_get_position(pointer, @screen, @x, @y);
  Gtk3SafeWindowOrigin(AWindow, @win_x, @win_y);

  // Translate the pointer position to the scrollbar's local coordinates
  x := x - win_x;
  y := y - win_y;

  // Get the scrollbar's allocation (local coordinates)
  gtk_widget_get_allocation(scrollbar, @allocation);

  // Check if the pointer is within the scrollbar's allocation
  if (x >= allocation.x) and (x < allocation.x + allocation.width) and
     (y >= allocation.y) and (y < allocation.y + allocation.height) then
  begin
    // Get the button state
    gdk_device_get_state(pointer, AWindow, nil, @state);
    AMouseOver := True;
    Result := (ACheckModifier in state);
    {$IFDEF GTK3DEBUGSCROLL}
    if Result then
      DebugLn(Format('Scrollbar is pressed and being dragged pointer x %d y %d',[x, y]))
    else
      DebugLn(Format('Mouse is over the scrollbar but not pressed pointer x %d y %d', [x, y]));
    {$ENDIF}
  end else
  begin
    {$IFDEF GTK3DEBUGSCROLL}
    DebugLn('**** Mouse is not over the scrollbar ****');
    {$ENDIF}
  end;
end;

procedure TGtk3ScrollableWin.InitializeWidget;
begin
  LCLVAdj := nil;
  LCLHAdj := nil;
  inherited InitializeWidget;
end;

procedure TGtk3ScrollableWin.OffsetMousePos(const aGlobalX, aGlobalY: double;
  APoint: PPoint);
var
  ScrolledWindow: PGtkScrolledWindow;
  Viewport: PGtkWidget;
  WinX, WinY: gint;
  LocalX, LocalY: gint;
  ClientX, ClientY: gint;
  aWindow: PGdkWindow;
begin
  inherited OffsetMousePos(aGlobalX, aGlobalY, APoint);
  if [wtCustomControl, wtScrollingWinControl, wtWindow] * WidgetType = [] then
    exit;
  ScrolledWindow := GetScrolledWindow;
  if not Gtk3IsScrolledWindow(ScrolledWindow) then
    exit;
  Viewport := gtk_bin_get_child(PGtkBin(ScrolledWindow));
  if not Gtk3IsWidget(ViewPort) then
    exit;
  aWindow := GetContainerWidget^.get_window;
  if not Gtk3IsGdkWindow(aWindow) then
    exit;
  Gtk3SafeWindowOrigin(aWindow, @WinX, @WinY);
  LocalX := Trunc(aGlobalX) - WinX;
  LocalY := Trunc(aGlobalY) - WinY;

  if gtk_widget_translate_coordinates(GetContainerWidget, Viewport, LocalX, LocalY, @ClientX, @ClientY) then
  begin
    aPoint^.X := ClientX;
    aPoint^.Y := ClientY;
  end;
end;

procedure TGtk3ScrollableWin.Update(ARect: PRect);
var
  R: TRect;
  HAdj: PGtkAdjustment;
  VAdj: PGtkAdjustment;
  AScrollWin: PGtkScrolledWindow;
begin
  if (ARect <> nil) and (ARect^.Width > 0) and (ARect^.Height > 0) and
     (wtScrollingWinControl in WidgetType) then
  begin
    AScrollWin := getScrolledWindow;
    if Gtk3IsScrolledWindow(AScrollWin) then
    begin
      HAdj := AScrollWin^.get_hadjustment;
      VAdj := AScrollWin^.get_vadjustment;
      R := ARect^;
      dec(R.Left,   Round(HAdj^.get_value));
      dec(R.Top,    Round(VAdj^.get_value));
      dec(R.Right,  Round(HAdj^.get_value));
      dec(R.Bottom, Round(VAdj^.get_value));
      inherited Update(@R);
      Exit;
    end;
  end;
  inherited Update(ARect);
end;

class function TGtk3ScrollableWin.RangeChangeValue(ARange: PGtkRange;
  AScrollType: TGtkScrollType; AValue: gdouble; AData: gPointer): gboolean;
  cdecl;
var
  Msg: TLMVScroll;
  MaxValue: gdouble;
  AModState: TGdkModifierType;
  ACtl: TGtk3ScrollableWin;
  AAtGTKMax, ADragging: Boolean;
  APos: Integer;
begin
  Result := gtk_false;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);

  {$IFDEF GTK3DEBUGSCROLL}
  DebugLn(Format('>TGtk3ScrollableWin.RangeChangeValue Value: %d', [Round(AValue)]),' IsHScrollBar ',dbgs(PGtkOrientable(ARange)^.get_orientation = GTK_ORIENTATION_HORIZONTAL),' InUpdate=',dbgs(TGtk3Widget(AData).InUpdate));
  {$ENDIF}
  ACtl := TGtk3ScrollableWin(aData);
  if PGtkOrientable(ARange)^.get_orientation = GTK_ORIENTATION_HORIZONTAL then
    Msg.Msg := LM_HSCROLL
  else
    Msg.Msg := LM_VSCROLL;

  AAtGTKMax := (ARange^.adjustment^.page_size > 0) and
               (AValue >= ARange^.adjustment^.upper - ARange^.adjustment^.page_size - 0.5);

  {Convert pixel position back to logical if Adjustment was pixel-converted by
   ChangeLogicalToAbsolute. LCLVAdj/LCLHAdj stores original logical values when
   conversion was applied.}
  if Msg.Msg = LM_HSCROLL then
  begin
    if Assigned(ACtl.LCLHAdj) and (ACtl.LCLHAdj^.upper > 0) and
       (ARange^.adjustment^.upper > ACtl.LCLHAdj^.upper + 0.5) then
      AValue := AValue * ACtl.LCLHAdj^.upper / ARange^.adjustment^.upper;
  end else
  begin
    if Assigned(ACtl.LCLVAdj) and (ACtl.LCLVAdj^.upper > 0) and
       (ARange^.adjustment^.upper > ACtl.LCLVAdj^.upper + 0.5) then
      AValue := AValue * ACtl.LCLVAdj^.upper / ARange^.adjustment^.upper;
  end;

  if ARange^.adjustment^.page_size > 0 then
  begin
    if (Msg.Msg = LM_HSCROLL) and Assigned(ACtl.LCLHAdj) and
       (ACtl.LCLHAdj^.upper > 0) then
      MaxValue := ACtl.LCLHAdj^.upper - ACtl.LCLHAdj^.page_size + 1
    else if (Msg.Msg = LM_VSCROLL) and Assigned(ACtl.LCLVAdj) and
       (ACtl.LCLVAdj^.upper > 0) then
      MaxValue := ACtl.LCLVAdj^.upper - ACtl.LCLVAdj^.page_size + 1
    else
      MaxValue := ARange^.adjustment^.upper - ARange^.adjustment^.page_size;

    if AAtGTKMax then
      AValue := MaxValue
    else if (AValue > MaxValue) then
      AValue := MaxValue
    else if (AValue < ARange^.adjustment^.lower) then
      AValue := ARange^.adjustment^.lower;
  end else
  begin
    MaxValue := ARange^.adjustment^.upper;
    if (AValue > MaxValue) then
      AValue := MaxValue
    else if (AValue < ARange^.adjustment^.lower) then
      AValue := ARange^.adjustment^.lower;
  end;

  with Msg do
  begin
    Pos := Round(AValue);
    if Pos < High(SmallPos) then
      SmallPos := Pos
    else
      SmallPos := High(SmallPos);
    {$note to get this correct we must use TGtk3Widget.CreateFrom() for scrollbars}
    ScrollBar := HWND(TGtk3Widget(AData)); // HWND({%H-}PtrUInt(ARange));
    ScrollCode := Gtk3ScrollTypeToScrollCode(AScrollType);
  end;
  APos := Msg.Pos;
  TGtk3Widget(AData).DeliverMessage(Msg, True);

  if Msg.Scrollcode = SB_THUMBTRACK then
  begin
    AModState := [];
    ADragging := gtk_get_current_event_state(@AModState) and (GDK_BUTTON1_MASK in AModState);
    if Msg.Msg = LM_HSCROLL then
    begin
      ACtl.FHThumbTracking := ADragging;
      ACtl.FHThumbPosition := APos;
    end else
    begin
      ACtl.FVThumbTracking := ADragging;
      ACtl.FVThumbPosition := APos;
    end;
    if not ADragging then
    begin
      Msg.ScrollCode := SB_THUMBPOSITION;
      TGtk3Widget(AData).DeliverMessage(Msg, False);
      Msg.ScrollCode := SB_ENDSCROLL;
      TGtk3Widget(AData).DeliverMessage(Msg, False);
    end;
  end else
    ARange^.set_state_flags([GTK_STATE_FLAG_ACTIVE], True);

  if ([wtScrollingWinControl, wtWindow, wtHintWindow, wtDialog] * TGtk3Widget(AData).WidgetType <> []) and
  ((Msg.ScrollCode = SB_LINEUP) or (Msg.ScrollCode = SB_LINEDOWN)) then
    Result := gtk_true;
  {$IFDEF GTK3DEBUGSCROLL}
  DebugLn('<RangeChangeValue: Result=',dbgs(Result),' FuturePos=', dbgs(Msg.Pos),' ScrollCode=',dbgs(Msg.ScrollCode),' InUpdate=',dbgs(TGtk3Widget(AData).InUpdate));
  {$ENDIF}
end;

class procedure TGtk3ScrollableWin.RangeEventAfter(AWidget: PGtkWidget; AEvent: PGdkEvent;
  AData: gpointer); cdecl;
var
  ACtl: TGtk3ScrollableWin;
  Msg: TLMVScroll;
begin
  if (AEvent^.type_ <> GDK_BUTTON_RELEASE) or (AEvent^.button.button <> 1) then
    exit;
  ACtl := TGtk3ScrollableWin(AData);
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  if PGtkOrientable(AWidget)^.get_orientation = GTK_ORIENTATION_HORIZONTAL then
  begin
    if not ACtl.FHThumbTracking then
      exit;
    ACtl.FHThumbTracking := False;
    Msg.Msg := LM_HSCROLL;
    Msg.Pos := ACtl.FHThumbPosition;
  end else
  begin
    if not ACtl.FVThumbTracking then
      exit;
    ACtl.FVThumbTracking := False;
    Msg.Msg := LM_VSCROLL;
    Msg.Pos := ACtl.FVThumbPosition;
  end;
  Msg.SmallPos := Min(Msg.Pos, High(Msg.SmallPos));
  Msg.ScrollBar := HWND(ACtl);
  Msg.ScrollCode := SB_THUMBPOSITION;
  ACtl.DeliverMessage(Msg, False);
  Msg.ScrollCode := SB_ENDSCROLL;
  ACtl.DeliverMessage(Msg, False);
end;

class procedure TGtk3ScrollableWin.RangeValueChanged(range: PGtkRange;
  data: gpointer); cdecl;
var
  PrevValue, CurrentValue, Delta: gdouble;
  Control: TGtk3ScrollableWin;
  Msg: TLMVScroll;
  APressed, AMouseOver: boolean;
  Adjustment: PGtkAdjustment;
  AAtGTKMax: Boolean;
  ASBAlloc: TGtkAllocation;
  AScrollBar: PGtkWidget;
begin
  Control := TGtk3ScrollableWin(data);
  {$IFDEF GTK3DEBUGSCROLL}
  writeln('>TGtk3ScrollableWin.RangeValueChanged ', dbgsName(Control.LCLObject), ' InUpdate=', Control.InUpdate);
  {$ENDIF}
  if Control.InUpdate then
  begin
    {$IFDEF GTK3DEBUGSCROLL}
    writeln('<TGtk3ScrollableWin.RangeValueChanged exiting because of InUpdate lock.');
    {$ENDIF}
    exit;
  end else
  begin
    {$IFDEF GTK3DEBUGSCROLL}
    writeln('  setting InUpdate lock.');
    {$ENDIF}
    Control.BeginUpdate;
  end;

  Adjustment := gtk_range_get_adjustment(range);
  CurrentValue := gtk_adjustment_get_value(Adjustment);
  PrevValue := gtk_adjustment_get_lower(Adjustment); // Store the previous position before it changes

  Delta := CurrentValue - PrevValue;

  if Delta <> 0 then
  begin
    if gtk_orientable_get_orientation(PGtkOrientable(range)) = GTK_ORIENTATION_VERTICAL then
    begin
      Msg.Msg := LM_VSCROLL;
    end
    else
    begin
      Msg.Msg := LM_HSCROLL;
    end;

    APressed := Control.CheckIfScrollbarPressed(PGtkScrollBar(range), AMouseOver, GDK_BUTTON1_MASK);
    if Msg.Msg = LM_VSCROLL then
      APressed := APressed or Control.FVThumbTracking
    else
      APressed := APressed or Control.FHThumbTracking;
    if APressed then
      Msg.ScrollCode := SB_THUMBTRACK
    else
      Msg.ScrollCode := SB_THUMBPOSITION;

    AAtGTKMax := (Adjustment^.page_size > 0) and
                 (CurrentValue >= Adjustment^.upper - Adjustment^.page_size - 0.5);

    //Convert pixel position back to logical if needed
    if Msg.Msg = LM_VSCROLL then
    begin
      if Assigned(Control.LCLVAdj) and (Control.LCLVAdj^.upper > 0) and
         (Adjustment^.upper > Control.LCLVAdj^.upper + 0.5) then
        CurrentValue := CurrentValue * Control.LCLVAdj^.upper / Adjustment^.upper;

      if AAtGTKMax and Assigned(Control.LCLVAdj) and
         (Control.LCLVAdj^.upper > 0) and (Control.LCLVAdj^.page_size > 0) then
        CurrentValue := Control.LCLVAdj^.upper - Control.LCLVAdj^.page_size + 1
      else if AAtGTKMax then
        CurrentValue := Adjustment^.upper - Adjustment^.page_size;
    end else
    begin
      if Assigned(Control.LCLHAdj) and (Control.LCLHAdj^.upper > 0) and
         (Adjustment^.upper > Control.LCLHAdj^.upper + 0.5) then
        CurrentValue := CurrentValue * Control.LCLHAdj^.upper / Adjustment^.upper;

      if AAtGTKMax and Assigned(Control.LCLHAdj) and
         (Control.LCLHAdj^.upper > 0) and (Control.LCLHAdj^.page_size > 0) then
        CurrentValue := Control.LCLHAdj^.upper - Control.LCLHAdj^.page_size + 1
      else if AAtGTKMax then
        CurrentValue := Adjustment^.upper - Adjustment^.page_size;
    end;

    Msg.Pos := Round(CurrentValue);
    Msg.ScrollBar := HWND(Control);

    Control.DeliverMessage(Msg);
  end;

  {$IFDEF GTK3DEBUGSCROLL}
  WriteLn('<TGtk3ScrollableWin.RangeValueChanged: CurrentValue=', CurrentValue:0:2, ', PrevValue=', PrevValue:0:2,
          ', Delta=', Delta:0:2, ', InUpdate=', Control.InUpdate, ' releasing lock ...');
  {$ENDIF}
  Control.EndUpdate;
  if (wtWindow in Control.WidgetType) and
     Assigned(Control.LCLObject) and
     (Control.LCLObject is TCustomForm) and
     TCustomForm(Control.LCLObject).AutoScroll then
  begin
    AScrollBar := PGtkWidget(range);
    if AScrollBar^.get_realized and AScrollBar^.get_mapped then
    begin
      AScrollBar^.get_allocation(@ASBAlloc);
      AScrollBar^.size_allocate(@ASBAlloc);
    end;
  end;
end;

procedure TGtk3ScrollableWin.SetColor(AValue: TColor);
var
  ADisabledColor, BgColor: TGdkRGBA;
  AContainerWidget: PGtkWidget;
begin
  if [wtCustomControl, wtScrollingWinControl, wtWindow, wtHintWindow, wtMemo] * WidgetType <> [] then
  begin
    inherited SetColor(AValue);
    Exit;
  end;
  AContainerWidget := getContainerWidget;
  BgColor := TColortoTGdkRGBA(AValue);
  AContainerWidget^.get_style_context^.get_background_color([GTK_STATE_FLAG_INSENSITIVE], @ADisabledColor);
  if AValue = clDefault then
    gtk_widget_override_background_color(AContainerWidget, GTK_STATE_FLAG_NORMAL, nil)
  else
    gtk_widget_override_background_color(AContainerWidget, GTK_STATE_FLAG_NORMAL, @BgColor);
  BgColor := TColortoTGdkRGBA(clHighlight);
  gtk_widget_override_background_color(AContainerWidget, [GTK_STATE_FLAG_SELECTED], @BgColor);
  gtk_widget_override_background_color(AContainerWidget, [GTK_STATE_FLAG_INSENSITIVE], @ADisabledColor);
end;

function TGtk3ScrollableWin.ClientToScreen(var P: TPoint): boolean;
var
  gx, gy: gint;
  AWindow: PGdkWindow;
begin
  if [wtScrollingWinControl, wtWindow, wtHintWindow] * WidgetType <> [] then
    AWindow := PaintWindow
  else
  if wtCustomControl in WidgetType then
    AWindow := GetContainerWidget^.get_window
  else
    AWindow := nil;

  if Gtk3SafeWindowOrigin(AWindow, @gx, @gy) then
  begin
    P := Point(P.X + gx, P.Y + gy);
    Result := True;
  end else
    Result := inherited ClientToScreen(P);
end;

function TGtk3ScrollableWin.ScreenToClient(var P: TPoint): Integer;
var
  gx, gy: gint;
  AWindow: PGdkWindow;
begin
  if [wtScrollingWinControl, wtWindow, wtHintWindow] * WidgetType <> [] then
    AWindow := PaintWindow
  else
  if wtCustomControl in WidgetType then
    AWindow := GetContainerWidget^.get_window
  else
    AWindow := nil;

  if Gtk3SafeWindowOrigin(AWindow, @gx, @gy) then
  begin
    dec(P.X, gx);
    dec(P.Y, gy);
    Result := 0;
  end else
    Result := inherited ScreenToClient(P);
end;

procedure TGtk3ScrollableWin.DestroyWidget;
begin
  if Assigned(LCLHAdj) then
    LCLHAdj^.unref;
  if Assigned(LCLVAdj) then
    LCLVAdj^.unref;
  LCLHAdj := nil;
  LCLVAdj := nil;
  inherited DestroyWidget;
end;

procedure TGtk3ScrollableWin.SetScrollBarsSignalHandlers(const
  AIsHorizontalScrollBar:boolean);
begin
  {TODO: create real instances for scrollbars via TGtk3Widget.CreateFrom() ?}
  if IsDesigning then
    exit;
  FBorderStyle := bsNone;
  if AIsHorizontalScrollBar then
  begin
    if not FHBarInitialized then
    begin
      g_signal_connect_data(getHorizontalScrollbar, 'change-value',
        TGCallback(@RangeChangeValue), Self, nil, G_CONNECT_DEFAULT);
      g_signal_connect_data(getHorizontalScrollbar, 'event-after',
        TGCallback(@RangeEventAfter), Self, nil, G_CONNECT_DEFAULT);
    end;
    FHBarInitialized := True;
  end else
  begin
    if not FVBarInitialized then
    begin
      g_signal_connect_data(getVerticalScrollbar, 'change-value',
        TGCallback(@RangeChangeValue), Self, nil, G_CONNECT_DEFAULT);
      g_signal_connect_data(getVerticalScrollbar, 'event-after',
        TGCallback(@RangeEventAfter), Self, nil, G_CONNECT_DEFAULT);
    end;
    FVBarInitialized := True;
  end;
end;

{$IFDEF GTK3DEBUGSIZE}
function GetViewportClientAreaWithScrollbars(ScrolledWindow: PGtkScrolledWindow): TRect;
var
  Viewport: PGtkViewport;
  ViewportAllocation, HScrollbarAllocation, VScrollbarAllocation: TGtkAllocation;
  Padding, Border: TGtkBorder;
  HScrollbar, VScrollbar: PGtkWidget;
  HScrollbarHeight, VScrollbarWidth: Integer;
  ScrollPolicyH, ScrollPolicyV: TGtkPolicyType;
  StyleContext: PGtkStyleContext;
begin

  FillChar(Result, SizeOf(Result), 0);
  HScrollbarHeight := 0;
  VScrollbarWidth := 0;

  Viewport := PGtkViewport(gtk_bin_get_child(PGtkBin(ScrolledWindow)));
  if Viewport = nil then
  begin
    writeln('Viewport not found.');
    Exit;
  end;

  gtk_widget_get_allocation(PGtkWidget(Viewport), @ViewportAllocation);

  //Get the style context for padding and border
  StyleContext := gtk_widget_get_style_context(PGtkWidget(Viewport));
  FillChar(Padding, SizeOf(Padding), 0);
  FillChar(Border, SizeOf(Border), 0);


  gtk_style_context_get_padding(StyleContext, GTK_STATE_FLAG_NORMAL, @Padding);
  gtk_style_context_get_border(StyleContext, GTK_STATE_FLAG_NORMAL, @Border);

  // Check scrollbar visibility policies
  gtk_scrolled_window_get_policy(ScrolledWindow, @ScrollPolicyH, @ScrollPolicyV);

  //Check if the horizontal scrollbar is visible
  HScrollbar := gtk_scrolled_window_get_hscrollbar(ScrolledWindow);
  if (HScrollbar <> nil) and gtk_widget_get_visible(HScrollbar) and (ScrollPolicyH <> GTK_POLICY_NEVER) then
  begin
    gtk_widget_get_allocation(HScrollbar, @HScrollbarAllocation);
    HScrollbarHeight := HScrollbarAllocation.height;
  end;

  //Check if the vertical scrollbar is visible
  VScrollbar := gtk_scrolled_window_get_vscrollbar(ScrolledWindow);
  if (VScrollbar <> nil) and gtk_widget_get_visible(VScrollbar) and (ScrollPolicyV <> GTK_POLICY_NEVER) then
  begin
    gtk_widget_get_allocation(VScrollbar, @VScrollbarAllocation);
    VScrollbarWidth := VScrollbarAllocation.width;
  end;

  //Now we calculate the client area.
  Result.Left := ViewportAllocation.x + Border.left + Padding.left;
  Result.Top := ViewportAllocation.y + Border.top + Padding.top;
  Result.Right := ViewportAllocation.x + ViewportAllocation.width - Border.right - Padding.right - VScrollbarWidth;
  Result.Bottom := ViewportAllocation.y + ViewportAllocation.height - Border.bottom - Padding.bottom - HScrollbarHeight;

  writeln(Format('Client Area Calculation: Left=%d, Top=%d, Right=%d, Bottom=%d',
    [Result.Left, Result.Top, Result.Right, Result.Bottom]));
end;
{$ENDIF}

function TGtk3ScrollableWin.getClientBounds: TRect;
var
  Allocation: TGtkAllocation;
  x:gint;
  y:gint;
  w:gint;
  h:gint;
  AViewport:PGtkViewport;
  AWindow:PGdkWindow;
  VOffset, HOffset:gint;
  Bar:PGtkScrollbar;
begin
  Result := Rect(0, 0, 0, 0);
  if IsWidgetOK then
  begin
    if [wtLayout] * WidgetType <> [] then
    begin
      Result := Rect(0, 0, 0, 0);
      AWindow := PGtkLayout(getContainerWidget)^.get_window;
      if Assigned(AWindow) and Gtk3IsGdkWindow(AWindow) then
      begin
        Bar := getHorizontalScrollbar;
        if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
          HOffset := Bar^.get_allocated_height
        else
          HOffset := 0;
        Bar := getVerticalScrollbar;
        if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
          VOffset := Bar^.get_allocated_width
        else
          VOffset := 0;
        AWindow^.get_geometry(@x, @y, @w, @h);
        Result := Bounds(x, y, w - VOffset, h - HOffset);
      end;
      OffsetRect(Result, -Result.Left, -Result.Top);
      exit;
    end;
    AViewport := getViewPort;
    if Assigned(AViewport) and Gtk3IsGdkWindow(AViewport^.get_view_window) then
    begin
      AWindow := AViewport^.get_view_window;
      if Assigned(AWindow) then
      begin
        Bar := getHorizontalScrollbar;
        if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
          HOffset := Bar^.get_allocated_height
        else
          HOffset := 0;
        Bar := getVerticalScrollbar;
        if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
          VOffset := Bar^.get_allocated_width
        else
          VOffset := 0;
        AViewPort^.get_view_window^.get_geometry(@x, @y, @w, @h);
        Result := Bounds(x, y, w - VOffset, h - HOffset);
      end else
      begin
        AViewPort^.get_allocation(@Allocation);
        Result := RectFromGtkAllocation(Allocation);
      end;
    end else
    begin
      getContainerWidget^.get_allocation(@Allocation);
      Result := RectFromGtkAllocation(Allocation);
    end;
  end;
  if (Self is TGtk3Window) then
    exit;
  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(AViewPort) then
    DebugLn('TGtk3ScrollableWin.getClientBounds result ',dbgs(Result),' from viewport ',dbgsName(LCLObject))
  else
    ;//DebugLn('TGtk3ScrollableWin.getClientBounds result ',dbgs(Result),' no viewport ',dbgsName(LCLObject));
  {$ENDIF}
end;

function TGtk3ScrollableWin.getViewport:PGtkViewport;
begin
  Result := nil;
end;

{ TGtk3Memo }

class procedure TGtk3Memo.MemoTextChanged(aBuffer: PGtkTextBuffer; aData: gPointer); cdecl;
var
  Mess: TLMessage;
begin
  Mess := Default(TLMessage);
  if (aData = nil) then
    exit;
  if not Assigned(TGtk3Widget(aData).LCLObject) then
    exit;
  Mess.Msg := CM_TEXTCHANGED;
  LCLMessageGlue.DeliverMessage(TGtk3Widget(aData).LCLObject, Mess);
end;

function TGtk3Memo.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AMemo: TCustomMemo;
  ABuffer: PGtkTextBuffer;
  AScrollStyle: TGtkScrollStyle;
begin

  FKeysToEat := [];
  AMemo := TCustomMemo(LCLObject);

  FWidgetType := FWidgetType + [wtMemo, wtScrollingWin];
  Result := LCLGtkScrolledWindowNew;

  FCentralWidget := PGtkTextView(TGtkTextView.new);

  FCentralWidget^.set_has_window(True);

  if AMemo.WordWrap then
    PGtkTextView(FCentralWidget)^.set_wrap_mode(GTK_WRAP_WORD)
  else
    PGtkTextView(FCentralWidget)^.set_wrap_mode(GTK_WRAP_NONE);

  ABuffer := TGtkTextBuffer.new(TGtkTextTagTable.new);
  {%H-}ABuffer^.set_text(PgChar(AMemo.Text), -1);
  PGtkTextView(FCentralWidget)^.set_buffer(ABuffer);

  PGtkScrolledWindow(Result)^.add(FCentralWidget);

  AScrollStyle := Gtk3TranslateScrollStyle(AMemo.ScrollBars);

  //memo without scrollbars still grows if policy is NEVER, so cheat gtk.
  if AScrollStyle.Horizontal = GTK_POLICY_NEVER then
    AScrollStyle.Horizontal := GTK_POLICY_EXTERNAL;
  if AScrollStyle.Vertical = GTK_POLICY_NEVER then
    AScrollStyle.Vertical := GTK_POLICY_EXTERNAL;

  PGtkScrolledWindow(Result)^.set_policy(AScrollStyle.Horizontal, AScrollStyle.Vertical);

  PGtkScrolledWindow(Result)^.set_shadow_type(BorderStyleShadowMap[AMemo.BorderStyle]);
  PGtkScrolledWindow(Result)^.get_vscrollbar^.set_can_focus(False);
  PGtkScrolledWindow(Result)^.get_hscrollbar^.set_can_focus(False);

  FCentralWidget^.set_can_focus(True);
  PGtkScrolledWindow(Result)^.set_can_focus(False);
end;

procedure TGtk3Memo.InitializeWidget;
const
  CDisabledCss: PChar = 'textview text:disabled, textview:disabled text { color: mix(@theme_fg_color, @theme_bg_color, 0.55); }';
var
  ATextView: PGtkTextView;
  AContext: PGtkStyleContext;
  NormalColor, DisabledColor: TGdkRGBA;
  ACssProvider: PGtkCssProvider;
  ThemeHasDisabledColor: Boolean;
begin
  inherited InitializeWidget;
  ATextView := PGtkTextView(getContainerWidget);
  g_signal_connect_data(ATextView^.get_buffer,'changed', TGCallBack(@MemoTextChanged), Self, nil, G_CONNECT_DEFAULT);

  AContext := gtk_widget_get_style_context(PGtkWidget(ATextView));
  gtk_style_context_get_color(AContext, GTK_STATE_FLAG_NORMAL, @NormalColor);
  gtk_style_context_get_color(AContext, [GTK_STATE_FLAG_INSENSITIVE], @DisabledColor);

  ThemeHasDisabledColor := (Abs(NormalColor.red   - DisabledColor.red)   > 0.01) or
                           (Abs(NormalColor.green - DisabledColor.green) > 0.01) or
                           (Abs(NormalColor.blue  - DisabledColor.blue)  > 0.01) or
                           (Abs(NormalColor.alpha - DisabledColor.alpha) > 0.01);

  if not ThemeHasDisabledColor then
  begin
    ACssProvider := gtk_css_provider_new();
    gtk_css_provider_load_from_data(ACssProvider, CDisabledCss, -1, nil);
    gtk_style_context_add_provider(AContext,
      PGtkStyleProvider(ACssProvider), GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
    g_object_unref(ACssProvider);
  end;
end;


function TGtk3Memo.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := False;
end;

function TGtk3Memo.getHorizontalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_hscrollbar);
  if Result <> nil then
    SetScrollBarsSignalHandlers(True);
end;

function TGtk3Memo.getVerticalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_vscrollbar);
  if Result <> nil then
    SetScrollBarsSignalHandlers(False);
end;

function TGtk3Memo.GetScrolledWindow: PGtkScrolledWindow;
begin
  if IsWidgetOK then
    Result := PGtkScrolledWindow(Widget)
  else
    Result := nil;
end;

function TGtk3Memo.getSelStart: Integer;
var
  AStart, AStop: gint;
  ATextView: PGtkTextView;
  ATextBuffer: PGtkTextBuffer;
  ATextMark: PGtkTextMark;
  ATextIter, AStartIter, AEndIter: TGtkTextIter;
begin
  Result := 0;
  ATextView := PGtkTextView(GetContainerWidget);
  ATextBuffer := gtk_text_view_get_buffer(ATextView);
  ATextMark := gtk_text_buffer_get_insert(ATextBuffer);
  gtk_text_buffer_get_iter_at_mark(ATextBuffer, @ATextIter, ATextMark);

  Result := gtk_text_iter_get_offset(@ATextIter);
  if getSelLength = 0 then Exit;

  if not gtk_text_buffer_get_selection_bounds(ATextBuffer, @AStartIter, @AEndIter) then
    exit;

  AStart := gtk_text_iter_get_offset(@AStartIter);
  AStop := gtk_text_iter_get_offset(@AEndIter);

  Result := Min(AStart, AStop);
end;

function TGtk3Memo.getSelLength: Integer;
var
  ATextView: PGtkTextView;
  ATextBuffer: PGtkTextBuffer;
  AStartIter, AEndIter: TGtkTextIter;
begin
  Result := 0;
  ATextView := PGtkTextView(GetContainerWidget);
  ATextBuffer := gtk_text_view_get_buffer(ATextView);
  if not gtk_text_buffer_get_selection_bounds(ATextBuffer, @AStartIter, @AEndIter) then
    exit;
  Result := Abs(gtk_text_iter_get_offset(@AEndIter) - gtk_text_iter_get_offset(@AStartIter));
end;

procedure TGtk3Memo.setSelStart(AValue: Integer);
var
  AIter: TGtkTextIter;
  ATextView: PGtkTextView;
  ATextMark: PGtkTextMark;
begin
  if not IsWidgetOk then
    exit;
  ATextView := PGtkTextView(GetContainerWidget);
  gtk_text_buffer_get_iter_at_offset(ATextView^.get_buffer, @AIter, AValue);
  gtk_text_buffer_place_cursor(ATextView^.get_buffer, @AIter);
  ATextMark := gtk_text_buffer_get_insert(ATextView^.get_buffer);
  gtk_text_view_scroll_to_mark(ATextView, ATextMark, 0, True, 0, 1);
end;

procedure TGtk3Memo.setSelLength(AValue: Integer);
var
  AStart: gint;
  AStop: gint;
  ATextView: PGtkTextView;
  ATextBuffer: PGtkTextBuffer;
  AStartIter, AEndIter: TGtkTextIter;
begin
  if not IsWidgetOk then
    exit;
  ATextView := PGtkTextView(GetContainerWidget);
  ATextBuffer := ATextView^.get_buffer;
  AStart := getSelStart;
  gtk_text_buffer_get_iter_at_offset(ATextBuffer, @AStartIter, AStart);
  gtk_text_buffer_get_iter_at_offset(ATextBuffer, @AEndIter, AStart + AValue);
  gtk_text_buffer_select_range(ATextBuffer, @AStartIter, @AEndIter);
end;

procedure TGtk3Memo.setSelText(const ANewSelText: string);
var
  StartIter, EndIter: TGtkTextIter;
  Buffer: PGtkTextBuffer;
begin
  Buffer := PGtkTextView(GetContainerWidget)^.get_buffer;
  if gtk_text_buffer_get_has_selection(Buffer) then
    gtk_text_buffer_delete_selection(Buffer, True, True);
  gtk_text_buffer_get_iter_at_mark(Buffer, @StartIter,
    gtk_text_buffer_get_insert(Buffer));
  gtk_text_buffer_insert(Buffer, @StartIter, PgChar(ANewSelText), Length(ANewSelText));
end;

function TGtk3Memo.GetAlignment: TAlignment;
var
  AJustification: TGtkJustification;
begin
  Result := taLeftJustify;
  if IsWidgetOk then
  begin
    AJustification := PGtkTextView(GetContainerWidget)^.get_justification;
    if AJustification = GTK_JUSTIFY_RIGHT then
      Result := taRightJustify
    else
    if AJustification = GTK_JUSTIFY_CENTER then
      Result := taCenter;
  end;
end;

function TGtk3Memo.GetCaretPos: TPoint;
var
  ATextView: PGtkTextView;
  ATextBuffer: PGtkTextBuffer;
  AIter: TGtkTextIter;
  AOffset: Integer;
  Rect: TGdkRectangle;
  YTop, YBottom: gint;
begin
  ATextView := PGtkTextView(GetContainerWidget);
  ATextBuffer := gtk_text_view_get_buffer(ATextView);

  AOffset := GetSelStart - GetSelLength;
  gtk_text_buffer_get_iter_at_offset(ATextBuffer, @AIter, AOffset);
  gtk_text_view_get_iter_location(ATextView, @AIter, @Rect);
  gtk_text_view_get_line_yrange(ATextView, @AIter, @YTop, @YBottom);
  Result.Y := gtk_text_iter_get_line(@AIter);
  if Rect.y > YTop then
    Result.Y := Result.Y + ((Rect.y - YTop) div (YBottom - YTop));
  Result.X := gtk_text_iter_get_line_offset(@AIter);
end;

function TGtk3Memo.GetReadOnly: Boolean;
begin
  Result := True;
  if IsWidgetOk then
    Result := not PGtkTextView(GetContainerWidget)^.get_editable;
end;

function TGtk3Memo.GetWantTabs: Boolean;
begin
  Result := False;
  if IsWidgetOK then
    Result := PGtkTextView(GetContainerWidget)^.get_accepts_tab;
end;

function TGtk3Memo.GetWordWrap: Boolean;
begin
  Result := True;
  if IsWidgetOk then
    Result := PGtkTextView(GetContainerWidget)^.get_wrap_mode = GTK_WRAP_WORD;
end;

procedure TGtk3Memo.SetAlignment(AValue: TAlignment);
begin
  if IsWidgetOk then
    PGtkTextView(GetContainerWidget)^.set_justification(AGtkJustification[AValue]);
end;

procedure TGtk3Memo.SetCaretPos(AValue: TPoint);
var
  Iter: TGtkTextIter;
  ABuffer: PGtkTextBuffer;
begin
  ABuffer := gtk_text_view_get_buffer(PGtkTextView(getContainerWidget));
  gtk_text_buffer_get_iter_at_offset(ABuffer, @Iter, AValue.X);
  gtk_text_buffer_place_cursor(ABuffer, @Iter);
end;

procedure TGtk3Memo.SetReadOnly(AValue: Boolean);
begin
  if IsWidgetOk then
    PGtkTextView(GetContainerWidget)^.set_editable(not AValue);
end;

procedure TGtk3Memo.SetWantTabs(AValue: Boolean);
begin
  if IsWidgetOK then
    PGtkTextView(GetContainerWidget)^.set_accepts_tab(AValue);
end;

procedure TGtk3Memo.SetWordWrap(AValue: Boolean);
begin
  if IsWidgetOk then
  begin
    if AValue then
      PGtkTextView(GetContainerWidget)^.set_wrap_mode(GTK_WRAP_WORD)
    else
      PGtkTextView(GetContainerWidget)^.set_wrap_mode(GTK_WRAP_NONE);
  end;
end;

function TGtk3Memo.getText: String;
var
  ABuffer: PGtkTextBuffer;
  AIter: TGtkTextIter;
  ALastIter: TGtkTextIter;
  AStr: PChar;
begin
  Result := '';
  if IsWidgetOk then
  begin
    ABuffer := PGtkTextView(FCentralWidget)^.get_buffer;
    ABuffer^.get_start_iter(@AIter);
    ABuffer^.get_end_iter(@ALastIter);
    AStr := ABuffer^.get_text(@AIter, @ALastIter, False);
    if AStr <> nil then
    begin
      Result := AStr;
      g_free(AStr);
    end;
  end;
  // DebugLn('TGtk3Memo.getText Result=',Result);
end;

procedure TGtk3Memo.setText(const AValue: String);
var
  ABuffer: PGtkTextBuffer;
  AIter: PGtkTextIter;
begin
  // DebugLn('TGtk3Memo.setText AValue=',AValue);
  if IsWidgetOk then
  begin
    ABuffer := PGtkTextView(FCentralWidget)^.get_buffer;
    ABuffer^.set_text(PgChar(AValue), -1);
    AIter:=nil;
    ABuffer^.get_start_iter(AIter);
    ABuffer^.place_cursor(AIter);
  end;
end;

{ TGtk3ListBox }

class procedure TGtk3ListBox.ListBoxSelectionChanged({%H-}ASelection: PGtkTreeSelection; AData: GPointer); cdecl;
var
  Msg: TLMessage;
begin
  // DebugLn('Gtk3ListBoxSelectionChanged ');
  FillChar(Msg{%H-}, SizeOf(Msg), #0);
  Msg.Msg := LM_SELCHANGE;
  if not TGtk3Widget(AData).InUpdate then
    TGtk3Widget(AData).DeliverMessage(Msg, False);
end;

function TGtk3ListBox.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AListBox: TCustomListBox;
  ListStore: PGtkListStore;
  ItemList: TGtkListStoreStringList;
  AColumn: PGtkTreeViewColumn;
  Renderer : PGtkCellRenderer;
begin
  FListBoxStyle := lbStandard;

  FWidgetType := FWidgetType + [wtTreeModel, wtListBox, wtScrollingWin];
  AListBox := TCustomListBox(LCLObject);


  Result := LCLGtkScrolledWindowNew;
  {$IFDEF GTK3DEBUGHEIGHTZERO}
  writeln(Format('TGtk3ListBox.CreateWidget: LCLGtkScrolledWindowNew → %p type=%s lcl=%s',
    [PGtkWidget(Result),
     g_type_name(PGtkWidget(Result)^.g_type_instance.g_class^.g_type),
     IfThen(Assigned(LCLObject), LCLObject.Name + ':' + LCLObject.ClassName, 'nil')]));
  {$ENDIF}
  Result^.show;

  ListStore := gtk_list_store_new (2, [G_TYPE_STRING, G_TYPE_POINTER, nil]);
  FCentralWidget := TGtkTreeView.new_with_model(PGtkTreeModel(ListStore));
  PGtkTreeView(FCentralWidget)^.set_headers_visible(False);
  g_object_unref (liststore);

  ItemList := TGtkListStoreStringList.Create(PGtkListStore(PGtkTreeView(FCentralWidget)^.get_model), 0, LCLObject);
  g_object_set_data(PGObject(FCentralWidget),GtkListItemLCLListTag, ItemList);

  Renderer := LCLIntfCellRenderer_New();

  g_object_set_data(PGObject(renderer), 'lclwidget', Self);

  AColumn := gtk_tree_view_column_new_with_attributes ('LISTITEMS', renderer,
             ['text', 0, nil]);

  g_object_set_data(PGObject(AColumn), 'lclwidget', Self);

  // maybe create GtkCellLayout class with our implementation and set that layout
  // to AColumn
  // PGtkCellLayout(AColumn)^.set_cell_data_func()
  // PGtkCellLayout(AColumn)^.set_cell_data_func(renderer, @LCLIntfRenderer_GtkCellLayoutDataFunc, Self, nil);
  AColumn^.set_cell_data_func(renderer, @LCLIntfRenderer_ColumnCellDataFunc, Self, nil);

  PGtkTreeView(FCentralWidget)^.append_column(AColumn);

  AColumn^.set_clickable(True);

  // AColumn^set_cell_data_func(AColumn, renderer, @LCLIntfRenderer_ColumnCellDataFunc, Self, nil);

  PGtkScrolledWindow(Result)^.add(FCentralWidget);

  PGtkScrolledWindow(Result)^.get_vscrollbar^.set_can_focus(False);
  PGtkScrolledWindow(Result)^.get_hscrollbar^.set_can_focus(False);
  PGtkScrolledWindow(Result)^.set_policy(GTK_POLICY_EXTERNAL, GTK_POLICY_AUTOMATIC);

  FListBoxStyle := AListBox.Style;
  if FListBoxStyle <> lbOwnerDrawVariable then
  begin
    AColumn^.set_sizing(GTK_TREE_VIEW_COLUMN_FIXED);
    PGtkTreeView(FCentralWidget)^.set_fixed_height_mode(True);
  end;

end;

function TGtk3ListBox.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := False;
end;

procedure TGtk3ListBox.InitializeWidget;
begin
  inherited InitializeWidget;
  if not IsDesigning then
    g_signal_connect_data(GetSelection, 'changed', TGCallback(@ListBoxSelectionChanged), Self, nil, G_CONNECT_DEFAULT);
end;

procedure TGtk3ListBox.SetFocus;
var
  ATreeView: PGtkTreeView;
  ASelection: PGtkTreeSelection;
  APath: PGtkTreePath;
  AMode: TGtkSelectionMode;
begin
  if IsWidgetOk and Gtk3IsWidget(GetContainerWidget) then
  begin
    ATreeView := PGtkTreeView(GetContainerWidget);
    ASelection := ATreeView^.get_selection;
    AMode := ASelection^.get_mode;
    APath := nil;
    ATreeView^.get_cursor(@APath, nil);
    if APath <> nil then
      gtk_tree_path_free(APath)
    else
    if (AMode in [GTK_SELECTION_SINGLE, GTK_SELECTION_BROWSE]) and
      (ASelection^.count_selected_rows = 0) and
      (gtk_tree_model_iter_n_children(ATreeView^.get_model, nil) > 0) then
    begin
      BeginUpdate;
      try
        ASelection^.set_mode(GTK_SELECTION_NONE);
        APath := gtk_tree_path_new_first;
        ATreeView^.set_cursor(APath, nil, False);
        gtk_tree_path_free(APath);
        ASelection^.set_mode(AMode);
      finally
        EndUpdate;
      end;
    end;
  end;
  inherited SetFocus;
end;

function TGtk3ListBox.getHorizontalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_hscrollbar);
end;

function TGtk3ListBox.getVerticalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_vscrollbar);
end;

function TGtk3ListBox.GetScrolledWindow: PGtkScrolledWindow;
begin
  if IsWidgetOK then
    Result := PGtkScrolledWindow(Widget)
  else
    Result := nil;
end;

function TGtk3ListBox.GetItemIndex: Integer;
var
  TreeView: PGtkTreeView;
  Path: PGtkTreePath;
  Column: PGtkTreeViewColumn;
  Selection: PGtkTreeSelection;
begin
  Result := -1;
  if Gtk3IsWidget(FWidget) then
  begin
    Path := nil;
    Column := nil;
    TreeView := PGtkTreeView(GetContainerWidget);
    TreeView^.get_cursor(@Path, @Column);
    if Path <> nil then
    begin
      Result := gtk_tree_path_get_indices(Path)^;
      if Result = 0 then
      begin
        Selection := TreeView^.get_selection;
        if not Selection^.path_is_selected(Path) then
          Result := -1;
      end;
      gtk_tree_path_free(Path);
    end;
  end;
end;

function TGtk3ListBox.GetMultiSelect: Boolean;
var
  Selection: PGtkTreeSelection;
begin
  if IsWidgetOk then
  begin
    Selection := GetSelection;
    if Selection <> nil then
      Result := Selection^.get_mode <> GTK_SELECTION_SINGLE;
  end;
end;

procedure TGtk3ListBox.SetItemIndex(AValue: Integer);
var
  TreeView: PGtkTreeView;
  Selection: PGtkTreeSelection;
  Path: PGtkTreePath;
begin
  if Gtk3IsWidget(FWidget) then
  begin
    TreeView := PGtkTreeView(GetContainerWidget);
    Selection := GetSelection;
    if (AValue < 0) then
      Path := nil
    else
      Path := gtk_tree_path_new_from_indices(AValue, [-1]);

    // if singleselection mode then selection = itemindex
    if Path <> nil then
    begin
      gtk_tree_view_set_cursor(TreeView, Path, nil, False);
    end else
    begin
      Path := gtk_tree_path_new_from_indices(0, [-1]);
        gtk_tree_view_set_cursor(TreeView, Path, nil, False);
      gtk_tree_selection_unselect_all(Selection);
    end;

    if Path <> nil then
      gtk_tree_path_free(Path);
  end;
end;

procedure TGtk3ListBox.SetListBoxStyle(AValue: TListBoxStyle);
begin
  if FListBoxStyle=AValue then Exit;
  FListBoxStyle:=AValue;
end;

procedure TGtk3ListBox.SetMultiSelect(AValue: Boolean);
var
  Selection: PGtkTreeSelection;
begin
  if IsWidgetOk then
  begin
    Selection := GetSelection;
    if Selection <> nil then
    begin
      if AValue then
        Selection^.set_mode(GTK_SELECTION_MULTIPLE)
      else
        Selection^.set_mode(GTK_SELECTION_SINGLE);
    end;
  end;
end;

function TGtk3ListBox.GetSelCount: Integer;
var
  Selection: PGtkTreeSelection;
  Rows: PGList;
  ListStoreModel: PGtkTreeModel;
  TmpList: PGList;
  Path: PGtkTreePath;
begin
  Result := 0;
  if not Gtk3IsWidget(FWidget) then
    exit;
  Selection := GetSelection;
  if Selection = nil then
    exit;
  Rows := Selection^.get_selected_rows(@ListStoreModel);
  Result := g_list_length(Rows);
  TmpList := Rows;
  while TmpList <> nil do
  begin
    Path := PGtkTreePath(TmpList^.data);
    if Assigned(Path) then
      gtk_tree_path_free(Path);
    TmpList := TmpList^.next;
  end;
  g_list_free(Rows);
end;

function TGtk3ListBox.GetSelection: PGtkTreeSelection;
begin
  if not IsWidgetOk then
    exit(nil);
  Result := PGtkTreeView(GetContainerWidget)^.get_selection;
end;

function TGtk3ListBox.GetItemRect(const AIndex: integer): TRect;
var
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
  AGdkRect: TGdkRectangle;
  ACol: PGtkTreeViewColumn;
  APath: PGtkTreePath;
begin
  Result := Rect(0, 0, 0, 0);
  AModel := PGtkTreeView(getContainerWidget)^.model;
  if AModel = nil then
    exit;
  if AModel^.iter_nth_child(@Iter, nil, AIndex) then
  begin
    ACol := gtk_tree_view_get_column(PGtkTreeView(getContainerWidget), 0);
    APath := AModel^.get_path(@Iter);
    gtk_tree_view_get_cell_area(PGtkTreeView(getContainerWidget), APath, ACol, @AGdkRect);
    gtk_tree_path_free(APath);
    Result := RectFromGdkRect(AGdkRect);
  end;
end;

function TGtk3ListBox.GetIndexAtXY(const X, Y: integer): integer;
var
  Path: PGtkTreePath;
  Column: PGtkTreeViewColumn;
  CellX, CellY: Integer;
  Indices: PInteger;
begin
  Result := -1;
  if gtk_tree_view_get_path_at_pos(PGtkTreeView(getContainerWidget), X, Y,
    @Path, @Column, @CellX, @CellY) then
  begin
    Indices := gtk_tree_path_get_indices(Path);
    if Assigned(Indices) then
      Result := Indices^;
    gtk_tree_path_free(Path);
  end;
end;

function TGtk3ListBox.GetItemSelected(const AIndex: Integer): Boolean;
var
  ASelection: PGtkTreeSelection;
  AModel: PGtkTreeModel;
  Item: TGtkTreeIter;
begin
  Result := False;

  if not IsWidgetOK then
    exit;

  AModel := PGtkTreeView(GetContainerWidget)^.model;

  if AModel = nil then
    exit;

  ASelection := GetSelection;

  if ASelection = nil then
    exit;

  if AModel^.iter_nth_child(@Item, nil, AIndex) then
    Result := ASelection^.iter_is_selected(@Item);
end;

function TGtk3ListBox.GetScrollWidth: integer;
begin
  Result := Round(getHorizontalScrollbar^.get_adjustment^.get_upper);
end;

procedure TGtk3ListBox.SetScrollWidth(const AValue: integer);
var
  AColumn: PGtkTreeViewColumn;
begin
  if not IsWidgetOk then
    exit;
  AColumn := gtk_tree_view_get_column(PGtkTreeView(GetContainerWidget), 0);
  if AValue > Widget^.get_allocated_width then
  begin
    if Assigned(AColumn) then
      gtk_tree_view_column_set_min_width(AColumn, AValue);
    HScrollBarPolicy := GTK_POLICY_AUTOMATIC;
  end else
  begin
    if Assigned(AColumn) then
      gtk_tree_view_column_set_min_width(AColumn, -1);
    HScrollBarPolicy := GTK_POLICY_EXTERNAL;
  end;
end;

procedure TGtk3ListBox.SelectItem(const AIndex: Integer; ASelected: Boolean);
var
  ASelection: PGtkTreeSelection;
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
begin
  if not IsWidgetOK then
    exit;

  AModel := PGtkTreeView(getContainerWidget)^.model;

  if AModel = nil then
    exit;

  ASelection := GetSelection;

  if AModel^.iter_nth_child(@Iter, nil, AIndex) then
  begin
    case ASelected of
      True:
        if not ASelection^.iter_is_selected(@Iter) then
          ASelection^.select_iter(@Iter);
      False:
        if ASelection^.iter_is_selected(@Iter) then
          ASelection^.unselect_iter(@Iter);
    end;
  end;
end;

procedure TGtk3ListBox.SetTopIndex(const AIndex: Integer);
var
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
  APath: PGtkTreePath;
begin
  AModel := PGtkTreeView(getContainerWidget)^.model;

  if not AModel^.iter_nth_child(@Iter, nil, AIndex) then
    exit;
  APath := AModel^.get_path(@Iter);
  PGtkTreeView(getContainerWidget)^.scroll_to_cell(APath, nil, False, 0.0, 0.0);
  APath^.free;
end;

{ TGtk3CheckListBox }

class procedure TGtk3CheckListBox.CheckListBoxDataFunc({%H-}tree_column: PGtkTreeViewColumn;
  cell: PGtkCellRenderer; tree_model: PGtkTreeModel; iter: PGtkTreeIter; {%H-}data: gPointer); cdecl;
var
  b: byte;
  ADisabled: gboolean;
  AValue: TCheckBoxState;
begin
  B := 0;
  ADisabled := False;
  gtk_tree_model_get(tree_model, iter, [gtk3CLBState, @b, -1]);
  gtk_tree_model_get(tree_model, iter, [gtk3CLBDisabled, @ADisabled, -1]);
  AValue := TCheckBoxState(b); // TCheckBoxState is 4 byte
  g_object_set(cell, 'inconsistent', [gboolean(AValue = cbGrayed), nil]);
  if AValue <> cbGrayed then
    gtk_cell_renderer_toggle_set_active(PGtkCellRendererToggle(cell), AValue = cbChecked);

  g_object_set(cell, 'activatable', [gboolean(not ADisabled), nil]);
end;

class procedure TGtk3CheckListBox.CheckListBoxToggle({%H-}cellrenderertoggle : PGtkCellRendererToggle;
  arg1 : PGChar; AData: GPointer); cdecl;
var
  Mess: TLMessage;
  Param: PtrInt;
  Iter : TGtkTreeIter;
  TreeView: PGtkTreeView;
  ListStore: PGtkTreeModel;
  Path: PGtkTreePath;
  AState: TCheckBoxState;
  AEvent: PGdkEvent;
  SkipToggle: Boolean;
  ARect: TGdkRectangle;
  Alloc: TGtkAllocation;
  AX, AY: gint;
begin
  AEvent := gtk_get_current_event;
  if AEvent <> nil then
  begin
    SkipToggle := AEvent^.type_ = GDK_KEY_PRESS;
    gdk_event_free(AEvent);
    if SkipToggle then
    begin
      Val(arg1, Param);
      TreeView := PGtkTreeView(TGtk3CheckListBox(AData).GetContainerWidget);
      Path := gtk_tree_path_new_from_indices(Param, [-1]);
      if Path <> nil then
      begin
        TreeView^.get_background_area(Path, nil, @ARect);
        TreeView^.convert_bin_window_to_widget_coords(0, ARect.y, @AX, @AY);
        PGtkWidget(TreeView)^.get_allocation(@Alloc);
        gtk_widget_queue_draw_area(PGtkWidget(TreeView), 0, AY, Alloc.width, ARect.height);
        gtk_tree_path_free(Path);
      end;
      Exit;
    end;
  end;
  Val(arg1, Param);

  TreeView := PGtkTreeView(TGtk3CheckListBox(AData).GetContainerWidget);
  ListStore := gtk_tree_view_get_model(TreeView);
  if gtk_tree_model_iter_nth_child(ListStore, @Iter, nil, Param) then
    begin
      TCustomCheckListBox(TGtk3Widget(AData).LCLObject).Toggle(Param);
      AState := TCustomCheckListBox(TGtk3Widget(AData).LCLObject).State[Param];
      gtk_list_store_set(PGtkListStore(ListStore), @Iter, [gtk3CLBState,
        Byte(AState), -1]);
    end;


  Path := gtk_tree_path_new_from_indices(Param, [-1]);
  if Path <> nil then
  begin
    gtk_tree_view_set_cursor(TreeView, Path, nil, False);
    gtk_tree_path_free(Path);
  end;

  FillChar(Mess{%H-}, SizeOf(Mess), #0);
  Mess.Msg := LM_CHANGED;

  Mess.Result := 0;
  Mess.WParam := Param;
  LCLMessageGlue.DeliverMessage(TGtk3Widget(AData).LCLObject, Mess);

end;

function TGtk3CheckListBox.CreateWidget(const Params: TCreateParams
  ): PGtkWidget;
var
  ACheckListBox: TCustomCheckListBox;
  ListStore: PGtkListStore;
  ItemList: TGtkListStoreStringList;
  AColumn: PGtkTreeViewColumn;
  Toggle: PGtkCellRendererToggle;
  Renderer : PGtkCellRenderer;
begin
  FWidgetType := FWidgetType + [wtTreeModel, wtListBox, wtCheckListBox, wtScrollingWin];
  ACheckListBox := TCustomCheckListBox(LCLObject);
  FListBoxStyle := lbStandard;

  Result := LCLGtkScrolledWindowNew;
  Result^.show;

  ListStore := gtk_list_store_new (4, [G_TYPE_UCHAR, G_TYPE_STRING, G_TYPE_POINTER, G_TYPE_BOOLEAN, nil]);
  FCentralWidget := TGtkTreeView.new_with_model(PGtkTreeModel(ListStore));
  PGtkTreeView(FCentralWidget)^.set_headers_visible(False);
  g_object_unref (liststore);

  AColumn := gtk_tree_view_column_new;

  // checkable column
  Toggle := gtk_cell_renderer_toggle_new;
  g_object_set_data(PGObject(Toggle), 'lclwidget', Self);

  AColumn^.set_title('CHECKBINS');
  AColumn^.pack_start(Toggle, True);
  AColumn^.set_cell_data_func(Toggle, TGtkTreeCellDataFunc(@CheckListBoxDataFunc), Self, nil);
  Toggle^.set_active(True);
  PGtkTreeView(FCentralWidget)^.append_column(AColumn);
  AColumn^.set_clickable(True);

  g_signal_connect_data(Toggle, 'toggled', TGCallback(@CheckListBoxToggle), Self, nil, G_CONNECT_DEFAULT);

  Renderer := LCLIntfCellRenderer_New(); // gtk_cell_renderer_text_new;

  g_object_set_data(PGObject(Renderer), 'lclwidget', Self);

  AColumn := gtk_tree_view_column_new_with_attributes ('LISTITEMS', Renderer,
             ['text', 1, nil]);

  g_object_set_data(PGObject(AColumn), 'lclwidget', Self);

  // AColumn^.pack_start(Renderer, True);

  AColumn^.set_cell_data_func(Renderer, @LCLIntfRenderer_ColumnCellDataFunc, Self, nil);

  PGtkTreeView(FCentralWidget)^.append_column(AColumn);

  ItemList := TGtkListStoreStringList.Create(PGtkListStore(PGtkTreeView(FCentralWidget)^.get_model), 1, LCLObject);
  g_object_set_data(PGObject(FCentralWidget),GtkListItemLCLListTag, ItemList);


  AColumn^.set_clickable(True);

  PGtkScrolledWindow(Result)^.add(FCentralWidget);


  PGtkScrolledWindow(Result)^.get_vscrollbar^.set_can_focus(False);
  PGtkScrolledWindow(Result)^.get_hscrollbar^.set_can_focus(False);
  PGtkScrolledWindow(Result)^.set_policy(GTK_POLICY_NEVER, GTK_POLICY_AUTOMATIC);
  FListBoxStyle := ACheckListBox.Style;
  if ACheckListBox.MultiSelect then
    PGtkTreeView(FCentralWidget)^.get_selection^.set_mode(GTK_SELECTION_MULTIPLE)
  else
    PGtkTreeView(FCentralWidget)^.get_selection^.set_mode(GTK_SELECTION_SINGLE);
end;

{ TGtk3ListView }

class function TGtk3ListView.ListViewItemPreSelected({%H-}selection: PGtkTreeSelection; {%H-}model: PGtkTreeModel;
  path: PGtkTreePath; path_is_currently_selected: GBoolean; AData: GPointer): GBoolean; cdecl;
begin
  if path_is_currently_selected then ;
  // DebugLn('Gtk3WS_ListViewItemSelected ,path selected ',dbgs(path_is_currently_selected));
  // this function is called *before* the item is selected
  // The result should be True to allow the Item to change selection
  Result := True;

  if (AData = nil) or TGtk3Widget(AData).InUpdate then
    exit;

  if not Assigned(TGtk3ListView(AData).FPreselectedIndices) then
    TGtk3ListView(AData).FPreselectedIndices := TFPList.Create;

  if TGtk3ListView(AData).FPreselectedIndices.IndexOf({%H-}Pointer(PtrInt(gtk_tree_path_get_indices(path)^))) = -1 then
    TGtk3ListView(AData).FPreselectedIndices.Add({%H-}Pointer(PtrInt(gtk_tree_path_get_indices(path)^)));
end;

class procedure TGtk3ListView.ListViewItemSelected(ASelection: PGtkTreeSelection; AData: GPointer); cdecl;
var
  AList, TmpList: PGList;
  Msg: TLMNotify;
  NM: TNMListView;
  Path: PGtkTreePath;
  Indices: Integer;
  i, j: Integer;
  B: Boolean;
begin
  if (AData = nil) or TGtk3Widget(AData).InUpdate then
    exit;
  if not Assigned(TGtk3ListView(AData).FPreselectedIndices) then
    exit;

  AList := gtk_tree_selection_get_selected_rows(ASelection, nil);
  TGtk3Widget(AData).BeginUpdate; // Prevents entering Gtk3WS_ListViewItemPreSelected

  try
    for i := 0 to TGtk3ListView(AData).FPreselectedIndices.Count - 1 do
    begin
      FillChar(Msg{%H-}, SizeOf(Msg), 0);
      Msg.Msg := CN_NOTIFY;
      FillChar(NM{%H-}, SizeOf(NM), 0);
      NM.hdr.hwndfrom := HWND(TGtk3Widget(AData));
      NM.hdr.code := LVN_ITEMCHANGED;
      NM.iItem := {%H-}PtrInt(TGtk3ListView(AData).FPreselectedIndices.Items[i]);
      NM.iSubItem := 0;
      B := False;

      TmpList := AList;
      while TmpList <> nil do
      begin
        Path := PGtkTreePath(TmpList^.data);
        if Assigned(Path) then
        begin
          Indices := gtk_tree_path_get_indices(Path)^;
          B := Indices = {%H-}PtrInt(TGtk3ListView(AData).FPreselectedIndices.Items[i]);
          if B then
            break;
        end;
        TmpList := TmpList^.next;
      end;

      if not B then
        NM.uOldState := LVIS_SELECTED
      else
        NM.uNewState := LVIS_SELECTED;
      NM.uChanged := LVIF_STATE;
      Msg.NMHdr := @NM.hdr;
      LCLMessageGlue.DeliverMessage(TGtk3Widget(AData).LCLObject, Msg);
    end;
  finally
    FreeAndNil(TGtk3ListView(AData).FPreselectedIndices);
    if AList <> nil then
    begin
      TmpList := AList;
      while TmpList <> nil do
      begin
        Path := PGtkTreePath(TmpList^.data);
        if Assigned(Path) then
          gtk_tree_path_free(Path);
        TmpList := TmpList^.next;
      end;
      g_list_free(AList);
    end;

    TGtk3Widget(AData).EndUpdate;
  end;
end;

class procedure TGtk3ListView.ListViewCursorChanged(ATreeView: PGtkTreeView;
  AData: GPointer); cdecl;
var
  Path: PGtkTreePath;
  Column: PGtkTreeViewColumn;
  Msg: TLMNotify;
  NM: TNMListView;
  AIndex: Integer;
begin
  if (AData = nil) or TGtk3Widget(AData).InUpdate or (TGtk3Widget(AData).LCLObject = nil) then
    exit;

  Path := nil;
  Column := nil;
  ATreeView^.get_cursor(@Path, @Column);
  if Path = nil then
    exit;

  AIndex := gtk_tree_path_get_indices(Path)^;
  gtk_tree_path_free(Path);

  if (AIndex < 0) or (AIndex >= TCustomListView(TGtk3Widget(AData).LCLObject).Items.Count) then
    exit;

  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := CN_NOTIFY;
  FillChar(NM{%H-}, SizeOf(NM), 0);
  NM.hdr.hwndfrom := HWND(TGtk3Widget(AData));
  NM.hdr.code := LVN_ITEMCHANGED;
  NM.iItem := AIndex;
  NM.iSubItem := 0;
  NM.uNewState := LVIS_FOCUSED;
  NM.uChanged := LVIF_STATE;
  Msg.NMHdr := @NM.hdr;
  LCLMessageGlue.DeliverMessage(TGtk3Widget(AData).LCLObject, Msg);
end;

type
  TCustomListViewHack = class(TCustomListView);

procedure TGtk3ListView.setItemWidth(const AImageListWidth: integer);
var
  aImgWidth, aBorders: gint;
  AListView: TCustomListViewHack;
begin
  aImgWidth := AImageListWidth;
  aListView := TCustomListViewHack(LCLObject);
  if not (AListView.ViewStyle in [vsSmallIcon, vsIcon]) then
    exit;
  if not Gtk3IsWidget(getContainerWidget) then
    exit;
  if aImgWidth <= 0 then
  begin
    if AListView.ViewStyle = vsIcon then
      gtk_icon_size_lookup(Ord(GTK_ICON_SIZE_DIALOG), @aImgWidth, @aBorders)
    else
      gtk_icon_size_lookup(Ord(GTK_ICON_SIZE_LARGE_TOOLBAR), @aImgWidth, @aBorders);
  end;
  PGtkIconView(GetContainerWidget)^.set_item_width(aImgWidth);
end;

function TGtk3ListView.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AListView: TCustomListViewHack;
  AScrollStyle: TGtkScrollStyle;
  PtrType: GType;
  TreeModel: PGtkTreeModel;
  iter:TGtkTreeIter;
  pxb:PGdkPixbuf;
  err:gint;
begin
  FImages := nil;
  FPreselectedIndices := nil;
  FWidgetType := FWidgetType + [wtTreeModel, wtListView, wtScrollingWin];
  AListView := TCustomListViewHack(LCLObject);
  Result := LCLGtkScrolledWindowNew;

  PtrType := G_TYPE_POINTER;
  FViewStyle := AListView.ViewStyle;
  if ViewStyle in [vsIcon,vsSmallIcon] then
  begin
    TreeModel := PGtkTreeModel(gtk_list_store_new(3, [
      G_TYPE_POINTER, // ListItem pointer
      G_TYPE_STRING, // text
     gdk_pixbuf_get_type() // pixbuf
     ]));
    FCentralWidget := TGtkIconView.new_with_model(TreeModel);
    PGtkIconView(FCentralWidget)^.set_text_column(1);
    PGtkIconView(FCentralWidget)^.set_pixbuf_column(2);
    PGtkIconView(FCentralWidget)^.selection_mode:=GTK_SELECTION_SINGLE;
  end
  else
  begin
    TreeModel := PGtkTreeModel(gtk_list_store_newv(1, @PtrType));
    FCentralWidget := TGtkTreeView.new_with_model(TreeModel);
  end;

  FIsTreeView := not (ViewStyle in [vsIcon,vsSmallIcon]);

  FCentralWidget^.set_has_window(True);
  FCentralWidget^.show;

  PGtkScrolledWindow(Result)^.add(FCentralWidget);
  //PGtkScrolledWindow(Result)^.set_focus_child(FCentralWidget);

  AScrollStyle := Gtk3TranslateScrollStyle(AListView.ScrollBars);
  // gtk3 scrolled window hates GTK_POLICY_NONE
  PGtkScrolledWindow(Result)^.set_policy(AScrollStyle.Horizontal, AScrollStyle.Vertical);
  PGtkScrolledWindow(Result)^.set_shadow_type(BorderStyleShadowMap[AListView.BorderStyle]);
  PGtkScrolledWindow(Result)^.get_vscrollbar^.set_can_focus(False);
  PGtkScrolledWindow(Result)^.get_hscrollbar^.set_can_focus(False);
  g_object_unref (PGObject(TreeModel));
  PGtkScrolledWindow(Result)^.set_can_focus(False);
  PGtkTreeView(FCentralWidget)^.set_can_focus(True);
  if FIsTreeView then
  begin
    gtk_tree_selection_set_select_function(PGtkTreeView(FCentralWidget)^.get_selection, TGtkTreeSelectionFunc(@ListViewItemPreSelected),
      Self, nil);
    g_signal_connect_data(PGtkTreeView(FCentralWidget)^.get_selection, 'changed', TGCallback(@ListViewItemSelected), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGtkTreeView(FCentralWidget), 'cursor-changed', TGCallback(@ListViewCursorChanged), Self, nil, G_CONNECT_DEFAULT);

    PGtkTreeView(FCentralWidget)^.set_headers_visible(AListView.ShowColumnHeaders and (AListView.ViewStyle = vsReport));
    PGtkTreeView(FCentralWidget)^.resize_children;

  end else
  begin
    g_signal_connect_data (PGtkIconView(FCentralWidget), 'selection-changed',
                        TGCallback(@selection_changed), Self, nil, G_CONNECT_DEFAULT);
  end;
end;

class function TGtk3ListView.selection_changed(AIconView: PGtkIconView;
  aData: gPointer): gboolean; cdecl;
var
  pl, tmp: PGList;
  i, ItemCount, N, Indices: Integer;
  Msg: TLMNotify;
  NM: TNMListView;
  ctl: TGtk3ListView;
  NewSel, OldSel: array of Boolean;
  WasSel, IsSel: Boolean;
begin
  Result := gtk_false;
  ctl := TGtk3ListView(aData);
  if (ctl = nil) or ctl.InUpdate or (ctl.LCLObject = nil) then
    exit;

  ItemCount := TCustomListView(ctl.LCLObject).Items.Count;
  SetLength(NewSel, ItemCount);

  pl := PGtkIconView(AIconView)^.get_selected_items();
  tmp := pl;
  while Assigned(tmp) do
  begin
    Indices := gtk_tree_path_get_indices(PGtkTreePath(tmp^.data))^;
    if (Indices >= 0) and (Indices < ItemCount) then
      NewSel[Indices] := True;
    gtk_tree_path_free(PGtkTreePath(tmp^.data));
    tmp := tmp^.next;
  end;
  if Assigned(pl) then
    g_list_free(pl);

  OldSel := ctl.FIconViewSelOld;
  N := ItemCount;
  if Length(OldSel) > N then
    N := Length(OldSel);

  ctl.FIconViewSelOld := Copy(NewSel, 0, Length(NewSel));

  ctl.BeginUpdate;
  try
    for i := 0 to N - 1 do
    begin
      WasSel := (i < Length(OldSel)) and OldSel[i];
      IsSel := (i < Length(NewSel)) and NewSel[i];
      if WasSel = IsSel then
        continue;
      FillChar(Msg{%H-}, SizeOf(Msg), 0);
      Msg.Msg := CN_NOTIFY;
      FillChar(NM{%H-}, SizeOf(NM), 0);
      NM.hdr.hwndfrom := HWND(ctl);
      NM.hdr.code := LVN_ITEMCHANGED;
      NM.iItem := i;
      NM.iSubItem := 0;
      if IsSel then
        NM.uNewState := LVIS_SELECTED
      else
        NM.uOldState := LVIS_SELECTED;
      NM.uChanged := LVIF_STATE;
      Msg.NMHdr := @NM.hdr;
      ctl.DeliverMessage(Msg);
    end;
  finally
    ctl.EndUpdate;
  end;
end;

function TGtk3ListView.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := False;
end;

destructor TGtk3ListView.Destroy;
begin
  ClearImages;
  FreeAndNil(FImages);
  FreeAndNil(FPreselectedIndices);
  inherited Destroy;
end;

function TGtk3ListView.getHorizontalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_hscrollbar);
end;

function TGtk3ListView.getVerticalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_vscrollbar);
end;

function TGtk3ListView.GetScrolledWindow: PGtkScrolledWindow;
begin
  if IsWidgetOK then
    Result := PGtkScrolledWindow(Widget)
  else
    Result := nil;
end;

procedure TGtk3ListView.ClearImages;
var
  i: Integer;
begin
  if Assigned(FImages) then
  begin
    for i := FImages.Count - 1 downto 0 do
      if FImages[i] <> nil then
        g_object_unref(FImages[i]);
    FImages.Clear;
  end;
end;

procedure TGtk3ListView.SyncImages;
var
  ALV: TCustomListViewHack;
  ImgList: TCustomImageList;
  ImgWidth: Integer;
  i: Integer;
  bmp: TBitmap;
  pxb: PGdkPixbuf;
begin
  if (FImages = nil) or not Assigned(LCLObject) then
    exit;
  ALV := TCustomListViewHack(LCLObject);
  if ALV.ViewStyle = vsIcon then
  begin
    ImgList := ALV.LargeImages;
    ImgWidth := ALV.LargeImagesWidth;
  end else
  begin
    ImgList := ALV.SmallImages;
    ImgWidth := ALV.SmallImagesWidth;
  end;
  if ImgList = nil then
    exit;
  for i := FImages.Count to ImgList.Count - 1 do
  begin
    bmp := TBitmap.Create;
    try
      ImgList.ResolutionForPPI[ImgWidth, ALV.Font.PixelsPerInch, ALV.GetCanvasScaleFactor].Resolution.GetBitmap(i, bmp);
      pxb := TGtk3Image(bmp.Handle).Handle^.copy;
      FImages.Add(pxb);
    finally
      bmp.Free;
    end;
  end;
end;

procedure TGtk3ListView.ColumnDelete(AIndex: Integer);
var
  AColumn: PGtkTreeViewColumn;
begin
  if IsWidgetOK and IsTreeView then
  begin
    AColumn := PGtkTreeView(GetContainerWidget)^.get_column(AIndex);
    if (AColumn<>nil) then
      PGtkTreeView(GetContainerWidget)^.remove_column(AColumn);
  end;
end;

function TGtk3ListView.ColumnGetWidth(AIndex: Integer): Integer;
var
  AColumn: PGtkTreeViewColumn;
begin
  Result := 0;
  if IsWidgetOK and IsTreeView then
  begin
    AColumn := PGtkTreeView(GetContainerWidget)^.get_column(AIndex);
    if (AColumn<>nil) then
      Result := AColumn^.get_width;
  end;
end;

class procedure TGtk3ListView.ListViewGetPixbufDataFuncForColumn(tree_column: PGtkTreeViewColumn;
  {%H-}cell: PGtkCellRenderer; tree_model: PGtkTreeModel; iter: PGtkTreeIter; AData: GPointer); cdecl;
var
  ListItem: TListItem;
  AImages: TFPList;
  // Widgets: PTVWidgets;
  ListColumn: TListColumn;
  ImageIndex: Integer;
  ColumnIndex: Integer;
  APath: PGtkTreePath;
  gv:TGValue;
  pb:PgdkPixbuf;
begin
  fillchar(gv{%H-},sizeof(gv),0);
  gv.init(G_TYPE_OBJECT);
  try
    gv.set_instance(nil);
    PGtkCellRendererPixbuf(cell)^.set_property('pixbuf',@gv);

    gtk_tree_model_get(tree_model, iter, [0, @ListItem, -1]);

    ListColumn := TListColumn(g_object_get_data(tree_column, 'TListColumn'));
    if ListColumn = nil then
      Exit;
    ColumnIndex := ListColumn.Index;
    AImages := TGtk3ListView(AData).Images;
    if AImages = nil then
      Exit;
    ImageIndex := -1;

    if (ListItem = nil) and TCustomListView(TGtk3Widget(AData).LCLObject).OwnerData then
    begin
      APath := gtk_tree_model_get_path(tree_model,iter);
      ListItem := TCustomListView(TGtk3Widget(AData).LCLObject).Items[gtk_tree_path_get_indices(APath)^];
      gtk_tree_path_free(APath);
    end;

    if ListItem = nil then
      Exit;

    if ColumnIndex = 0 then
      ImageIndex := ListItem.ImageIndex
    else
      if ColumnIndex - 1 <= ListItem.SubItems.Count - 1 then
        ImageIndex := ListItem.SubItemImages[ColumnIndex - 1];

    if ImageIndex > AImages.Count - 1 then
      TGtk3ListView(AData).SyncImages;

    if (ImageIndex > -1) and (ImageIndex <= AImages.Count-1) then
      pb := PGdkPixbuf(AImages.Items[ImageIndex])^.copy
    else
      pb := nil;

    gv.set_instance(pb);
    PGtkCellRendererPixbuf(cell)^.set_property('pixbuf',@gv);

    if Assigned(pb) then
      g_object_unref(pb);
  finally
    // GValue holds its own reference on the pixbuf
    g_value_unset(@gv);
  end;
end;

class procedure TGtk3ListView.ListViewColumnClicked(column: PGtkTreeViewColumn; AData: GPointer); cdecl;
var
  AColumn: TListColumn;
  Msg: TLMNotify;
  NM: TNMListView;
begin
  AColumn := TListColumn(g_object_get_data(PGObject(column), 'TListColumn'));

  if (AColumn = nil) or (AData = nil) then
    exit;

  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := CN_NOTIFY;

  FillChar(NM{%H-}, SizeOf(NM), 0);
  NM.hdr.hwndfrom := {%H-}PtrUInt(AData);
  NM.hdr.code := LVN_COLUMNCLICK;
  NM.iItem := -1;
  NM.iSubItem := AColumn.Index;
  Msg.NMHdr := @NM.hdr;
  LCLMessageGlue.DeliverMessage(TGtk3Widget(AData).LCLObject, Msg);
end;

procedure TGtk3ListView.ColumnInsert(AIndex: Integer; AColumn: TListColumn);
var
  AGtkColumn: PGtkTreeViewColumn;
  PixRenderer,
  TextRenderer: PGtkCellRenderer;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := TGtkTreeViewColumn.new;

  PixRenderer := gtk_cell_renderer_pixbuf_new();
  TextRenderer := LCLIntfCellRenderer_New;

  AGtkColumn^.pack_start(PixRenderer, False);
  AGtkColumn^.pack_start(TextRenderer, True);

  AGtkColumn^.set_cell_data_func(PixRenderer, @ListViewGetPixbufDataFuncForColumn, Self, nil);


  AGtkColumn^.set_cell_data_func(PGtkCellRenderer(TextRenderer), TGtkTreeCellDataFunc(@LCLIntfCellRenderer_CellDataFunc), Self, nil);

  //store the TColumn in the column data for callbacks
  g_object_set_data(AGtkColumn, PgChar('TListColumn'), gpointer(AColumn));

  g_object_set_data(AGtkColumn, 'pix_renderer', PixRenderer);
  g_object_set_data(AGtkColumn, 'text_renderer', TextRenderer);

  g_signal_connect_data(AGtkColumn,'clicked', TGCallback(@ListViewColumnClicked), Self, nil, G_CONNECT_DEFAULT);
  PGtkTreeView(GetContainerWidget)^.insert_column(AGtkColumn, AIndex);
  AGtkColumn^.set_clickable(True);

end;

procedure TGtk3ListView.SetAlignment(AIndex: Integer; AColumn: TListColumn;
  AAlignment: TAlignment);
var
  AGtkColumn: PGtkTreeViewColumn;
  AFloat: Double;
  AList: PGList;
  textrenderer: PGtkCellRenderer;
  Value: TGValue;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);
  if AGtkColumn = nil then
    exit;

  case AAlignment of
    taRightJustify: AFloat := 1;
    taCenter: AFloat := 0.5;
    else
      AFloat := 0;
  end;


  AList := PGtkCellLayout(AGtkColumn)^.get_cells;
  // AList := gtk_tree_view_column_get_cell_renderers(AColumn);
  textrenderer := PGtkCellRenderer(g_list_last(AList)^.data);
  g_list_free(AList);

  Value.g_type := G_TYPE_FLOAT;
  Value.set_float(AFloat);
  g_object_set_property(textrenderer, PChar('xalign'), @Value);

  {now we call set alignment because it calls update over visible rows in col}
  AGtkColumn^.set_alignment(AFloat);
end;

procedure TGtk3ListView.SetColumnAutoSize(AIndex: Integer;
  AColumn: TListColumn; AAutoSize: Boolean);
const
  SizingMap: array[Boolean] of TGtkTreeViewColumnSizing = (
    GTK_TREE_VIEW_COLUMN_FIXED {2},
    GTK_TREE_VIEW_COLUMN_AUTOSIZE {1}
  );
var
  AGtkColumn: PGtkTreeViewColumn;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);
  if AGtkColumn <> nil then
  begin
    AGtkColumn^.set_resizable(True);
    AGtkColumn^.set_sizing(SizingMap[AAutoSize]);
  end;
end;

procedure TGtk3ListView.SetColumnCaption(AIndex: Integer; AColumn: TListColumn;
  const ACaption: String);
var
  AGtkColumn: PGtkTreeViewColumn;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);
  if AGtkColumn <> nil then
  begin
    AGtkColumn^.set_title(PgChar(ACaption));
  end;
end;

procedure TGtk3ListView.SetColumnMaxWidth(AIndex: Integer;
  AColumn: TListColumn; AMaxWidth: Integer);
var
  AGtkColumn: PGtkTreeViewColumn;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);
  if AGtkColumn <> nil then
  begin
    if AMaxWidth <= 0 then
      AGtkColumn^.set_max_width(10000)
    else
      AGtkColumn^.set_max_width(AMaxWidth);
  end;
end;

procedure TGtk3ListView.SetColumnMinWidth(AIndex: Integer;
  AColumn: TListColumn; AMinWidth: Integer);
var
  AGtkColumn: PGtkTreeViewColumn;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);
  if AGtkColumn <> nil then
    AGtkColumn^.set_min_width(AMinWidth);
end;

procedure TGtk3ListView.SetColumnWidth(AIndex: Integer; AColumn: TListColumn;
  AWidth: Integer);
var
  AGtkColumn: PGtkTreeViewColumn;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);
  if AGtkColumn <> nil then
  begin
    AGtkColumn^.set_fixed_width(AWidth + Ord(AWidth < 1));
  end;
  //  AGtkColumn^.set_widget();
end;

procedure TGtk3ListView.SetColumnVisible(AIndex: Integer; AColumn: TListColumn;
  AVisible: Boolean);
var
  AGtkColumn: PGtkTreeViewColumn;
begin
  if not IsWidgetOK or not IsTreeView then
    exit;
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);
  if AGtkColumn <> nil then
  begin
    AGtkColumn^.set_visible(AVisible and (TListView(LCLObject).ViewStyle in [vsList, vsReport]));
  end;
end;

procedure TGtk3ListView.ColumnSetSortIndicator(const AIndex: Integer;
  const AColumn: TListColumn; const ASortIndicator: TSortIndicator);
const
  GtkOrder : array [ TSortIndicator] of TGtkSortType = (GTK_SORT_ASCENDING {0}, GTK_SORT_ASCENDING {0}, GTK_SORT_DESCENDING {1});
var
  AGtkColumn: PGtkTreeViewColumn;
begin
  AGtkColumn := PGtkTreeView(getContainerWidget)^.get_column(AIndex);

  if AGtkColumn <> nil then
  begin
    if ASortIndicator = siNone then
      AGtkColumn^.set_sort_indicator(false)
    else
    begin
      AGtkColumn^.set_sort_indicator(true);
      AgtkColumn^.set_sort_order(GtkOrder[ASortIndicator]);
    end;
  end;
end;

procedure TGtk3ListView.ItemDelete(AIndex: Integer);
var
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
begin
  if IsTreeView then
    AModel := PGtkTreeView(getContainerWidget)^.get_model
  else
    AModel := PGtkIconView(getContainerWidget)^.get_model;
  if gtk_tree_model_iter_nth_child(AModel, @Iter, nil, AIndex) then
    gtk_list_store_remove(PGtkListStore(AModel), @Iter);
end;

function TGtk3ListView.ItemDisplayRect(AIndex: Integer; ASubItem: integer;
  ACode: TDisplayCode): TRect;
var
  {%H-}AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
  Column: PGtkTreeViewColumn;
  Path: PGtkTreePath;
  ItemRect: TGdkRectangle;
  cell: PGtkCellRenderer;
  y, x: gint;
begin
  Result := Rect(0, 0, 0, 0);
  if IsTreeView then
    AModel := PGtkTreeView(getContainerWidget)^.get_model
  else
    AModel := PGtkIconView(getContainerWidget)^.get_model;
  Path := gtk_tree_path_new_from_indices(AIndex, [-1]);
  try
    if Self.IsTreeView then
    begin
      Column := gtk_tree_view_get_column(PGtkTreeView(GetContainerWidget), ASubItem);
      gtk_tree_view_get_cell_area(PGtkTreeView(GetContainerWidget), Path, Column, @ItemRect);
    end else
      gtk_icon_view_get_cell_rect(PGtkIconView(getContainerWidget), Path, nil, @ItemRect);
    Result := RectFromGdkRect(ItemRect);
  finally
    gtk_tree_path_free(Path);
  end;
end;

procedure TGtk3ListView.ItemInsert(AIndex: Integer; AItem: TListItem);
var
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
  NewIndex: Integer;
  bmp: TBitmap;
  pxb: PGdkPixbuf;
  w, h: gint;
  ALV: TCustomListViewHack;
  ImgIdx: Integer;
  ImgList: TCustomImageList;
  ImgWidth: Integer;
begin
  if not IsWidgetOK then
    exit;
  if IsTreeView then
    AModel := PGtkTreeView(getContainerWidget)^.get_model
  else
    AModel := PGtkIconView(getContainerWidget)^.get_model;

  if AIndex = -1 then
    NewIndex := AModel^.iter_n_children(nil)
  else
    NewIndex := AIndex;

  if IsTreeView then
    gtk_list_store_insert_with_values(PGtkListStore(AModel), @Iter, NewIndex,
      [0, Pointer(AItem), -1])
  else
  begin
    ALV := TCustomListViewHack(LCLObject);
    ImgIdx := AItem.ImageIndex;
    pxb := nil;
    if Assigned(FImages) and (ImgIdx >= 0) and (ImgIdx < FImages.Count) then
      pxb := PGdkPixbuf(FImages[ImgIdx])
    else
    begin
      if ALV.ViewStyle = vsIcon then
      begin
        ImgList := ALV.LargeImages;
        ImgWidth := ALV.LargeImagesWidth;
      end else
      begin
        ImgList := ALV.SmallImages;
        ImgWidth := ALV.SmallImagesWidth;
      end;
      bmp := TBitmap.Create;
      try
        if Assigned(ImgList) and (ImgIdx >= 0) and (ImgIdx < ImgList.Count) then
          ImgList.ResolutionForPPI[ImgWidth, ALV.Font.PixelsPerInch, ALV.GetCanvasScaleFactor].Resolution.GetBitmap(ImgIdx, bmp)
        else
        begin
          gtk_icon_size_lookup(Ord(GTK_ICON_SIZE_LARGE_TOOLBAR), @w, @h);
          bmp.SetSize(w, h);
        end;
        pxb := TGtk3Image(bmp.Handle).Handle^.copy;
        {$IFDEF DEBUGVERZIJA}
        DebugLn(['ItemInsert fallback: item=',AIndex,' imgidx=',ImgIdx,' w=',bmp.Width,' h=',bmp.Height]);
        {$ENDIF}
      finally
        bmp.Free;
      end;
      gtk_list_store_insert_with_values(PGtkListStore(AModel), @Iter, NewIndex,
        [0, Pointer(AItem),
         1, PChar(AItem.Caption),
         2, pxb, -1]);
      g_object_unref(pxb);
      exit;
    end;
    {$IFDEF DEBUGVERZIJA}
    DebugLn(['ItemInsert FImages: item=',AIndex,' imgidx=',ImgIdx,' w=',pxb^.get_width,' h=',pxb^.get_height]);
    {$ENDIF}
    gtk_list_store_insert_with_values(PGtkListStore(AModel), @Iter, NewIndex,
      [0, Pointer(AItem),
       1, PChar(AItem.Caption),
       2, pxb, -1]);
  end;
end;

function TGtk3ListView.ItemPosition(AIndex: integer): TPoint;
var
  x, y: gint;
begin
  Result := ItemDisplayRect(AIndex, 0, drBounds).TopLeft;
  if IsTreeView then
  begin
    gtk_tree_view_convert_bin_window_to_widget_coords(
      PGtkTreeView(GetContainerWidget),
      Result.x, Result.y, @x, @y);
    Result.x := x;
    Result.y := y;
  end;
end;

procedure TGtk3ListView.UpdateItem(AIndex:integer;AItem: TListItem);
var
  Path: PGtkTreePath;
  ItemRect: TGdkRectangle;
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
  bmp: TBitmap;
  pxb: PGdkPixbuf;
  w, h: gint;
  ALV: TCustomListViewHack;
  ImgIdx: Integer;
  ImgList: TCustomImageList;
  ImgWidth: Integer;
begin
  if IsTreeView then
  begin
    Path := gtk_tree_path_new_from_indices(AIndex, [-1]);
    PGtkTreeView(GetContainerWidget)^.get_cell_area(Path, nil, @ItemRect);
    gtk_tree_path_free(Path);
  end else
  begin
    Path := gtk_tree_path_new_from_indices(AIndex, [-1]);
    AModel := PGtkIconView(GetContainerWidget)^.get_model;
    AModel^.get_iter(@iter, path);
    ALV := TCustomListViewHack(LCLObject);
    ImgIdx := AItem.ImageIndex;
    pxb := nil;
    if Assigned(FImages) and (ImgIdx >= 0) and (ImgIdx < FImages.Count) then
    begin
      pxb := PGdkPixbuf(FImages[ImgIdx]);
      {$IFDEF DEBUGVERZIJA}
      DebugLn(['UpdateItem FImages: item=',AIndex,' imgidx=',ImgIdx,' w=',pxb^.get_width,' h=',pxb^.get_height]);
      {$ENDIF}
      gtk_list_store_set(PGtkListStore(AModel), @Iter,
        [0, Pointer(AItem),
         1, PChar(AItem.Caption),
         2, pxb, -1]);
    end else
    begin
      if ALV.ViewStyle = vsIcon then
      begin
        ImgList := ALV.LargeImages;
        ImgWidth := ALV.LargeImagesWidth;
      end else
      begin
        ImgList := ALV.SmallImages;
        ImgWidth := ALV.SmallImagesWidth;
      end;
      bmp := TBitmap.Create;
      try
        if Assigned(ImgList) and (ImgIdx >= 0) and (ImgIdx < ImgList.Count) then
          ImgList.ResolutionForPPI[ImgWidth, ALV.Font.PixelsPerInch, ALV.GetCanvasScaleFactor].Resolution.GetBitmap(ImgIdx, bmp)
        else
        begin
          gtk_icon_size_lookup(Ord(GTK_ICON_SIZE_LARGE_TOOLBAR), @w, @h);
          bmp.SetSize(w, h);
        end;
        pxb := TGtk3Image(bmp.Handle).Handle^.copy;
        {$IFDEF DEBUGVERZIJA}
        DebugLn(['UpdateItem fallback: item=',AIndex,' imgidx=',ImgIdx,' w=',bmp.Width,' h=',bmp.Height]);
        {$ENDIF}
        gtk_list_store_set(PGtkListStore(AModel), @Iter,
          [0, Pointer(AItem),
           1, PChar(AItem.Caption),
           2, pxb, -1]);
        g_object_unref(pxb);
      finally
        bmp.Free;
      end;
    end;
    gtk_tree_path_free(Path);
  end;
end;

procedure TGtk3ListView.ItemSetText(AIndex, ASubIndex: Integer;
  AItem: TListItem; const AText: String);
var
  Path: PGtkTreePath;
  ItemRect: TGdkRectangle;
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
begin
  if not IsWidgetOK then
    exit;

  FillChar(ItemRect{%H-}, SizeOf(ItemRect), 0);
  if IsTreeView then
  begin
    Path := gtk_tree_path_new_from_indices(AIndex, [-1]);
    if GetContainerWidget^.get_realized then
    begin
      PGtkTreeView(GetContainerWidget)^.get_cell_area(Path, nil, @ItemRect);
      // here may be optimization
    end;
    gtk_tree_path_free(Path);
  end else
  begin
    UpdateItem(AIndex,AItem);
  end;
  if GetContainerWidget^.get_visible and (ItemRect.height <> 0) then // item is visible
    GetContainerWidget^.queue_draw;
end;

procedure TGtk3ListView.ItemSetImage(AIndex, ASubIndex: Integer; AItem: TListItem);
var
  Path: PGtkTreePath;
  ItemRect: TGdkRectangle;
  AModel: PGtkTreeModel;
  Iter: TGtkTreeIter;
begin
  if not IsWidgetOK then
    exit;

  FillChar(ItemRect{%H-}, SizeOf(ItemRect), 0);
  if IsTreeView then
  begin
    Path := gtk_tree_path_new_from_indices(AIndex, [-1]);
    if GetContainerWidget^.get_realized then
    begin
      PGtkTreeView(GetContainerWidget)^.get_cell_area(Path, nil, @ItemRect);
      // here may be optimization
    end;
    gtk_tree_path_free(Path);
  end else
  begin
    UpdateItem(AIndex,AItem);
  end;
  if GetContainerWidget^.get_visible and (ItemRect.height <> 0) then // item is visible
    GetContainerWidget^.queue_draw;
end;

procedure TGtk3ListView.ItemSetState(const AIndex: Integer;
  const AItem: TListItem; const AState: TListItemState; const AIsSet: Boolean);
var
  Path: PGtkTreePath;
  ATreeSelection: PGtkTreeSelection;
begin
  if not IsWidgetOK then
    exit;

  case AState of
    lisCut,
    lisDropTarget:
    begin
      //TODO: do something with the rowcolor ?
    end;

    lisFocused:
    begin
      Path := gtk_tree_path_new_from_string(PgChar(IntToStr(AIndex)));
      if IsTreeView then
      begin
        if AIsSet then
          PGtkTreeView(getContainerWidget)^.set_cursor(Path, nil, False)
        else
          PGtkTreeView(GetContainerWidget)^.set_cursor(Path, nil, False);
      end else
      begin
        PGtkIconView(GetContainerWidget)^.set_cursor(Path, nil, False); // valgrind says leak
      end;
      if Path <> nil then
        gtk_tree_path_free(Path);
    end;

    lisSelected:
    begin
      Path := gtk_tree_path_new_from_string(PgChar(IntToStr(AIndex)));
      if IsTreeView then
      begin
        ATreeSelection := PGtkTreeView(GetContainerWidget)^.get_selection;
        if AIsSet and not ATreeSelection^.path_is_selected(Path) then
        begin
          ATreeSelection^.select_path(Path);
          // BroadcastMsg := True;
        end else
        if not AIsSet and ATreeSelection^.path_is_selected(Path) then
        begin
          ATreeSelection^.unselect_path(Path);
          // BroadcastMsg := True;
        end;
      end else
      begin
        if AIsSet and not PGtkIconView(GetContainerWidget)^.path_is_selected(Path) then
        begin
          PGtkIconView(GetContainerWidget)^.select_path(Path);
          // BroadCastMsg := True;
        end else
        if not AIsSet and PGtkIconView(GetContainerWidget)^.path_is_selected(Path) then
        begin
          PGtkIconView(GetContainerWidget)^.unselect_path(Path);
          // BroadCastMsg := True;
        end;
      end;
      if Path <> nil then
        gtk_tree_path_free(Path);
      // if BroadcastMsg then
      //  BroadCastListSelection(ALV, {%H-}PtrUInt(MainView), AIndex, not AIsSet);
    end;
  end;

end;

function TGtk3ListView.ItemGetState(const AIndex: Integer;
  const AItem: TListItem; const AState: TListItemState; out AIsSet: Boolean
  ): Boolean;
var
  Path: PGtkTreePath;
  Column: PPGtkTreeViewColumn;
  Cell: PPGtkCellRenderer;
  APath: PGtkTreePath;
  AStr: PChar;
  AStrConv: AnsiString;
  CW: PGtkWidget;
  ASel: PGtkTreeSelection;
begin
  Result := False;
  AIsSet := False;
  if not IsWidgetOK then
    exit;
  CW := GetContainerWidget;
  if not Gtk3IsWidget(PGObject(CW)) then
    exit;
  if FIsTreeView then
  begin
    if not Gtk3WidgetIsA(CW, gtk_tree_view_get_type) then
      exit;
  end else
  begin
    if not Gtk3WidgetIsA(CW, gtk_icon_view_get_type) then
      exit;
  end;
  case AState of
    lisCut,
    lisDropTarget:
    begin
      //TODO: do something with the rowcolor ?
    end;
    lisFocused:
    begin
      Path := nil;
      Column := nil;
      Cell := nil;
      if FIsTreeView then
        PGtkTreeView(CW)^.get_cursor(@Path, Column)
      else
        PGtkIconView(CW)^.get_cursor(@Path, Cell);
      if Assigned(Path) then
      begin
        AStr := gtk_tree_path_to_string(Path);
        if AStr <> nil then
        begin
          AStrConv := AStr;
          AIsSet := (StrToIntDef(AStrConv, -1) = AIndex);
          g_free(AStr);
        end;
        gtk_tree_path_free(Path);
        Result := True;
      end;
    end;

    lisSelected:
    begin
      AStrConv := IntToStr(AIndex);
      APath := gtk_tree_path_new_from_string(PChar(AStrConv));
      if APath = nil then
        exit;
      if FIsTreeView then
      begin
        ASel := PGtkTreeView(CW)^.get_selection;
        if ASel <> nil then
          AIsSet := ASel^.path_is_selected(APath);
      end else
        AIsSet := PGtkIconView(CW)^.path_is_selected(APath);
      gtk_tree_path_free(APath);
      Result := True;
    end;
  end;
end;

procedure TGtk3ListView.ScrollToRow(const ARow: integer);
var
  ATreePath: PGtkTreePath;
begin
  ATreePath := gtk_tree_path_new_from_indices(ARow, [-1]);
  if IsTreeView then
    gtk_tree_view_scroll_to_cell(PGtkTreeView(getContainerWidget), ATreePath, nil, False, 0.0, 0.0)
  else
    gtk_icon_view_scroll_to_path(PGtkIconView(getContainerWidget), ATreePath, False, 0.0, 0.0);
  gtk_tree_path_free(ATreePath);
end;

procedure TGtk3ListView.UpdateImageCellsSize;
begin
  // must get renderer via property
  // gtk_tree_view_column_get_cell_renderers
end;

{ TGtk3ComboBox }

function TGtk3ComboBox.GetItemIndex: Integer;
begin
  Result := -1;
  if Assigned(FWidget) and Gtk3IsComboBox(Widget) then
    Result := PGtkComboBox(Widget)^.get_active;
end;

procedure TGtk3ComboBox.SetDroppedDown(AValue: boolean);
begin
  if Assigned(FWidget) and Gtk3IsComboBox(Widget) then
  begin
    if AValue then
      PGtkComboBox(Widget)^.popup
    else
      PGtkComboBox(Widget)^.popdown;
  end;
end;

procedure TGtk3ComboBox.SetItemIndex(AValue: Integer);
begin
  if IsWidgetOK and Gtk3IsComboBox(Widget) then
    PGtkComboBox(Widget)^.set_active(AValue);
end;

function TGtk3ComboBox.GetCellView: PGtkCellView;
var
  AList: PGList;
  i: Integer;
begin
  if FCellView = nil then
  begin
    AList := PGtkComboBox(Widget)^.get_children;
    for i := 0 to g_list_length(AList) -1 do
    begin
      if Gtk3IsCellView(g_list_nth(AList, i)^.data) then
      begin
        FCellView := PGtkCellView(g_list_first(AList)^.data);
        break;
      end;
    end;
    g_list_free(AList);
  end;
  Result := FCellView;
end;

function TGtk3ComboBox.GetPopupWidget: PGtkWidget;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  if PGtkComboBox(Widget)^.priv3^.popup_widget <> nil then
    Result := PGtkComboBox(Widget)^.priv3^.popup_widget
  else
  if PGtkComboBox(Widget)^.priv3^.tree_view <> nil then
    Result := PGtkComboBox(Widget)^.priv3^.tree_view;
end;

function TGtk3ComboBox.GetButtonWidget: PGtkWidget;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  // button is of type GtkToggleButton
  if PGtkComboBox(Widget)^.priv3^.button <> nil then
    Result := PGtkComboBox(Widget)^.priv3^.button;
end;

function TGtk3ComboBox.GetArrowWidget: PGtkWidget;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  // arrow is type is GtkIcon
  if PGtkComboBox(Widget)^.priv3^.arrow <> nil then
    Result := PGtkComboBox(Widget)^.priv3^.arrow;
end;

function TGtk3ComboBox.getSelStart: integer;
var
  AStartPos, AEndPos: gint;
begin
  Result := 0;
  if PGtkComboBox(Widget)^.has_entry then
  begin
    PGtkEditable(PGtkComboBox(Widget)^.get_child)^.get_selection_bounds(@AStartPos, @AEndPos);
    Result := AStartPos;
  end;
end;

function TGtk3ComboBox.getSelLength: integer;
var
  AStartPos, AEndPos: gint;
begin
  Result := 0;
  if PGtkComboBox(Widget)^.has_entry then
  begin
    if PGtkEditable(PGtkComboBox(Widget)^.get_child)^.get_selection_bounds(@AStartPos, @AEndPos) then
      Result := AEndPos - AStartPos;
  end;
end;

function TGtk3ComboBox.getMaxLength: integer;
begin
  Result := 0;
  if PGtkComboBox(Widget)^.has_entry then
    Result := PGtkEntry(PGtkComboBox(Widget)^.get_child)^.get_max_length;
end;

procedure TGtk3ComboBox.SetMaxLength(const AMaxLength: integer);
begin
  if PGtkComboBox(Widget)^.has_entry then
  begin
    PGtkEntry(PGtkComboBox(Widget)^.get_child)^.set_max_length(AMaxLength);
  end;
end;

procedure TGtk3ComboBox.SetTextHint(const AHint: string);
var
  Child: PGtkWidget;
begin
  if PGtkComboBox(Widget)^.has_entry then
  begin
    Child := PGtkComboBox(Widget)^.get_child;
    if Gtk3IsEntry(Child) then
      PGtkEntry(Child)^.set_placeholder_text(PgChar(AHint));
  end;
end;

procedure TGtk3ComboBox.SetSelStart(const ANewStart: integer);
var
  AStartPos, AEndPos: gint;
begin
  if PGtkComboBox(Widget)^.has_entry then
  begin
    //PGtkEditable(PGtkComboBox(Widget)^.get_child)^.get_selection_bounds(@AStartPos, @AEndPos);
    //if AEndPos < ANewStart then
    //  AEndPos := ANewStart;
    AStartPos := ANewStart;
    AEndPos := AStartPos + 1;
    PGtkEditable(PGtkComboBox(Widget)^.get_child)^.select_region(AStartPos, AEndPos);
  end;
end;

procedure TGtk3ComboBox.SetSelLength(const ANewLength: integer);
var
  AStartPos, AEndPos: gint;
begin
  if not PGtkComboBox(Widget)^.has_entry then
    Exit;
  if PGtkEditable(PGtkComboBox(Widget)^.get_child)^.get_selection_bounds(@AStartPos, @AEndPos) then
  begin
    PGtkEditable(PGtkComboBox(Widget)^.get_child)^.select_region(AStartPos, AStartPos + ANewLength);
  end;
end;

function TGtk3ComboBox.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  ACombo: TCustomComboBox;
  ListStore: PGtkListStore;
  ItemList: TGtkListStoreStringList;
  Renderer: PGtkCellRenderer;
  bs: string;
  pos: gint;
begin
  FWidgetType := FWidgetType + [wtTreeModel, wtComboBox];
  ACombo := TCustomComboBox(LCLObject);
  ListStore := gtk_list_store_new (2, [G_TYPE_STRING, G_TYPE_POINTER, nil]);
  // LCLGtkComboBox is introduced because of inability to control width and height
  // of control.
  if ACombo.Style.HasEditBox then
    Result := LCLGtkComboBoxNewWithModelAndEntry(PGtkTreeModel(ListStore))
  else
    Result := LCLGtkComboBoxNewWithModel(PGtkTreeModel(ListStore));

  if ACombo.Style.HasEditBox then
  begin
    ItemList := TGtkListStoreStringList.Create(PGtkListStore(PGtkComboBox(Result)^.get_model), 0, LCLObject);
    g_object_set_data(PGObject(Result), GtkListItemLCLListTag, ItemList);

    // do not allow combo button to get focus, entry should take focus
    if PGtkComboBox(Result)^.priv3^.button <> nil then
      PGtkComboBox(Result)^.priv3^.button^.set_can_focus(False);

    // Set up text column so GTK fills the entry on item selection and installs
    // GtkEntryCompletion. GTK also installs an internal
    // gtk_combo_box_entry_contents_changed handler that calls set_active(true)
    // whenever entry text changes and not active, clearing the entry text.
    // That internal handler is disconnected in InitializeWidget.
    PGtkComboBox(Result)^.set_entry_text_column(0);

    if ACombo.Style.IsOwnerDrawn then
    begin
      gtk_cell_layout_clear(PGtkCellLayout(Result));
      renderer := LCLIntfCellRenderer_New();
      g_object_set_data(PGObject(renderer), 'lclwidget', Self);
      gtk_cell_layout_pack_start(PGtkCellLayout(Result), renderer, True);
      gtk_cell_layout_set_cell_data_func(PGtkCellLayout(Result), renderer,
        @LCLIntfCellRenderer_CellDataFunc, Self, nil);
    end;

    bs := Self.LCLObject.Caption;
    pos := 0;
    {%H-}PGtkEditable(PGtkComboBox(Result)^.get_child)^.insert_text(pgChar(PChar(bs)),length(bs),@pos);

    // set lclwidget data to entry
    g_object_set_data(PGtkComboBox(Result)^.get_child, 'lclwidget', Self);
    // when we scroll with mouse wheel over entry our scrollevent doesn't catch entry
    // but parent control with window (eg. form), so we are settint all events mask to
    // catch all mouse events on gtkentry.
    if IsDesigning then
    begin
      if Assigned(PGtkComboBox(Result)^.priv3^.button) then
      begin
        g_signal_connect_data(PGtkComboBox(Result)^.priv3^.button, 'button-press-event',
          TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
        g_signal_connect_data(PGtkComboBox(Result)^.priv3^.button, 'button-release-event',
          TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
      end;
      if Assigned(PGtkComboBox(Result)^.priv3^.arrow) then
      begin
        g_signal_connect_data(PGtkComboBox(Result)^.priv3^.arrow, 'button-press-event',
          TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
        g_signal_connect_data(PGtkComboBox(Result)^.priv3^.arrow, 'button-release-event',
          TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
      end;

      g_signal_connect_data(PGtkEntry(PGtkComboBox(Result)^.get_child), 'button-press-event', TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
      g_signal_connect_data(PGtkEntry(PGtkComboBox(Result)^.get_child), 'button-release-event', TGCallback(@disableMouseButtonEvent), Self, Nil, G_CONNECT_DEFAULT);
      PGtkEntry(PGtkComboBox(Result)^.get_child)^.set_can_focus(False);
    end else
      PGtkEntry(PGtkComboBox(Result)^.get_child)^.set_events(GDK_DEFAULT_EVENTS_MASK);
    PGtkEntry(PGtkComboBox(Result)^.get_child)^.set_width_chars(1);
  end else
  begin
    // FCentralWidget := PGtkWidget(TGtkComboBox.new_with_model(PGtkTreeModel(ListStore)));
    FCentralWidget := Result;

    ItemList := TGtkListStoreStringList.Create(PGtkListStore(PGtkComboBox(FCentralWidget)^.get_model), 0, LCLObject);
    g_object_set_data(PGObject(FCentralWidget), GtkListItemLCLListTag, ItemList);

    renderer := LCLIntfCellRenderer_New();
    g_object_set_data(PGObject(renderer), 'lclwidget', Self);

    gtk_cell_layout_clear(PGtkCellLayout(FCentralWidget));
    gtk_cell_layout_pack_start(PGtkCellLayout(FCentralWidget), renderer, True);
    if not ACombo.Style.IsOwnerDrawn then
      gtk_cell_layout_set_attributes(PGtkCellLayout(FCentralWidget), renderer, ['text', 0, nil]);
    gtk_cell_layout_set_cell_data_func(PGtkCellLayout(FCentralWidget), renderer,
      @LCLIntfCellRenderer_CellDataFunc, Self, nil);

    if Assigned(PGtkComboBox(Result)^.priv3^.cell_view) then
      g_object_set_data(PGObject(PGtkComboBox(Result)^.priv3^.cell_view), 'lclwidget', Self);
    if Assigned(PGtkComboBox(Result)^.priv3^.button) then
      g_object_set_data(PGObject(PGtkComboBox(Result)^.priv3^.button), 'lclwidget', Self);
    if Assigned(PGtkComboBox(Result)^.priv3^.arrow) then
      g_object_set_data(PGObject(PGtkComboBox(Result)^.priv3^.arrow), 'lclwidget', Self);

    if IsDesigning then
    begin
      if Assigned(PGtkComboBox(Result)^.priv3^.button) then
      begin
        g_signal_connect_data(PGtkComboBox(Result)^.priv3^.button, 'button-press-event',
          TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
        g_signal_connect_data(PGtkComboBox(Result)^.priv3^.button, 'button-release-event',
          TGCallback(@disableMouseButtonEvent), Self, nil, G_CONNECT_DEFAULT);
        g_signal_connect_data(PGtkComboBox(Result)^.priv3^.button, 'motion-notify-event',
          TGCallback(@motionNotifyEvent), Self, nil, G_CONNECT_DEFAULT);
      end;
      if Assigned(PGtkComboBox(Result)^.priv3^.arrow) then
        PGtkComboBox(Result)^.priv3^.arrow^.set_sensitive(gtk_false);
    end;

    FCentralWidget := nil;   //FWidget will be returned from getContainerWidget
    // we need cell renderer, but we need f***g GtkEventBox too
    // maybe an workaround is possible for csDropDownList (use entry with readonly param).
    // if we have GtkEventBox, then ComboBox becomes FCentralWidget.
    // Maybe the best thing would be to organize complete combo around GtkEntry
    // Anyway , I dont see any mouse button event in this case, only when entry_set_above_child is used.
    // FCentralWidget := PGtkComboBox(TGtkComboBox.new_with_model(PGtkTreeModel(ListStore)));
    // PGtkEventBox(Result)^.add(FCentralWidget);
    // ItemList := TGtkListStoreStringList.Create(PGtkListStore(PGtkComboBox(FCentralWidget)^.get_model), 0, LCLObject);
    // g_object_set_data(PGObject(FCentralWidget), GtkListItemLCLListTag, ItemList);
    // PGtkEventBox(Result)^.set_visible_window(True);
  end;
  g_object_unref(ListStore);
  PGtkComboBox(Result)^.set_id_column(0);
  PGtkComboBox(Result)^.set_button_sensitivity(GTK_SENSITIVITY_ON);
  if IsDesigning then
  begin
    disableComboInternalButtonHandlers(PGtkComboBox(Result));
    Result^.add_events(LongInt(1) shl Ord(GDK_SCROLL_MASK));
    g_signal_connect_data(Result, 'scroll-event',
      TGCallback(@disableScrollEvent), Self, nil, G_CONNECT_DEFAULT);
  end;
  Result^.show;
end;

procedure TGtk3ComboBox.DestroyWidget;
begin
  // the child (the entry of an editable combobox) carries a back reference
  // to Self too, see CreateWidget
  if Gtk3IsComboBox(FWidget) then
    Gtk3ClearLCLWidgetData(PGtkComboBox(FWidget)^.get_child);
  inherited DestroyWidget;
end;

function TGtk3ComboBox.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := AKey in [VK_UP, VK_DOWN];
end;

function TGtk3ComboBox.getText: String;
begin
  Result := '';
  if Gtk3IsComboBox(Widget) then
  begin
    with PGtkComboBox(Widget)^ do
    begin
      if has_entry then
      begin
        Result := StrPas(PGtkEntry(get_child)^.Text);
      end else begin
        Result := active_id;
      end;
    end;
  end;
end;

procedure TGtk3ComboBox.setText(const AValue: String);
begin
  if Gtk3IsComboBox(Widget) then
  begin
    with PGtkComboBox(Widget)^ do
    begin
      if has_entry then begin
        BeginUpdate;
        try
          {%H-}PGtkEntry(get_child)^.Text := Pgchar(AValue);
        finally
          EndUpdate;
        end;
      end else begin
        //active_id := Pgchar(AValue); TODO: Wait until property becomes writeble
      end;
    end;
  end;
end;

procedure TGtk3ComboBox.DumpPrivateStructValues(const ADbgEvent: String);
var
  AComboWidget: PGtkComboBox;
  APrivate: PGtkComboBoxPrivate;
begin
  exit;
  AComboWidget := PGtkComboBox(Widget);
  APrivate := PGtkComboBoxPrivate(AComboWidget^.priv3);
  DebugLn('** COMBO DUMP OF PGtkComboBoxPrivate struct EVENT=',ADbgEvent);
  DebugLn('BUTTON=',dbgHex({%H-}PtrUInt(APrivate^.button)),' ARROW=',dbgHex({%H-}PtrUInt(APrivate^.arrow)),
    ' SCROLLEDWINDOW=',dbgHex({%H-}PtrUInt(APrivate^.scrolled_window)),
    ' CELLVIEW=',dbgHex({%H-}PtrUInt(APrivate^.cell_view)),
    ' CELLAREA=',dbgHex({%H-}PtrUInt(APrivate^.area)));
  DebugLn(' PrivatePopupW ',dbgHex({%H-}PtrUInt(APrivate^.popup_widget)),
  ' PrivatePopupWin ',dbgHex({%H-}PtrUInt(APrivate^.popup_window)),' TreeView ',dbgHex({%H-}PtrUInt(APrivate^.tree_view)));
  if Gtk3IsWidget(APrivate^.popup_widget) then
  begin
    DebugLn('POPUPWIDGET VISIBLE ',dbgs(APrivate^.popup_widget^.get_visible),
      ' PopupInProgress=',dbgs(APrivate^.popup_in_progress),' POPUPSHOWN=',
      dbgs(APrivate^.popup_shown),' POPUPIDLE_ID=',dbgs(APrivate^.popup_idle_id));
    if Gtk3IsMenu(APrivate^.popup_widget) then
      DebugLn('POPUPWIDGET IS MENU ')
    else
    if Gtk3IsMenuItem(APrivate^.popup_widget) then
      DebugLn('POPUPWIDGET IS MENUITEM ');
  end;
end;

function TGtk3ComboBox.CanFocus: Boolean;
begin
  Result := False;
  if IsWidgetOK then
  begin
    if PGtkComboBox(FWidget)^.has_entry then
      Result := PGtkComboBox(FWidget)^.get_child^.can_focus
    else
    if GetButtonWidget <> nil then
      Result := GetButtonWidget^.can_focus;
  end;
end;

procedure TGtk3ComboBox.SetBounds(ALeft, ATop, AWidth, AHeight: integer);
var
  ARect: TGdkRectangle;
  CurW, CurH: gint;
  SizeMsg: TLMSize;
begin
  if (Widget=nil) then
    exit;

  LCLWidth := AWidth;
  LCLHeight := AHeight;
  ARect.x := ALeft;
  ARect.y := ATop;
  ARect.width := AWidth;
  ARect.height := AHeight;

  BeginUpdate;
  try
    if not Widget^.get_realized and Gtk3IsGtkWindow(Widget^.get_toplevel) then
      Widget^.realize;
    if Widget^.get_visible then
      Widget^.size_allocate(@ARect);
    Widget^.get_size_request(@CurW, @CurH);
    if (CurW <> AWidth) or (CurH <> AHeight) then
      Widget^.set_size_request(AWidth, AHeight);
    Move(ALeft, ATop);
    Widget^.queue_resize;
    if Assigned(LCLObject) and (csDesigning in LCLObject.ComponentState) and
       Widget^.get_realized then
    begin
      Widget^.get_preferred_width(@CurW, @CurH);
      if LCLWidth < CurW then
      begin
        LCLWidth := CurW;
        FillChar(SizeMsg{%H-}, SizeOf(SizeMsg), 0);
        SizeMsg.Msg := LM_SIZE;
        SizeMsg.SizeType := SIZE_RESTORED;
        SizeMsg.Width := LCLWidth;
        SizeMsg.Height := LCLHeight;
        DeliverMessage(TLMessage(SizeMsg));
      end;
      Widget^.get_preferred_height(@CurW, @CurH);
      if LCLHeight < CurW then
      begin
        LCLHeight := CurW;
        FillChar(SizeMsg{%H-}, SizeOf(SizeMsg), 0);
        SizeMsg.Msg := LM_SIZE;
        SizeMsg.SizeType := SIZE_RESTORED;
        SizeMsg.Width := LCLWidth;
        SizeMsg.Height := LCLHeight;
        DeliverMessage(TLMessage(SizeMsg));
      end;
    end;
  finally
    EndUpdate;
  end;
end;

procedure TGtk3ComboBox.SetFocus;
var
  AChild: PGtkWidget;
  TopLevel: PGtkWidget;
  AWalk: PGtkWidget;
  FocusMsg: TLMessage;
begin
  {$IFDEF GTK3DEBUGFOCUS}
  DebugLn('TGtk3ComboBox.SetFocus LCLObject ',dbgsName(LCLObject),' WidgetOK ',dbgs(IsWidgetOK),
  ' FWidget <> GetContainerWidget ',dbgs(FWidget <> GetContainerWidget));
  {$ENDIF}
  if not Assigned(LCLObject) then
  begin
    inherited SetFocus;
    Exit;
  end;
  if not IsWidgetOK then
  begin
    inherited SetFocus;
    Exit;
  end;
  if PGtkComboBox(FWidget)^.has_entry then
  begin
    // Entry combo: focus must go to the GtkEntry child.
    // GtkComboBox itself has can_focus=False; grab_focus on it is a no-op.
    AChild := PGtkComboBox(FWidget)^.get_child;
    if AChild^.get_mapped then
    begin
      AChild^.grab_focus;
      // grab_focus emits focus-in-event SIGNAL directly on the entry — not
      // through the GDK event loop — so WidgetEvent never fires and LM_SETFOCUS
      // is never delivered automatically. Deliver it explicitly so that
      // TWinControl.WndProc -> Form.SetFocusedControl is called, giving the
      // combo the LCL focus ring and updating ActiveControl.
      FillChar(FocusMsg{%H-}, SizeOf(FocusMsg), #0);
      FocusMsg.Msg := LM_SETFOCUS;
      DeliverMessage(FocusMsg);
    end else
    begin
      // Entry not mapped yet. Use gtk_window_set_focus as
      // pending focus so GTK delivers focus-in to the entry when the window
      // gains its first focus-in event.
      // EXCEPTION: during a notebook tab-switch the "lcl-tab-switch-active"
      // flag is set on an ancestor notebook. In that case skip - the
      // Gtk3FocusAfterTabSwitch idle will call grab_focus after the page shows.
      // Pre-setting priv->focus_widget here would cause that idle's grab_focus
      // to hit GTK's old = new no-op guard and the entry would never get focus-in.
      AWalk := FWidget^.get_parent;
      while AWalk <> nil do
      begin
        if g_object_get_data(AWalk, 'lcl-tab-switch-active') <> nil then
          Exit;  // tab-switch: idle handles it
        AWalk := AWalk^.get_parent;
      end;
      TopLevel := FWidget^.get_toplevel;
      if Gtk3IsGtkWindow(TopLevel) then
        PGtkWindow(TopLevel)^.set_focus(AChild);
    end;
  end
  else
  begin
    // Non-entry combo: grab_focus forwards internally to the button (can_focus=True
    // by default). The button's 'event' signal cannot be connected (invalid for
    // GtkCssGadget type), so WidgetEvent never fires for button focus-in and
    // LM_SETFOCUS is never delivered automatically. Deliver it explicitly.
    FWidget^.grab_focus;
    FillChar(FocusMsg{%H-}, SizeOf(FocusMsg), #0);
    FocusMsg.Msg := LM_SETFOCUS;
    DeliverMessage(FocusMsg);
  end;
end;

class procedure TGtk3ComboBox.ComboBoxChanged(ACombo: PGtkComboBox; AData: gpointer); cdecl;
var
  Msg: TLMessage;
  GtkIndex: Integer;
begin
  if AData <> nil then
  begin
    if TGtk3Widget(AData).InUpdate then
      Exit;
    GtkIndex := PGtkComboBox(ACombo)^.get_active;
    if not PGtkComboBox(ACombo)^.has_entry then
    begin
      FillChar(Msg{%H-}, SizeOf(Msg), #0);
      Msg.Msg := LM_CHANGED;
      TGtk3Widget(AData).DeliverMessage(Msg);
      FillChar(Msg{%H-}, SizeOf(Msg), #0);
      Msg.Msg := LM_SELCHANGE;
      TGtk3Widget(AData).DeliverMessage(Msg);
    end else
    if GtkIndex >= 0 then
    begin
      FillChar(Msg{%H-}, SizeOf(Msg), #0);
      Msg.Msg := LM_SELCHANGE;
      TGtk3Widget(AData).DeliverMessage(Msg);
    end;
  end;
end;

class procedure TGtk3ComboBox.EntryChanged(AEntry: PGtkEntry; AData: gpointer); cdecl;
var
  Msg: TLMessage;
begin
  if AData = nil then
    exit;
  if TGtk3Widget(AData).InUpdate then
    exit;
  FillChar(Msg{%H-}, SizeOf(Msg), #0);
  Msg.Msg := LM_CHANGED;
  TGtk3Widget(AData).DeliverMessage(Msg);
end;


class function TGtk3ComboBox.EntryFocusIn(AEntry: PGtkWidget;
  Event: PGdkEventFocus; AData: gpointer): gboolean; cdecl;
begin
  Result := False;
  if AData = nil then
    Exit;
  TGtk3Widget(AData).GtkEventFocus(AEntry, PGdkEvent(Event));
end;

function GtkPopupCloseUp(AData: Pointer): gboolean; cdecl;
var
  FocusMsg: TLMessage;
begin
  LCLSendCloseUpMsg(TGtk3Widget(AData).LCLObject);
  if not PGtkComboBox(TGtk3Widget(AData).Widget)^.has_entry then
  begin
    TGtk3Widget(AData).Widget^.grab_focus;
    FillChar(FocusMsg{%H-}, SizeOf(FocusMsg), #0);
    FocusMsg.Msg := LM_SETFOCUS;
    TGtk3Widget(AData).DeliverMessage(FocusMsg);
  end;
  Result := False;// stop the timer
end;

class procedure TGtk3ComboBox.ModelChangedSignal(AData: GPointer); cdecl;
begin
  TGtk3ComboBox(AData).FDropDownModelChanged := True;
end;

class procedure TGtk3ComboBox.NotifySignal(AObject: PGObject; pspec: PGParamSpec; AData: GPointer); cdecl;
var
  AValue: TGValue;
  ComboBox: TCustomComboBox;
  APopup: PGtkWidget;
  AHintHidden: Boolean;
  i: Integer;
begin
  if pspec^.name = 'popup-shown' then
  begin
    ComboBox := TCustomComboBox(TGtk3Widget(AData).LCLObject);
    AValue.g_type := G_TYPE_BOOLEAN;
    g_object_get_property(AObject, pspec^.name, @AValue); // get property value
    if AValue.data[0].v_int = 0 then // if 0 = False then it is close up
    begin
      if Gtk3WidgetSet.ComboPopupWidget = PGtkWidget(AObject) then
        Gtk3WidgetSet.ComboPopupWidget := nil;
      if TGtk3ComboBox(AData).FDropDownRePopup then
        TGtk3ComboBox(AData).FDropDownRePopup := False
      else
        g_idle_add(@GtkPopupCloseUp, AData);
    end
    else // in other case it is drop down
    begin
      Gtk3WidgetSet.ComboPopupWidget := PGtkWidget(AObject);
      if TGtk3ComboBox(AData).FDropDownRePopup then
      begin
        TGtk3ComboBox(AData).FDropDownRePopup := False;
        Exit;
      end;
      TGtk3ComboBox(AData).FDropDownModelChanged := False;
      ComboBox.IntfGetItems;
      LCLSendDropDownMsg(ComboBox);
      // On Wayland a visible hint is an xdg_popup, and GDK refuses to map the
      // drop-down list while it is mapped ("Tried to map a popup with a non-top
      // most parent"). Hide the hint and ask GTK to pop up the list again. (#42815)
      AHintHidden := False;
      if Gtk3WidgetSet.IsWayland and Assigned(Screen) then
        for i := Screen.CustomFormCount - 1 downto 0 do
          if Screen.CustomForms[i].Visible and (Screen.CustomForms[i] is THintWindow) then
          begin
            AHintHidden := True;
            Break;
          end;
      if AHintHidden and Assigned(Application) then
        Application.CancelHint;
      if TGtk3ComboBox(AData).FDropDownModelChanged or AHintHidden then
      begin
        APopup := PGtkComboBoxPrivate(PGtkComboBox(AObject)^.priv3)^.popup_widget;
        if Gtk3IsMenu(PGObject(APopup)) then
        begin
          TGtk3ComboBox(AData).FDropDownRePopup := True;
          PGtkComboBox(AObject)^.popdown;
          PGtkComboBox(AObject)^.popup;
        end;
      end;
    end;
  end;
end;

procedure Gtk3ComboMenuRealized({%H-}AWidget: PGtkWidget; AData: gPointer); cdecl;
begin
  DebugLn('Gtk3ComboMenuRealized *****',dbgsName(TGtk3ComboBox(AData).LCLObject));
end;

procedure TGtk3ComboBox.InitializeWidget;
begin
  inherited InitializeWidget;

  if IsDesigning then
    exit;
  // appears-as-list make it appear as list ... no way, its read only property.
  //OnChange
  g_signal_connect_data(GetContainerWidget, 'changed', TGCallback(@ComboBoxChanged), Self, nil, G_CONNECT_DEFAULT);
  //OnCloseUp
  g_signal_connect_data(GetContainerWidget, 'notify', TGCallback(@NotifySignal), Self, nil, G_CONNECT_DEFAULT);

  if Gtk3IsComboBox(GetContainerWidget) then
  begin
    g_signal_connect_data(PGObject(PGtkComboBox(GetContainerWidget)^.get_model), 'row-inserted',
      TGCallback(@ModelChangedSignal), Self, nil, [G_CONNECT_SWAPPED]);
    g_signal_connect_data(PGObject(PGtkComboBox(GetContainerWidget)^.get_model), 'row-deleted',
      TGCallback(@ModelChangedSignal), Self, nil, [G_CONNECT_SWAPPED]);
    g_signal_connect_data(PGObject(PGtkComboBox(GetContainerWidget)^.get_model), 'row-changed',
      TGCallback(@ModelChangedSignal), Self, nil, [G_CONNECT_SWAPPED]);
  end;

  //TODO: if we have an entry then use CreateFrom() to create TGtk3Entry
  if Gtk3IsEntry(PGtkComboBox(FWidget)^.get_child) then
  begin
    g_object_set_data(PGtkComboBox(FWidget)^.get_child, 'lclwidget', Self);
    g_signal_connect_data(PGtkComboBox(FWidget)^.get_child, 'event', TGCallback(@WidgetEvent), Self, nil, G_CONNECT_DEFAULT);
    // Catch focus-in-event SIGNAL emitted directly by gtk_widget_map/send_focus_change
    // - not through GDK event loop, so WidgetEvent never fires for this case.
    g_signal_connect_data(PGtkComboBox(FWidget)^.get_child, 'focus-in-event', TGCallback(@EntryFocusIn), Self, nil, G_CONNECT_DEFAULT);
    // Forward entry text changes as LM_CHANGED.
    g_signal_connect_data(PGtkComboBox(FWidget)^.get_child, 'changed', TGCallback(@EntryChanged), Self, nil, G_CONNECT_DEFAULT);
    // Disconnect GTK's internal gtk_combo_box_entry_contents_changed, which was
    // installed by set_entry_text_column (in CreateWidget) with the combo widget
    // as data. That handler calls set_active(true) whenever entry text changes and
    // not active, which clears the entry text via gtk_entry_set_text().
    g_signal_handlers_disconnect_matched(PGObject(PGtkComboBox(FWidget)^.get_child),
      [G_SIGNAL_MATCH_DATA], 0, 0, nil, nil, FWidget);

    Gtk3ClampEntryPadding(PGtkComboBox(FWidget)^.get_child);
  end;
  if GetCellView <> nil then
  begin
    gtk_widget_set_events(FCellView, GDK_DEFAULT_EVENTS_MASK);
    g_object_set_data(FCellView, 'lclwidget', Self);
    g_signal_connect_data(FCellView, 'event', TGCallback(@WidgetEvent), Self, nil, G_CONNECT_DEFAULT);
  end;
  // set to all combo widgets lclwidget data, so we will easy find TGtk3ComboBox in events.
  if PGtkComboBox(GetContainerWidget)^.priv3^.button <> nil then
  begin
    g_object_set_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.button), 'lclwidget', Self);
    // invalid signal for type GtkCssCustomGadget
    // g_signal_connect_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.button), 'event', TGCallback(@WidgetEvent), Self, nil, G_CONNECT_DEFAULT);
  end;
  if PGtkComboBox(GetContainerWidget)^.priv3^.popup_widget <> nil then
  begin
    g_object_set_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.popup_widget), 'lclwidget', Self);
    // invalid signal for type GtkCssCustomGadget
    // g_signal_connect_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.popup_widget), 'event', TGCallback(@WidgetEvent), Self, nil, G_CONNECT_DEFAULT);

    //Stop gtk asserts. We must use signals on popup widget or event.
    //PGtkComboBox(GetContainerWidget)^.priv3^.popup_widget^.set_has_window(True);
    //PGtkComboBox(GetContainerWidget)^.priv3^.popup_widget^.set_can_focus(True);
    // g_signal_connect_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.popup_widget), 'map', TGCallback(@Gtk3ComboMenuRealized), Self, nil, 0);
  end;
  if PGtkComboBox(GetContainerWidget)^.priv3^.area <> nil then
    g_object_set_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.area), 'lclwidget', Self);
  // if combo doesnt use menu
  if PGtkComboBox(GetContainerWidget)^.priv3^.tree_view <> nil then
    g_object_set_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.tree_view), 'lclwidget', Self);
  // real popup menu
  if PGtkComboBox(GetContainerWidget)^.priv3^.box <> nil then
    g_object_set_data(PGObject(PGtkComboBox(GetContainerWidget)^.priv3^.box), 'lclwidget', Self);

end;

function TGtk3ComboBox.GetDroppedDown: boolean;
var
  AValue: TGValue;
begin
  Result := False;
  if Assigned(FWidget) and Gtk3IsComboBox(Widget) then
  begin
    AValue.g_type := G_TYPE_BOOLEAN;
    g_object_get_property(PGObject(Widget), 'popup-shown', @AValue);
    Result := AValue.data[0].v_int <> 0;
  end;
end;

class procedure TGtk3ComboBox.ComboSizeAllocate(AWidget:PGtkWidget; AGdkRect: PGdkRectangle;
  Data:gpointer); cdecl;
var
  Msg: TLMSize;
  NewSize: TSize;
  ACtl: TGtk3ComboBox;
  AState: TGdkWindowState;
  Alloc: TGtkAllocation;
begin
  if AWidget=nil then ;

  ACtl := TGtk3ComboBox(Data);

  if not AWidget^.get_mapped then Exit;

  {$IF DEFINED(GTK3DEBUGCOMBOBOX) OR DEFINED(GTK3DEBUGSIZE)}
  with AGdkRect^ do
    DebugLn('**** ComboSizeAllocate **** ....',dbgsName(ACtl.LCLObject),
      ' ',Format('GTK x %d y %d w %d h %d',[x, y, width, height]),
      Format(' LCL W=%d H=%d LLW %d LLH %d',[ACtl.LCLObject.Width, ACtl.LCLObject.Height, ACtl.LCLWidth, ACtl.LCLHeight]));
  {$ENDIF}

  {$IFDEF GTK3DEBUGRESIZE}
  if Assigned(ACtl.LCLObject) then
    writeln(Format('ComboSizeAllocate %s gdk w=%d h=%d LCL w=%d h=%d InUpd=%s',
      [dbgsName(ACtl.LCLObject), AGdkRect^.width, AGdkRect^.height,
       ACtl.LCLObject.Width, ACtl.LCLObject.Height, BoolToStr(ACtl.InUpdate, True)]));
  {$ENDIF}


  with Alloc do
  begin
    x := AGdkRect^.x;
    y := AGdkRect^.y;
    Width := AGdkRect^.width;
    Height := AGdkRect^.height;
  end;

  //gtk3 combobox is pretty ugly with it's layout
  gtk_widget_set_clip(AWidget, @Alloc);

  if not Assigned(ACtl.LCLObject) then exit;

  // return size w/o frame
  NewSize.cx := AGdkRect^.width;
  NewSize.cy := AGdkRect^.height;


  if not (csDesigning in ACtl.LCLObject.ComponentState) then
  begin
    if ACtl.InUpdate then
      exit;
  end;

  {$IFDEF GTK3USEDEFERREDRESIZING}
  if ((NewSize.cx <> ACtl.LCLObject.Width) or
     (Abs(NewSize.cy - ACtl.LCLObject.Height) > 1) or
     ACtl.LCLObject.ClientRectNeedsInterfaceUpdate) then
    Gtk3SaveClientSizeNotification(ACtl.LCLObject);
  if (Word(NewSize.cx) <> Word(ACtl.LCLObject.Width)) or
     (Word(NewSize.cy) <> Word(ACtl.LCLObject.Height)) then
  begin
    Gtk3StorePendingOuterSize(ACtl.LCLObject, NewSize.cx, NewSize.cy);
    Gtk3SaveSizeNotification(ACtl.LCLObject);
  end;
  {$ELSE}
  if ((NewSize.cx <> ACtl.LCLObject.Width) or
     {Ignore a 1px height difference: GtkComboBox CSS minimum height often
      causes a persistent +-1px mismatch vs the LCL anchor computed height,
      producing an infinite DoAdjustClientRectChange oscillation on resize.
      The LM_SIZE path below still keeps LCL informed of the actual size.}
     (Abs(NewSize.cy - ACtl.LCLObject.Height) > 1) or
     ACtl.LCLObject.ClientRectNeedsInterfaceUpdate) then
  begin
    {$IFDEF GTK3DEBUGRESIZE}
    writeln('===> ComboSizeAllocate is calling  TGtk3Widget(Data).LCLObject.DoAdjustClientRectChange !!!! Visible=',ACtl.Visible);
    {$ENDIF}
    ACtl.LCLObject.DoAdjustClientRectChange;
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SIZE;
  Msg.SizeType := SIZE_RESTORED;

  Msg.SizeType := Msg.SizeType or Size_SourceIsInterface;

  Msg.Width := Word(NewSize.cx);
  Msg.Height := Word(NewSize.cy);

  if (Msg.Width = Word(ACtl.LCLObject.Width)) and
     (Msg.Height = Word(ACtl.LCLObject.Height)) then
    exit;

  ACtl.DeliverMessage(Msg);
  {$ENDIF GTK3USEDEFERREDRESIZING}
end;

procedure TGtk3ComboBox.ConnectSizeAllocateSignal(ToWidget:PGtkWidget);
begin
  g_signal_connect_data(ToWidget,'size-allocate',TGCallback(@ComboSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
end;

{ TGtk3Button }

function TGtk3Button.getLayout: Integer;
begin
  Result := FLayout;
  // PGtkButton(FWidget)^.get_image_position;
end;

function TGtk3Button.getMargin: Integer;
begin
  Result := FMargin;
end;

procedure TGtk3Button.SetLayout(AValue: Integer);
begin
  FLayout := AValue;
  if IsWidgetOk then
  begin
    PGtkButton(FWidget)^.set_image_position(TGtkPositionType(AValue));
    // set margin and spacing when layout is changed
    SetMargin(FMargin);
    ApplyChildAlignment;
  end;
end;

procedure TGtk3Button.SetMargin(AValue: Integer);
begin
  FMargin := AValue;
  if not IsWidgetOK then
    exit;
  if FMargin = -1 then
    PGtkButton(FWidget)^.set_alignment(0.5, 0.5)
  else
  begin
    case FLayout of
      0 {GTK_POS_LEFT}: PGtkButton(FWidget)^.set_alignment(0, 0.5);
      1 {GTK_POS_RIGHT}: PGtkButton(FWidget)^.set_alignment(1.0, 0.5);
      2 {GTK_POS_TOP}: PGtkButton(FWidget)^.set_alignment(0.5, 0);
      3 {GTK_POS_BOTTOM}: PGtkButton(FWidget)^.set_alignment(0.5, 1);
    end;
  end;
end;

procedure TGtk3Button.SetSpacing(AValue: Integer);
var
  Img: PGtkWidget;
  Pos: TGtkPositionType;
  MarginTop, MarginBottom, MarginLeft, MarginRight: Integer;
begin
  // Normalize spacing
  if AValue < 0 then
    AValue := 0;

  FSpacing := AValue;

  // Get the image widget
  Img := PGtkButton(FWidget)^.get_image;
  if Img = nil then
    Exit;

  // Get current image position
  Pos := PGtkButton(FWidget)^.get_image_position;

  // Reset all margins first
  MarginTop := 0;
  MarginBottom := 0;
  MarginLeft := 0;
  MarginRight := 0;

  // Apply spacing depending on position
  case Pos of
    GTK_POS_LEFT:
      MarginRight := AValue;

    GTK_POS_RIGHT:
      MarginLeft := AValue;

    GTK_POS_TOP:
      MarginBottom := AValue;

    GTK_POS_BOTTOM:
      MarginTop := AValue;
  end;

  // Apply margins
  PGtkWidget(Img)^.set_margin_top(MarginTop);
  PGtkWidget(Img)^.set_margin_bottom(MarginBottom);
  PGtkWidget(Img)^.set_margin_left(MarginLeft);
  PGtkWidget(Img)^.set_margin_right(MarginRight);
end;

procedure TGtk3Button.SetImage(AImage: TBitmap);
begin
  if Assigned(fImage) then
    fImage.free;
  fImage:=AImage;
end;

function TGtk3Button.getText: String;
begin
  if IsWidgetOK then
    Result := {%H-}ReplaceUnderscoresWithAmpersands(PGtkButton(FWidget)^.get_label())
  else
    Result := '';
end;

procedure TGtk3Button.ApplyChildAlignment;

  procedure ApplyRecursive(AWidget: PGtkWidget);
  var
    AChildList: PGList;
    AItem: PGList;
  begin
    if not Gtk3IsWidget(AWidget) then
      Exit;

    if Gtk3WidgetIsA(AWidget, gtk_label_get_type) then
    begin
      PGtkLabel(AWidget)^.set_justify(GetDefaultTextJustification);
      AWidget^.set_valign(GTK_ALIGN_CENTER);
    end else
    if Gtk3WidgetIsA(AWidget, gtk_image_get_type) then
      AWidget^.set_valign(GTK_ALIGN_CENTER);

    if Gtk3WidgetIsA(AWidget, gtk_container_get_type) then
    begin
      AChildList := PGtkContainer(AWidget)^.get_children;
      AItem := AChildList;
      while AItem <> nil do
      begin
        ApplyRecursive(PGtkWidget(AItem^.data));
        AItem := AItem^.next;
      end;
      g_list_free(AChildList);
    end;
  end;

begin
  if not IsWidgetOk then
    Exit;
  ApplyRecursive(FWidget);
end;

procedure TGtk3Button.setText(const AValue: String);
begin
  if IsWidgetOk then
  begin
    {%H-}PGtkButton(FWidget)^.set_label(PgChar({%H-}ReplaceAmpersandsWithUnderscores(AValue)));
    ApplyChildAlignment;
    if LCLObject.AutoSize then
    begin
      LCLWidth := 0;
      LCLHeight := 0;
      FWidget^.queue_resize;
    end;
  end;
end;

function TGtk3Button.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  btn:PGtkButton absolute Result;
begin
  Result := LCLGtkButtonNew;

  btn^.set_use_underline(true);

  if not IsDesigning then
    LCLObject.ControlStyle:=LCLObject.ControlStyle+[csClickEvents];

  FMargin := -1;
  FLayout := ord(GTK_POS_LEFT);
  FSpacing := 2; // default gtk3 spacing is 2
end;

destructor TGtk3Button.Destroy;
begin
  SetImage(nil);
  inherited Destroy;
end;

class function TGtk3Button.ButtonMouseEvent(aWidget: PGtkWidget; aEvent: PGdkEvent; aData: gpointer): gboolean; cdecl;
begin
  Result := TGtk3Widget(aData).GtkEventMouse(aWidget, aEvent);
end;

function TGtk3Button.GetDefaultTextJustification: TGtkJustification;
begin
  Result := GTK_JUSTIFY_CENTER;
end;

function ButtonMotionNotifyEvent(widget: PGtkWidget; event: PGdkEvent; user_data: gpointer): gboolean; cdecl;
begin
  TGtk3Widget(user_data).GtkEventMouseMove(widget, event);
  Result := True;
end;

procedure TGtk3Button.InitializeWidget;
begin
  inherited InitializeWidget;
  if not IsDesigning then
  begin
    g_signal_connect_data(GetContainerWidget, 'button-press-event', TGCallback(@ButtonMouseEvent), Self, Nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(GetContainerWidget, 'button-release-event', TGCallback(@ButtonMouseEvent), Self, Nil, G_CONNECT_DEFAULT);
  end;
end;

function TGtk3Button.IsWidgetOk: Boolean;
begin
  Result := (FWidget <> nil) and Gtk3IsButton(FWidget);
end;

procedure TGtk3Button.SetDefault(const ADefault: Boolean);
begin
  if IsWidgetOk then
    GetContainerWidget^.set_can_default(ADefault);
end;

procedure TGtk3Button.preferredSize(var PreferredWidth,
  PreferredHeight: integer; WithThemeSpace: Boolean);
var
  AWidgetClass, AQueryClass: PGtkWidgetClass;
  AMinW, AMinH: gint;
  SavedW, SavedH: gint;
begin
  if not IsWidgetOk then
    exit;
  FWidget^.get_size_request(@SavedW, @SavedH);
  FWidget^.set_size_request(-1, -1);
  try
    AWidgetClass := PGtkWidgetClass(FWidget^.g_type_instance.g_class);
    if g_type_check_instance_is_a(PGTypeInstance(FWidget), LCLGtkButtonGetType()) then
      AQueryClass := PGtkWidgetClass(g_type_class_peek_parent(PGTypeClass(AWidgetClass)))
    else
      AQueryClass := AWidgetClass;
    if not Assigned(AQueryClass) then
      AQueryClass := AWidgetClass;
    if Assigned(AQueryClass^.get_preferred_width) then
      AQueryClass^.get_preferred_width(FWidget, @AMinW, @PreferredWidth);
    if Assigned(AQueryClass^.get_preferred_height) then
      AQueryClass^.get_preferred_height(FWidget, @AMinH, @PreferredHeight);
  finally
    FWidget^.set_size_request(SavedW, SavedH);
  end;
end;

{ TGtk3ToggleButton }
class procedure TGtk3ToggleButton.ButtonToggled({%H-}AWidget: PGtkToggleButton; AData: gPointer); cdecl;
var
  Msg: TLMessage;
  ChkBox: TGtk3CheckBox;
  NextState: TCheckBoxState;
begin
  if (TGtk3Widget(AData) is TGtk3CheckBox) and not (TGtk3Widget(AData) is TGtk3RadioButton) then
  begin
    ChkBox := TGtk3CheckBox(AData);
    if not ChkBox.InUpdate then
    begin
      case ChkBox.FSetState of
        cbUnchecked: NextState := cbChecked;
        cbChecked:
          if TCustomCheckBox(ChkBox.LCLObject).AllowGrayed then
            NextState := cbGrayed
          else
            NextState := cbUnchecked;
        cbGrayed: NextState := cbUnchecked;
      end;
      //Correct GTK state if it differs from intended next state
      if NextState <> ChkBox.GetState then
      begin
        ChkBox.BeginUpdate;
        try
          if NextState = cbGrayed then
            PGtkCheckButton(ChkBox.FWidget)^.set_inconsistent(True)
          else
          begin
            PGtkCheckButton(ChkBox.FWidget)^.set_inconsistent(False);
            PGtkCheckButton(ChkBox.FWidget)^.set_active(NextState = cbChecked);
          end;
        finally
          ChkBox.EndUpdate;
        end;
      end;
      ChkBox.FSetState := NextState;
    end;
  end;

  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_CHANGED;
  if (TGtk3Widget(AData).LCLObject <> nil) and not TGtk3Widget(AData).InUpdate then
    TGtk3Widget(AData).DeliverMessage(Msg, False);
end;

procedure TGtk3ToggleButton.InitializeWidget;
begin
  inherited InitializeWidget;
  if not IsDesigning then
    g_signal_connect_data(FWidget, 'toggled', TGCallback(@ButtonToggled), Self, nil, G_CONNECT_DEFAULT);
end;

function TGtk3ToggleButton.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  btn: PGtkToggleButton;
begin
  btn := TGtkToggleButton.new;
  btn^.use_underline := True;
  Result := PGtkWidget(btn);
end;

{ TGtk3CheckBox }

function TGtk3CheckBox.GetState: TCheckBoxState;
begin
  Result := cbUnchecked;
  if IsWidgetOk then
  begin
    if PGtkCheckButton(FWidget)^.get_inconsistent then
      Result := cbGrayed
    else
    if PGtkCheckButton(FWidget)^.get_active then
      Result := cbChecked;
  end;
end;

procedure TGtk3CheckBox.SetState(AValue: TCheckBoxState);
begin
  FSetState := AValue;
  if IsWidgetOK then
  begin
    BeginUpdate;
    try
      if AValue = cbGrayed then
        PGtkCheckButton(FWidget)^.set_inconsistent(True)
      else
      begin
        PGtkCheckButton(FWidget)^.set_inconsistent(False);
        PGtkCheckButton(FWidget)^.set_active(AValue = cbChecked);
      end;
    finally
      EndUpdate;
    end;
  end;
end;

function TGtk3CheckBox.GetDefaultTextJustification: TGtkJustification;
begin
  Result := GTK_JUSTIFY_LEFT;
end;

function TGtk3CheckBox.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  check: PGtkCheckButton;
begin
  check := TGtkCheckButton.new;
  Result := PGtkWidget(check);
  check^.set_use_underline(True);
  FSetState := TCustomCheckBox(LCLObject).State;
end;

procedure TGtk3CheckBox.SetBounds(ALeft,ATop,AWidth,AHeight:integer);
var
  Alloc: TGtkAllocation;
begin
  if LCLObject.Name = 'HiddenRadioButton' then
    exit;
  LCLWidth := AWidth;
  LCLHeight := AHeight;
  Alloc.x := ALeft;
  Alloc.y := ATop;
  Alloc.width := AWidth;
  Alloc.height := AHeight;
  // gtk only accepts allocations of visible widgets
  if Widget^.get_visible then
    Widget^.set_allocation(@Alloc);
  Widget^.set_size_request(AWidth, AHeight);
  Move(ALeft, ATop);
end;

{ TGtk3RadioButton }

function TGtk3RadioButton.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  btn: PGtkRadioButton;
  w: PGtkWidget;
  ctl, Parent: TWinControl;
  rb: TRadioButton;
  i: Integer;
begin
  btn := TGtkRadioButton.new(nil);
  btn^.use_underline := True;
  Result := PGtkWidget(btn);
  ctl := Self.LCLObject;
  if Assigned(ctl) then
  begin
    Parent := ctl.Parent;
    for i := 0 to Parent.ControlCount - 1 do
      if (Parent.Controls[i] is TRadioButton) and
         (Parent.Controls[i] <> ctl) and
         TWinControl(Parent.Controls[i]).HandleAllocated then
      begin
        w := TGtk3RadioButton(TWinControl(Parent.Controls[i]).Handle).Widget;
        if w <> nil then
          PGtkRadioButton(Result)^.join_group(PGtkRadioButton(w));
        break;
      end;
  end;
end;

function TGtk3RadioButton.getClientRect:TRect;
var
  Alloc:TGtkAllocation;
begin
  Result := Rect(0, 0, 0, 0);
  if (Widget = nil) then
    exit;
  Widget^.get_allocation(@Alloc);
  Result := Bounds(Alloc.x, Alloc.y, Alloc.Width, Alloc.Height);
  Types.OffsetRect(Result, -Result.Left, -Result.Top);
end;

procedure TGtk3RadioButton.SetParent(AParent: TGtk3Widget; const ALeft, ATop: Integer);
begin
  inherited SetParent(AParent, ALeft, ATop);
  if (LCLObject <> nil) and (LCLObject.Name = 'HiddenRadioButton') then
  begin
    FWidget^.set_visible(False);
    FWidget^.set_no_show_all(True);
    FWidget^.hide;
  end;
end;


{ TGtk3CustomControl }

procedure TGtk3CustomControl.ConnectSizeAllocateSignal(ToWidget: PGtkWidget);
begin
  inherited ConnectSizeAllocateSignal(ToWidget);
  g_signal_connect_data(FCentralWidget,'size-allocate',TGCallback(@ScrolledLayoutSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
end;

function TGtk3CustomControl.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  HBar, VBar: PGtkWidget;
begin
  FHasPaint := True;
  FKeysToEat := [];

  FWidgetType := [wtWidget, wtLayout, wtTabControl, wtScrollingWin, wtCustomControl];

  // this hack is requred for controls without custom WS classes
  if LCLObject is TUpDown then
    include(FWidgetType,wtSpinEdit);

  // Use LCLGtkScrolledWindow subclass so that size_allocate with tiny
  // dimensions (height < 2) is silently skipped.  Without this guard, when
  // LCL collapses a TCustomControl to height=0 the parent GtkLayout still
  // calls size_allocate(width,0).
  Result := PGtkScrolledWindow(LCLGtkScrolledWindowNew);

  FCentralWidget := PGtkWidget(LCLGtkLayoutNew);

  PGtkScrolledWindow(Result)^.add(FCentralWidget);

  PGtkScrolledWindow(Result)^.set_policy(GTK_POLICY_EXTERNAL, GTK_POLICY_EXTERNAL);

  Result^.set_can_focus(False);
  FCentralWidget^.set_can_focus(True);
  FCentralWidget^.set_app_paintable(True);
  PGtkScrolledWindow(Result)^.set_shadow_type(BorderStyleShadowMap[TCustomControl(LCLObject).BorderStyle]);
  if not (csDesigning in LCLObject.ComponentState) then
    g_object_set(PGObject(FCentralWidget), 'resize-mode', [GTK_RESIZE_QUEUE, nil]);
  gtk_layout_set_size(PGtkLayout(FCentralWidget), 1, 1);

  with PGtkScrolledWindow(Result)^.get_vadjustment^ do
    LCLVAdj := gtk_adjustment_new(value, lower, upper, step_increment, page_increment, page_size);
  g_object_ref_sink(PGObject(LCLVAdj));
  with PGtkScrolledWindow(Result)^.get_hadjustment^ do
    LCLHAdj := gtk_adjustment_new(value, lower, upper, step_increment, page_increment, page_size);
  g_object_ref_sink(PGObject(LCLHAdj));

  // Disconnect GtkLayout's bin_window from BOTH scroll adjustments for pure TCustomControl
  // TGtk3ScrollingWinControl.CreateWidget reconnects both after this call,
  // because TScrollBox children placed via gtk_layout_put at document
  // coordinates NEED the bin_window to move when the user scrolls.
  //
  // gtk_adjustment_new returns a floating GObject; set_[hv]adjustment sinks it.
  // Do NOT unref - GtkLayout takes ownership.
  PGtkScrollable(FCentralWidget)^.set_hadjustment(
    gtk_adjustment_new(0, 0, 1, 1, 1, 0));
  PGtkScrollable(FCentralWidget)^.set_vadjustment(
    gtk_adjustment_new(0, 0, 1, 1, 1, 0));

  HBar := PGtkWidget(PGtkScrolledWindow(Result)^.get_hscrollbar);
  if Assigned(HBar) and Gtk3IsWidget(HBar) then
  begin
    g_signal_connect_data(HBar, 'map', TGCallback(@ScrollbarVisibilityChanged), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(HBar, 'unmap', TGCallback(@ScrollbarVisibilityChanged), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(HBar, 'size-allocate', TGCallback(@ScrollbarSizeAllocateChanged), Self, nil, [G_CONNECT_AFTER]);
  end;
  VBar := PGtkWidget(PGtkScrolledWindow(Result)^.get_vscrollbar);
  if Assigned(VBar) and Gtk3IsWidget(VBar) then
  begin
    g_signal_connect_data(VBar, 'map', TGCallback(@ScrollbarVisibilityChanged), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(VBar, 'unmap', TGCallback(@ScrollbarVisibilityChanged), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(VBar, 'size-allocate', TGCallback(@ScrollbarSizeAllocateChanged), Self, nil, [G_CONNECT_AFTER]);
  end;
end;

class procedure TGtk3CustomControl.ScrollbarVisibilityChanged(AWidget: PGtkWidget;
  Data: gpointer); cdecl;
var
  ACtl: TGtk3CustomControl;
begin
  if Data = nil then
    exit;
  ACtl := TGtk3CustomControl(Data);
  if not Assigned(ACtl.LCLObject) then
    exit;
  ACtl.LCLObject.InvalidateClientRectCache(False);
end;

class procedure TGtk3CustomControl.ScrollbarSizeAllocateChanged(AWidget: PGtkWidget;
  Allocation: PGtkAllocation; Data: gpointer); cdecl;
var
  ACtl: TGtk3CustomControl;
  LastW, LastH: PtrInt;
begin
  if Data = nil then
    exit;
  ACtl := TGtk3CustomControl(Data);
  if not Assigned(ACtl.LCLObject) then
    exit;

  LastW := PtrInt(g_object_get_data(PGObject(AWidget), 'lcl-last-aw'));
  LastH := PtrInt(g_object_get_data(PGObject(AWidget), 'lcl-last-ah'));

  if (LastW = Allocation^.width) and (LastH = Allocation^.height) then
    exit;

  g_object_set_data(PGObject(AWidget), 'lcl-last-aw', Pointer(PtrInt(Allocation^.width)));
  g_object_set_data(PGObject(AWidget), 'lcl-last-ah', Pointer(PtrInt(Allocation^.height)));

  //TODO: check if expensive DoAdjustClientRectChange must be called each time
  ACtl.LCLObject.InvalidateClientRectCache(True);
  ACtl.LCLObject.DoAdjustClientRectChange;
end;

function TGtk3CustomControl.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := False;
end;

procedure TGtk3CustomControl.DoBeforeLCLPaint;
var
  DC: TGtk3DeviceContext;
  NColor: TColor;
  P: TPoint;
  CR: TRect;
begin
  inherited DoBeforeLCLPaint;
  if not Visible then
    exit;

  DC := TGtk3DeviceContext(Context);
  NColor := LCLObject.Color;
  P := DC.ScrollbarsOffset;
  CR := getClientRect;
  cairo_rectangle(FCairoContext, P.X, P.Y, CR.Width, CR.Height);
  cairo_clip(FCairoContext);
  if (NColor <> clNone) and (NColor <> clDefault) then
  begin
    DC.CurrentBrush.Color := ColorToRGB(NColor);
    DC.fillRect(P.X, P.Y, LCLObject.Width, LCLObject.Height);
  end;

  if BorderStyle <> bsNone then
  begin
    DC.CurrentPen.Color := ColorToRGB(clBtnShadow); // not sure what color to use here?
    DC.drawRect(P.X, P.Y, LCLObject.Width, LCLObject.Height, False, True);
  end;
end;

procedure TGtk3CustomControl.InitializeWidget;
begin
  inherited InitializeWidget;
  if not IsDesigning then
  begin
    g_signal_connect_data(gtk_scrolled_window_get_hscrollbar(GetScrolledWindow), 'change-value',
      TGCallback(@RangeChangeValue), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(gtk_scrolled_window_get_vscrollbar(GetScrolledWindow), 'change-value',
      TGCallback(@RangeChangeValue), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(gtk_scrolled_window_get_hscrollbar(GetScrolledWindow), 'event-after',
      TGCallback(@RangeEventAfter), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(gtk_scrolled_window_get_vscrollbar(GetScrolledWindow), 'event-after',
      TGCallback(@RangeEventAfter), Self, nil, G_CONNECT_DEFAULT);

    g_signal_connect_data(PGtkRange(gtk_scrolled_window_get_hscrollbar(GetScrolledWindow)),'value-changed',
      TGCallback(@RangeValueChanged), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGtkRange(gtk_scrolled_window_get_vscrollbar(GetScrolledWindow)),'value-changed',
      TGCallback(@RangeValueChanged), Self, nil, G_CONNECT_DEFAULT);
  end;
end;

function TGtk3CustomControl.getViewport:PGtkViewport;
begin
  Result := PGtkViewport(PGtkScrolledWindow(Widget)^.get_child);
end;

procedure TGtk3CustomControl.preferredSize(var PreferredWidth,PreferredHeight:
  integer;WithThemeSpace:Boolean);
begin
  inherited preferredSize(PreferredWidth, PreferredHeight, WithThemeSpace);
  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(LCLObject) then
    DebugLn(Format('TGtk3CustomControl.preferredSize %s pref=%dx%d wt=[%s]',
      [dbgsName(LCLObject), PreferredWidth, PreferredHeight,
       BoolToStr(wtCustomControl in WidgetType, 'wtCC ', '') +
       BoolToStr(wtScrollingWin in WidgetType, 'wtSW ', '') +
       BoolToStr(wtLayout in WidgetType, 'wtL', '')]));
  {$ENDIF}
  if [wtCustomControl] * WidgetType <> [] then
  begin
    PreferredWidth := 0;
    PreferredHeight := 0;
  end;
end;

procedure TGtk3CustomControl.SetBounds(ALeft, ATop, AWidth, AHeight: integer);
var
  AReqW, AReqH: gint;
begin
  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(LCLObject) then
    DebugLn(Format('TGtk3CustomControl.SetBounds %s in: l=%d t=%d w=%d h=%d (LCL was l=%d t=%d w=%d h=%d)',
      [dbgsName(LCLObject), ALeft, ATop, AWidth, AHeight,
       LCLObject.Left, LCLObject.Top, LCLObject.Width, LCLObject.Height]));
  {$ENDIF}
  inherited SetBounds(ALeft, ATop, AWidth, AHeight);
  if (Widget = nil) then
    Exit;
  // IMPORTANT: When a wtScrollingWin widget (TScrollBox, TScrollingWinControl, etc.) is
  // sized to 0,0 (e.g. TIpHtmlPanel hidden by splitter in Object Inspector), inherited
  // calls set_size_request(0,0) which removes the CSS minimum floor.
  // GTK then allocates 0px to GtkScrolledWindow -> scrollbar gets 1px ->
  // content height = 1-CSS_extents < 0 -> gtk_box_gadget_distribute assertion
  // fails and queue_resize loops forever.
  // Fix: replace explicit-zero request with -1 which means "use CSS minimum" so GTK
  // can still allocate the widget at its natural CSS minimum when the LCL
  // gives a zero dimension. zeljan
  if wtScrollingWin in WidgetType then
  begin
    if (AWidth <= 0) or (AHeight <= 0) then
    begin
      AReqW := AWidth;
      AReqH := AHeight;
      if AReqW <= 0 then AReqW := -1;
      if AReqH <= 0 then AReqH := -1;
      Widget^.set_size_request(AReqW, AReqH);
    end;
  end;
end;

function TGtk3CustomControl.getClientRect: TRect;
var
  Allocation: TGtkAllocation;
  R: TRect;
  w, h, x, y, VOffset, HOffset: gint;
  ContW, ContH: gint;
  AViewPort: PGtkViewport;
  Bar:PGtkScrollbar;
  AHorzPolicy, AVertPolicy: TGtkPolicyType;
begin
  if [wtLayout] * WidgetType <> [] then
  begin
    HOffset := 0;
    VOffset := 0;
    gtk_scrolled_window_get_policy(PGtkScrolledWindow(Widget), @AHorzPolicy, @AVertPolicy);

    if AHorzPolicy < GTK_POLICY_NEVER then
    begin
      Bar := getHorizontalScrollbar;
      if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
        HOffset := Bar^.get_allocated_height;
    end;
    if AVertPolicy < GTK_POLICY_NEVER then
    begin
      Bar := getVerticalScrollbar;
      if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
        VOffset := Bar^.get_allocated_width;
    end;

    ContW := Min(GetContainerWidget^.get_allocated_width, Widget^.get_allocated_width);
    ContH := Min(GetContainerWidget^.get_allocated_height, Widget^.get_allocated_height);
    Result := Rect(0, 0, ContW - VOffset, ContH - HOffset);

    {$IFDEF GTK3DEBUGSIZE}
    if wtScrollingWinControl in FWidgetType then
      DebugLn(Format('getClientRect(wtLayout) %s CW_w=%d CW_h=%d W_w=%d W_h=%d ContW=%d ContH=%d VOffset=%d HOffset=%d Result=%s',
        [dbgsName(LCLObject), GetContainerWidget^.get_allocated_width,
         GetContainerWidget^.get_allocated_height,
         Widget^.get_allocated_width, Widget^.get_allocated_height,
         ContW, ContH, VOffset, HOffset, dbgs(Result)]));
    {$ENDIF}
    {$IFDEF GTK3DEBUGSCROLLEDWIN}
    if wtScrollingWinControl in FWidgetType then
      writeln(Format('getClientRect %s CW_w=%d CW_h=%d Widget_w=%d Widget_h=%d VOffset=%d HOffset=%d policy_h=%d policy_v=%d Result=%s',
        [dbgsName(LCLObject), GetContainerWidget^.get_allocated_width, GetContainerWidget^.get_allocated_height,
         Widget^.get_allocated_width, Widget^.get_allocated_height, VOffset, HOffset,
         Ord(AHorzPolicy), Ord(AVertPolicy), dbgs(Result)]));
    {$ENDIF}
    if (Result.Width <= 1) and (Result.Height <= 1) then
      Result := Rect(0, 0, Widget^.get_allocated_width, Widget^.get_allocated_height);
  end else //we are wtContext - GtkFixed based.
  begin
    AViewport := getViewport;
    if Gtk3IsViewPort(AViewPort) and Gtk3IsGdkWindow(AViewPort^.get_view_window) then
    begin
      AViewPort^.get_view_window^.get_geometry(@x, @y, @w, @h);

      Bar := getHorizontalScrollbar;
      if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
        HOffset := Bar^.get_allocated_height
      else
        HOffset := 0;

      Bar := getVerticalScrollbar;
      if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.get_visible and GTK3WidgetSet.OverlayScrolling then
        VOffset := Bar^.get_allocated_width
      else
        VOffset := 0;

      Result := Rect(0, 0, AViewPort^.get_view_window^.get_width - VOffset, AViewPort^.get_view_window^.get_height - HOffset);

      {$IFDEF GTK3DEBUGSIZE}
      DebugLn('TGtk3CustomControl.GetClientRect via Viewport ',dbgsName(LCLObject),' Result ',dbgs(Result),' X=',dbgs(X),' Y=',dbgs(Y),' AllocH=',dbgs(AViewPort^.get_allocated_height),' OffsetH=',HOffset.ToString,' VOffset=',VOffset.ToString);
      getContainerWidget^.get_allocation(@Allocation);
      with ALlocation do
      begin
        DebugLn(Format('  GtkFixed alloc x %d y %d width %d height %d',[x, y, width, height]));
      end;
      {$ENDIF}

      exit; // we are done here
    end else
    begin
      FCentralWidget^.get_allocation(@Allocation);
      if (Allocation.x = -1) and (Allocation.y = -1) and (Allocation.width <= 1) and (Allocation.Height <= 1) then
        FWidget^.get_allocation(@Allocation);
    end;

    with Allocation do
      R := Rect(x, y, width + x, height + y);

    if IsRectEmpty(R) then
      R := Rect(0, 0, 0, 0);

    Result := R;
    {$IFDEF GTK3DEBUGSIZE}
    DebugLn('TGtk3CustomControl.GetClientRect via GtkFixed ',dbgsName(LCLObject),' Result=',dbgs(Result));
    {$ENDIF}

    // DebugLn('TGtk3CustomControl.GetClientRect normal ',dbgsName(LCLObject),' Result ',dbgs(Result));
    Types.OffsetRect(Result, -Result.Left, -Result.Top);

  end;
end;

function TGtk3CustomControl.getHorizontalScrollbar: PGtkScrollbar;
var
  HPolicy:TGtkPolicyType;
  VPolicy:TGtkPolicyType;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  PGtkScrolledWindow(Widget)^.get_policy(@HPolicy, @VPolicy);
  if HPolicy >= GTK_POLICY_NEVER then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_hscrollbar);
  g_object_set_data(Result,'lclwidget',Self);
end;

function TGtk3CustomControl.getVerticalScrollbar: PGtkScrollbar;
var
  VPolicy:TGtkPolicyType;
  HPolicy:TGtkPolicyType;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  PGtkScrolledWindow(Widget)^.get_policy(@HPolicy, @VPolicy);
  if VPolicy >= GTK_POLICY_NEVER then
    exit;
  Result := PGtkScrollBar(PGtkScrolledWindow(Widget)^.get_vscrollbar);
  g_object_set_data(Result,'lclwidget',Self);
end;

function TGtk3CustomControl.GetScrolledWindow: PGtkScrolledWindow;
begin
  if IsWidgetOK then
    Result := PGtkScrolledWindow(Widget)
  else
    Result := nil;
end;

{ TGtk3ToolBar }

function TGtk3ToolBar.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  Result := inherited CreateWidget(Params);
  Include(FWidgetType, wtToolbar);
end;

{ TGtk3ScrollingWinControl }

class procedure TGtk3ScrollingWinControl.ScrollingWinControlFixedSizeAllocate(AWidget: PGtkWidget;
  AGdkRect: PGdkRectangle; Data: gpointer); cdecl;
var
  hadj, vadj: PGtkAdjustment;
  HSize,VSize: Integer;
begin
  //writeln('GtkFixed size-allocate x=',AGdkRect^.x,' Y=',AGdkRect^.y,' Width=',AGdkRect^.width,' H=',AGdkRect^.height,' VAdj ? ',Assigned(TGtk3CustomControl(Data).LCLVAdj));
  VSize := 0;
  HSize := 0;
  hadj := TGtk3ScrollableWin(Data).GetScrolledWindow^.get_hadjustment;
  vadj := TGtk3ScrollableWin(Data).GetScrolledWindow^.get_vadjustment;

  if Assigned(TGtk3ScrollableWin(Data).LCLVAdj) and Gtk3IsAdjustment(vadj) then
    with TGtk3ScrollableWin(Data).LCLVAdj^ do
    begin
      VSize := Round(upper);
      if page_size > 0 then
        VSize := VSize + Round(upper - page_size);
    end;

  if Assigned(TGtk3ScrollableWin(Data).LCLHAdj) and Gtk3IsAdjustment(hadj) then
    with TGtk3ScrollableWin(Data).LCLHAdj^ do
    begin
      HSize := Round(upper);
      if page_size > 0 then
        HSize := HSize + Round(upper - page_size);
    end;

  HSize := Max(AGdkRect^.Width, HSize);
  VSize := Max(AGdkRect^.Height, VSize);

  //TODO: check if call resizing is needed when GtkFixed equals new size !

  PGtkFixed(Awidget)^.set_size_request(HSize, VSize);

  {TODO: eg treeview editor, if scrollbar value > 0 then editor resets position to 0,
   to fix this we must position editor at y pos - adjustment.value}
  if Assigned(TGtk3ScrollableWin(Data).LCLVAdj) and Gtk3IsAdjustment(vadj) then
    with TGtk3ScrollableWin(Data).LCLVAdj^ do
      vadj^.configure({vadj^.}value, lower, upper, step_increment, page_increment, page_size);

  if Assigned(TGtk3ScrollableWin(Data).LCLHAdj) and Gtk3IsAdjustment(hadj) then
    with TGtk3ScrollableWin(Data).LCLHAdj^ do
      hadj^.configure({hadj^.}value, lower, upper, step_increment, page_increment, page_size);

  if TGtk3ScrollableWin(Data).LCLObject.ClientRectNeedsInterfaceUpdate then
  begin
    {$IFDEF GTK3USEDEFERREDRESIZING}
    Gtk3SaveClientSizeNotification(TGtk3ScrollableWin(Data).LCLObject);
    {$ELSE}
    {$IFDEF GTK3DEBUGRESIZE}
    writeln('===> ScrollingWinControlFixedSizeAllocate is calling  TGtk3Widget(Data).LCLObject.DoAdjustClientRectChange !!!! Visible=',TGtk3Widget(Data).Visible);
    {$ENDIF}
    TGtk3ScrollableWin(Data).LCLObject.DoAdjustClientRectChange;
    {$ENDIF GTK3USEDEFERREDRESIZING}
  end;

end;

function TGtk3ScrollingWinControl.CreateWidget(const Params: TCreateParams
  ): PGtkWidget;
begin
  FHasPaint := True;
  Result := inherited CreateWidget(Params);
  Include(FWidgetType, wtScrollingWinControl);
  // TGtk3CustomControl disconnects adjustments, so LCL can easy manage
  // TCustomControl. TScrollingWinControl is different beast, so
  // back adjustments into game.
  PGtkScrollable(FCentralWidget)^.set_hadjustment(
    gtk_scrolled_window_get_hadjustment(PGtkScrolledWindow(Result)));
  PGtkScrollable(FCentralWidget)^.set_vadjustment(
    gtk_scrolled_window_get_vadjustment(PGtkScrolledWindow(Result)));
end;


//Find the fsMDIForm whose TGtk3MDIWorkspace should host this fsMDIChild.
function FindMDIParentWorkspace(AChild: TCustomForm): TGtk3MDIWorkspace;
var
  i: Integer;
  F: TCustomForm;
  Win: TGtk3Window;
begin
  Result := nil;
  //TODO: Better check for child mdiarea host.
  if (Application <> nil) and (Application.MainForm <> nil)
    and (Application.MainForm.FormStyle = fsMDIForm)
    and Application.MainForm.HandleAllocated then
  begin
    Win := TGtk3Window(Application.MainForm.Handle);
    if (Win <> nil) and (Win.MDIWorkspace <> nil) then
      exit(Win.MDIWorkspace);
  end;

  if Screen <> nil then
    for i := 0 to Screen.CustomFormCount - 1 do
    begin
      F := Screen.CustomForms[i];
      if (F.FormStyle = fsMDIForm) and F.HandleAllocated and (F <> AChild) then
      begin
        Win := TGtk3Window(F.Handle);
        if (Win <> nil) and (Win.MDIWorkspace <> nil) then
          exit(Win.MDIWorkspace);
      end;
    end;
end;

function TGtk3Window.IsMdiForm: Boolean;
begin
  Result := (LCLObject is TCustomForm)
    and (TCustomForm(LCLObject).FormStyle = fsMDIForm)
    and not (csDesigning in LCLObject.ComponentState);
end;

function TGtk3Window.IsMdiChild: Boolean;
begin
  Result := (LCLObject is TCustomForm)
    and (TCustomForm(LCLObject).FormStyle = fsMDIChild)
    and not (csDesigning in LCLObject.ComponentState);
end;

function TGtk3Window.MDIWorkspace: TGtk3MDIWorkspace;
begin
  if FMDIArea <> nil then
    Result := FMDIArea.Workspace
  else
    Result := nil;
end;

procedure TGtk3Window.MDIChildActivated(AFrame: TGtk3MDIChildFrame);
var
  ChildWin: TGtk3Window;
  Msg: TLMessage;
begin
  if AFrame = nil then
    exit;
  ChildWin := TGtk3Window(AFrame.UserData);
  if (ChildWin = nil) or (ChildWin.LCLObject = nil) then
    exit;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_ACTIVATE;
  Msg.WParam := WA_ACTIVE;
  ChildWin.DeliverMessage(Msg);
end;

procedure TGtk3Window.MDIChildDeactivated(AFrame: TGtk3MDIChildFrame);
var
  ChildWin: TGtk3Window;
  Msg: TLMessage;
begin
  if AFrame = nil then
    exit;
  ChildWin := TGtk3Window(AFrame.UserData);
  if (ChildWin = nil) or (ChildWin.LCLObject = nil) then
    exit;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_ACTIVATE;
  Msg.WParam := WA_INACTIVE;
  ChildWin.DeliverMessage(Msg);
end;

function TGtk3Window.MDIChildCloseQuery(AFrame: TGtk3MDIChildFrame): Boolean;
var
  ChildWin: TGtk3Window;
  Msg: TLMessage;
begin
  Result := False;
  if AFrame = nil then
    exit;
  ChildWin := TGtk3Window(AFrame.UserData);
  if (ChildWin = nil) or (ChildWin.LCLObject = nil) then
    exit;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_CLOSEQUERY;
  ChildWin.DeliverMessage(Msg);
end;

procedure TGtk3Window.MDIChildStateChanged(AFrame: TGtk3MDIChildFrame);
var
  ChildWin: TGtk3Window;
  Msg: TLMSize;
  Bnds: TRect;
begin
  if AFrame = nil then
    exit;
  ChildWin := TGtk3Window(AFrame.UserData);

  if (ChildWin = nil) or (ChildWin.LCLObject = nil) then
    exit;

  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_SIZE;
  case AFrame.State of
    mwsMinimized: Msg.SizeType := SIZE_MINIMIZED;
    mwsMaximized: Msg.SizeType := SIZE_MAXIMIZED;
  else
    Msg.SizeType := SIZE_RESTORED;
  end;
  Msg.SizeType := Msg.SizeType or Size_SourceIsInterface;
  Bnds := AFrame.GetBounds;
  Msg.Width := Word(Bnds.Right - Bnds.Left);
  Msg.Height := Word(Bnds.Bottom - Bnds.Top);
  ChildWin.DeliverMessage(Msg);
end;

procedure TGtk3Window.MDINoActiveChild(Sender: TObject);
var
  Msg: TLMessage;
begin
  if LCLObject = nil then
    exit;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_ACTIVATE;
  Msg.WParam := WA_ACTIVE;
  DeliverMessage(Msg);
  if FWidget <> nil then
    gtk_widget_grab_focus(FWidget);
end;

{ TGtk3Window }

function TGtk3Window.GetCSDShadowW: gint;
begin
  Result := FResizeState.ShadowW;
end;

function TGtk3Window.GetCSDShadowH: gint;
begin
  Result := FResizeState.ShadowH;
end;

function TGtk3Window.GetTitle: String;
begin
  if Gtk3IsGtkWindow(fWidget) then
    Result:=PGtkWindow(fWidget)^.get_title()
  else
    Result:=''
end;

procedure TGtk3Window.SetIcon(AValue: PGdkPixBuf);
begin
  // if FIcon=AValue then Exit;
  if Assigned(FIcon) then
  begin
    FIcon^.unref;
    FIcon := nil;
  end;
  if Gtk3IsGdkPixbuf(AValue) then
    FIcon := PGdkPixbuf(AValue)^.copy
  else
    FIcon := nil;
  //  DebugLn('Setting icon ',dbgHex(PtrUInt(FIcon)),' AppIcon ',dbgHex(PtrUInt(GTK3WidgetSet.AppIcon)));
  if Gtk3IsGtkWindow(fWidget) then
    PGtkWindow(Widget)^.set_icon(FIcon);
end;

function TGtk3Window.GetSkipTaskBarHint: Boolean;
begin
  Result := False;
  if Gtk3IsGtkWindow(fWidget) then
    Result := PGtkWindow(Widget)^.get_skip_taskbar_hint;
end;

procedure TGtk3Window.SetSkipTaskBarHint(AValue: Boolean);
begin
  if Gtk3IsGtkWindow(fWidget) then
    PGtkWindow(Widget)^.set_skip_taskbar_hint(AValue);
end;

procedure TGtk3Window.SetTitle(const AValue: String);
begin
  if Gtk3IsGtkWindow(fWidget) then
    {%H-}PGtkWindow(FWidget)^.set_title(PGChar(AValue));
end;

{$IFDEF UNIX}

//Returns True if the currently active X11 window (_NET_ACTIVE_WINDOW) belongs to our process.
//We use deprecated gdk_screen_get_active_window which works correct on x11.
function Gtk3X11ActiveWindowIsOurs: Boolean;
var
  ActiveWin: PGdkWindow;
  PidAtom, NoneAtom, ActualType: TGdkAtomRaw;
  DataFmt, DataLen: LongInt;
  Data: Pointer;
begin
  Result := False;
  ActiveWin := gdk_screen_get_active_window_raw(gdk_screen_get_default);
  if ActiveWin = nil then Exit;
  try
    PidAtom := gdk_atom_intern_raw('_NET_WM_PID', True);
    if PidAtom = nil then
    begin
      // _NET_WM_PID not supported
      Result := True;
      exit;
    end;
    NoneAtom := nil; // GDK_NONE = any type
    Data := nil;
    gdk_error_trap_push;
    try
      if gdk_property_get_raw(ActiveWin, PidAtom, NoneAtom, 0, 2,
        0, @ActualType, @DataFmt, @DataLen, @Data) then
      begin
        if Data <> nil then
        begin
          Result := (Pgulong(Data)^ = gulong(GetProcessID));
          g_free(Data);
        end;
      end;
    finally
      gdk_error_trap_pop_ignored;
    end;
  finally
    g_object_unref(PGObject(ActiveWin));
  end;
end;

function Gtk3X11PollTimerCB(AData: gpointer): gboolean; cdecl;
begin
  Result := G_SOURCE_CONTINUE;
  if not Assigned(Application) or Application.Terminated then
  begin
    Gtk3WidgetSet.X11PollTimerID := 0;
    Result := G_SOURCE_REMOVE_;
    Exit;
  end;
  if Gtk3WidgetSet.LastFocusIn <> nil then
  begin
    Gtk3WidgetSet.X11PollTimerID := 0;
    Result := G_SOURCE_REMOVE_;
    exit;
  end;
  if Gtk3X11ActiveWindowIsOurs then
  begin
    if not Application.Active then
    begin
      Application.IntfAppActivate;
      Gtk3WidgetSet.AppRestoreStayOnTopFlags(False);
    end;
  end else
  begin
    if Application.Active then
    begin
      Application.IntfAppDeactivate;
      Gtk3WidgetSet.AppRemoveStayOnTopFlags(False);
    end;
  end;
end;
{$ENDIF}

//50ms timer, fires after a window loses focus with no other LCL window gaining focus.
//Mirrors GTK2's gtkAppFocusTimer approach.
function Gtk3AppFocusTimerCB(AData: gpointer): gboolean; cdecl;
begin
  Result := G_SOURCE_REMOVE_;
  Gtk3WidgetSet.AppFocusTimerID := 0;
  if not Assigned(Application) or Application.Terminated then
    exit;
  if Gtk3WidgetSet.LastFocusIn <> nil then
    exit; // Another LCL window gained focus before the timer fired - no deactivation
  {$IFDEF GTK3DEBUGACTIVATION}
  DebugLn(['[', GetTickCount64, '] Gtk3AppFocusTimerCB: LastFocusIn=nil, AppActive=', Application.Active]);
  {$ENDIF}
  {$IFDEF UNIX}
  if not Gtk3WidgetSet.IsWayland then
  begin
    if Gtk3X11ActiveWindowIsOurs then
    begin
      if Gtk3WidgetSet.X11PollTimerID = 0 then
        Gtk3WidgetSet.X11PollTimerID := g_timeout_add(500, TGSourceFunc(@Gtk3X11PollTimerCB), nil);
      exit;
    end;
  end;
  {$ENDIF}
  Application.IntfAppDeactivate;
  Gtk3WidgetSet.AppRemoveStayOnTopFlags(False);
end;

procedure Gtk3StopAppFocusTimer;
begin
  if Gtk3WidgetSet.AppFocusTimerID = 0 then Exit;
  g_source_remove(Gtk3WidgetSet.AppFocusTimerID);
  Gtk3WidgetSet.AppFocusTimerID := 0;
end;

procedure Gtk3StartAppFocusTimer;
var
  Timeout: guint;
begin
  Gtk3WidgetSet.LastFocusIn := nil;
  if Gtk3WidgetSet.AppFocusTimerID <> 0 then
    g_source_remove(Gtk3WidgetSet.AppFocusTimerID);
  //On Wayland, keyboard_leave and keyboard_enter are delivered in separate
  //compositor event flushes and can be >50ms apart. Use a longer timeout so
  //focus-in-event (or notify::is-active) on the gaining window can cancel
  //the timer before it fires, preventing spurious Deactivate+Activate on modal close.
  if Gtk3WidgetSet.IsWayland then
    Timeout := 200
  else
    Timeout := 50;
  Gtk3WidgetSet.AppFocusTimerID := g_timeout_add(Timeout, TGSourceFunc(@Gtk3AppFocusTimerCB), nil);
end;

procedure Gtk3CSDMinimizeClickedCB(AWidget: PGtkWidget; AData: gpointer); cdecl;
var
  AWindow: TGtk3Window;
  Msg: TLMSize;
begin
  AWindow := TGtk3Window(AData);
  if AWindow.FWaylandIconified then exit;
  AWindow.FWaylandIconified := True;
  if not Assigned(AWindow.LCLObject) then exit;
  FillChar(Msg{%H-}, SizeOf(Msg), 0);
  Msg.Msg := LM_SIZE;
  Msg.SizeType := SIZE_MINIMIZED or Size_SourceIsInterface;
  Msg.Width := Word(AWindow.LCLObject.Width);
  Msg.Height := Word(AWindow.LCLObject.Height);
  AWindow.DeliverMessage(Msg);
  if AWindow.LCLObject = Application.MainForm then
    Application.IntfAppMinimize;
end;

procedure Gtk3HookCSDMinimizeButton(AWidget: PGtkWidget; AData: gpointer); cdecl;
var
  ACtx: PGtkStyleContext;
begin
  if AWidget = nil then exit;
  ACtx := AWidget^.get_style_context;
  if Assigned(ACtx) and ACtx^.has_class('titlebutton') and
    ACtx^.has_class('minimize') then
  begin
    if g_object_get_data(PGObject(AWidget), 'lclcsdminimize') = nil then
    begin
      g_object_set_data(PGObject(AWidget), 'lclcsdminimize', GPointer(1));
      g_signal_connect_data(AWidget, 'clicked',
        TGCallback(@Gtk3CSDMinimizeClickedCB), AData, nil, G_CONNECT_DEFAULT);
    end;
  end else
  if Gtk3IsContainer(PGObject(AWidget)) then
    PGtkContainer(AWidget)^.forall(TGtkCallback(@Gtk3HookCSDMinimizeButton), AData);
end;

function Gtk3CSDMinimizeRescanCB(AData: gpointer): gboolean; cdecl;
var
  AWindow: TGtk3Widget;
begin
  Result := gtk_false;
  if Gtk3IsWidget(AData) then
  begin
    AWindow := TGtk3Widget(g_object_get_data(PGObject(AData), 'lclwidget'));
    if Assigned(AWindow) and (AWindow is TGtk3Window) then
      PGtkContainer(AData)^.forall(TGtkCallback(@Gtk3HookCSDMinimizeButton), AWindow);
  end;
  g_object_unref(PGObject(AData));
end;

function Gtk3WindowMapCSDHookCB(AWidget: PGtkWidget; AEvent: PGdkEvent;
  AData: gpointer): gboolean; cdecl;
begin
  Result := False;
  PGtkContainer(AWidget)^.forall(TGtkCallback(@Gtk3HookCSDMinimizeButton), AData);
end;

class function TGtk3Window.WindowStateSignal(AWidget: PGtkWidget;
  AEvent: PGdkEvent; AData: gPointer): gboolean; cdecl;
var
  Msg: TLMSize;
  AState: TGdkWindowState;
  //AScreen: PGdkScreen;
  msk: TGdkWindowState;
  MenuH: gint;
  AMainForm: Boolean;
  AContentW, AContentH: gint;
begin
  Result := False;
  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SIZE;
  Msg.SizeType := SIZE_RESTORED;

  msk:=AEvent^.window_state.changed_mask;
  AState:=AEvent^.window_state.new_window_state;

  if Gtk3WidgetSet.IsWayland and
    (msk * [GDK_WINDOW_STATE_MAXIMIZED, GDK_WINDOW_STATE_FULLSCREEN, GDK_WINDOW_STATE_TILED] <> []) then
  begin
    PGObject(AWidget)^.ref;
    g_idle_add(@Gtk3CSDMinimizeRescanCB, AWidget);
  end;

  if GDK_WINDOW_STATE_ICONIFIED in msk then
  begin
    if GDK_WINDOW_STATE_ICONIFIED in AState then
      Msg.SizeType := SIZE_MINIMIZED
  end else
  if GDK_WINDOW_STATE_MAXIMIZED in msk then
  begin
    if GDK_WINDOW_STATE_MAXIMIZED in AState then
      Msg.SizeType := SIZE_MAXIMIZED
  end else
  if GDK_WINDOW_STATE_FULLSCREEN in msk then
  begin
    if GDK_WINDOW_STATE_FULLSCREEN in AState then
      Msg.SizeType := SIZE_FULLSCREEN
  end else
  if GDK_WINDOW_STATE_FOCUSED in msk then
  begin
    if TGtk3Window(AData).FWaylandIconified and
      (GDK_WINDOW_STATE_FOCUSED in AState) then
    begin
      TGtk3Window(AData).FWaylandIconified := False;
      if Assigned(TGtk3Window(AData).LCLObject) then
      begin
        if TGtk3Window(AData).LCLObject = Application.MainForm then
          Application.IntfAppRestore;
        Msg.SizeType := SIZE_RESTORED or Size_SourceIsInterface;
        Msg.Width := Word(TGtk3Window(AData).LCLObject.Width);
        Msg.Height := Word(TGtk3Window(AData).LCLObject.Height);
        TGtk3Window(AData).DeliverMessage(Msg);
      end;
    end;
    exit;
  end else
  if GDK_WINDOW_STATE_WITHDRAWN in msk then
  begin
    {$IFDEF GTK3DEBUGWINDOWSTATE}
    if GDK_WINDOW_STATE_WITHDRAWN in AState then
      DebugLn('Gtk3WindowState: Shown')
    else
      DebugLn('Gtk3WindowState: Hidden');
    {$ENDIF}
    exit;
  end else
  begin
    //DebugLn(format('other changes state=%.08x mask=%.08x',[AState, msk]));
    exit;
  end;

  Msg.SizeType := Msg.SizeType or Size_SourceIsInterface;

  MenuH := 0;
  if Assigned(TGtk3Window(AData).LCLObject) and
     not Assigned(TGtk3Window(AData).LCLObject.Parent) and
     (not (TGtk3Window(AData).LCLObject is TCustomForm) or
      (TCustomForm(TGtk3Window(AData).LCLObject).FormStyle <> fsMDIChild)) then
    MenuH := TGtk3Window(AData).GetMenuBarHeight;
  if Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(AWidget) then
  begin
    AContentW := 0;
    AContentH := 0;
    PGtkWindow(AWidget)^.get_size(@AContentW, @AContentH);
    Msg.Width := Word(AContentW);
    Msg.Height := Word(Max(0, AContentH - MenuH));
  end else
  begin
    Msg.Width := Word(AWidget^.window^.get_width);
    Msg.Height := Word(Max(0, AWidget^.window^.get_height - MenuH));
  end;
  {$IFDEF GTK3DEBUGWINDOWSTATE}
  DebugLn('GetWindowState SizeType=',dbgs(Msg.SizeType),' realized ',dbgs(AWidget^.get_realized));
  {$ENDIF}
  AMainForm := Assigned(Application.MainForm) and
    (TGtk3Window(AData).LCLObject = Application.MainForm);
  if AMainForm and
    (msk * [GDK_WINDOW_STATE_ICONIFIED, GDK_WINDOW_STATE_MAXIMIZED, GDK_WINDOW_STATE_FULLSCREEN] <> []) and
    not (GDK_WINDOW_STATE_ICONIFIED in AState) and
    ((AState >< msk) * [GDK_WINDOW_STATE_ICONIFIED, GDK_WINDOW_STATE_MAXIMIZED, GDK_WINDOW_STATE_FULLSCREEN] <> []) then
    Application.IntfAppRestore;
  TGtk3Window(AData).DeliverMessage(Msg);
  if AMainForm and (GDK_WINDOW_STATE_ICONIFIED in msk) and
    (GDK_WINDOW_STATE_ICONIFIED in AState) then
    Application.IntfAppMinimize;
  // DeliverMessage(Msg);
end;

type
  PKwinResizeIdleData = ^TKwinResizeIdleData;
  TKwinResizeIdleData = record
    Widget: PGtkWidget;
    W, H: gint;
  end;

function Gtk3KwinResizeIdleCB(AData: gpointer): gboolean; cdecl;
var
  D: PKwinResizeIdleData;
begin
  Result := G_SOURCE_REMOVE_;
  D := PKwinResizeIdleData(AData);
  if D = nil then Exit;
  if Gtk3IsGtkWindow(D^.Widget) and (D^.W > 0) and (D^.H > 0) then
  begin
    {$IFDEF GTK3DEBUGSIZE}
    writeln(Format('[%d] Gtk3KwinResizeIdleCB set_default_size(%d, %d) + resize(%d, %d)',
      [GetTickCount64, D^.W, D^.H, D^.W, D^.H]));
    {$ENDIF}
    PGtkWindow(D^.Widget)^.set_default_size(D^.W, D^.H);
    PGtkWindow(D^.Widget)^.resize(D^.W, D^.H);
  end;
  if D^.Widget <> nil then
    g_object_unref(PGObject(D^.Widget));
  Dispose(D);
end;

class procedure TGtk3Window.WindowSizeAllocate(AWidget:PGtkWidget;AGdkRect:
  PGdkRectangle;Data:gpointer);cdecl;
var
  Msg: TLMSize;
  NewSize: TSize;
  ACtl: TGtk3Window;
  AState: TGdkWindowState;
  Alloc: TGtkAllocation;
  ADefW, ADefH: gint;
  SzW, SzH: gint;
  KwinProtectW, KwinProtectH: PtrInt;
  KwinProtectUntil: PtrUInt;
  KwinResizeData: PKwinResizeIdleData;
  WinGen: PtrUInt;
  MenuH: gint;
  OldShadowW, OldShadowH: gint;

  procedure UpdateShadowAndHints;
  begin
    OldShadowW := TGtk3Window(ACtl).FResizeState.ShadowW;
    OldShadowH := TGtk3Window(ACtl).FResizeState.ShadowH;
    TGtk3Window(ACtl).FResizeState.ShadowW := Max(0, AGdkRect^.Width  - SzW);
    TGtk3Window(ACtl).FResizeState.ShadowH := Max(0, AGdkRect^.Height - SzH);
    if ((OldShadowW <> TGtk3Window(ACtl).FResizeState.ShadowW) or
        (OldShadowH <> TGtk3Window(ACtl).FResizeState.ShadowH)) and
       Assigned(ACtl.LCLObject) and (ACtl.LCLObject is TCustomForm) then
    begin
      with TCustomForm(ACtl.LCLObject) do
        //issue #42460
        if (Constraints.MinWidth > 0) or (Constraints.MaxWidth > 0) or
           (Constraints.MinHeight > 0) or (Constraints.MaxHeight > 0) or
           (Gtk3WidgetSet.IsWayland and
            (BorderStyle in [bsDialog, bsSingle, bsToolWindow])) then
        begin
          {$IFDEF GTK3DEBUGSIZE}
          writeln(Format('[%d] WindowSizeAllocate %s shadow changed %dx%d -> %dx%d, refire constraint hints',
            [GetTickCount64, dbgsName(ACtl.LCLObject), OldShadowW, OldShadowH,
             TGtk3Window(ACtl).FResizeState.ShadowW, TGtk3Window(ACtl).FResizeState.ShadowH]));
          {$ENDIF}
          TWSWinControlClass(ACtl.LCLObject.WidgetSetClass).ConstraintsChange(ACtl.LCLObject);
        end;
    end;
  end;

begin
  if AWidget=nil then ;

  WinGen := PtrUInt(g_object_get_data(PGObject(AWidget), 'lcl-win-layout-gen')) + 1;
  g_object_set_data(PGObject(AWidget), 'lcl-win-layout-gen', Pointer(WinGen));

  ACtl := TGtk3Window(Data);

  //When gtk3 form is shown for the first time under some window manager there's
  //geometry out of sync. We fix it via map-event and WidgetMapped property.
  if g_object_get_data(aWidget,'lcl-window-first-map') <> nil then
  begin
    g_object_set_data(aWidget,'lcl-window-first-map', nil);
    if not IsRectEmpty(TGtk3Window(ACtl).FFirstMapRect) then
    begin
      with TGtk3Window(ACtl) do
        Types.OffsetRect(FFirstMapRect, -FFirstMapRect.Left, -FFirstMapRect.Top);
      AGdkRect^ := GdkRectFromRect(TGtk3Window(ACtl).FFirstMapRect);
      TGtk3Window(ACtl).FFirstMapRect := Rect(0, 0, 0, 0);
    end;
  end;

  //Drop ShowHide save data on first WSA after show. KDE Plasma 5 Wayland uses it
  //below as kwin-override protect target (cleared after absorb/timeout).On
  //other compositors it's just stale.
  if Gtk3IsGtkWindow(AWidget) and
     not Gtk3WidgetSet.IsKDEPlasma5WaylandSession and
     (AGdkRect^.width > 1) and (AGdkRect^.height > 1) and
     (g_object_get_data(PGObject(AWidget), 'lcl-form-last-w') <> nil) then
  begin
    g_object_set_data(PGObject(AWidget), 'lcl-form-last-w', nil);
    g_object_set_data(PGObject(AWidget), 'lcl-form-last-h', nil);
  end;

  //KDE Plasma 5 Wayland: kwin overrides our resize() with its remembered geometry
  //on every show after hide.
  if Gtk3WidgetSet.IsKDEPlasma5WaylandSession and Gtk3IsGtkWindow(AWidget) and
     Assigned(ACtl.LCLObject) and AWidget^.get_mapped and
     (g_object_get_data(PGObject(AWidget), 'lcl-form-last-w') <> nil) then
  begin
    KwinProtectUntil := PtrUInt(g_object_get_data(PGObject(AWidget), 'lcl-kwin-protect-until'));
    KwinProtectW := PtrInt(g_object_get_data(PGObject(AWidget), 'lcl-form-last-w'));
    KwinProtectH := PtrInt(g_object_get_data(PGObject(AWidget), 'lcl-form-last-h'));
    if GetTickCount64 >= KwinProtectUntil then
    begin
      g_object_set_data(PGObject(AWidget), 'lcl-form-last-w', nil);
      g_object_set_data(PGObject(AWidget), 'lcl-form-last-h', nil);
      g_object_set_data(PGObject(AWidget), 'lcl-kwin-protect-until', nil);
      {$IFDEF GTK3DEBUGSIZE}
      writeln(Format('[%d] WindowSizeAllocate %s KWIN-PROTECT expired (timeout)',
        [GetTickCount64, dbgsName(ACtl.LCLObject)]));
      {$ENDIF}
    end else
    if (KwinProtectW > 0) and (KwinProtectH > 0) and
       ((AGdkRect^.width <> KwinProtectW) or (AGdkRect^.height <> KwinProtectH)) then
    begin
      {$IFDEF GTK3DEBUGSIZE}
      writeln(Format('[%d] WindowSizeAllocate %s KWIN-OVERRIDE detected AGdk=%dx%d protect=%dx%d -> rewrite + idle resize + clear',
        [GetTickCount64, dbgsName(ACtl.LCLObject),
         AGdkRect^.width, AGdkRect^.height, KwinProtectW, KwinProtectH]));
      {$ENDIF}
      AGdkRect^.width  := KwinProtectW;
      AGdkRect^.height := KwinProtectH;
      New(KwinResizeData);
      g_object_ref(PGObject(AWidget));
      KwinResizeData^.Widget := AWidget;
      KwinResizeData^.W := KwinProtectW;
      KwinResizeData^.H := KwinProtectH;
      g_idle_add(@Gtk3KwinResizeIdleCB, KwinResizeData);
      g_object_set_data(PGObject(AWidget), 'lcl-form-last-w', nil);
      g_object_set_data(PGObject(AWidget), 'lcl-form-last-h', nil);
      g_object_set_data(PGObject(AWidget), 'lcl-kwin-protect-until', nil);
    end;
  end;

  {$IF DEFINED(GTK3DEBUGFORMS) OR DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGDEFERREDRESIZE)}
  if Assigned(ACtl.LCLObject) then
  begin
    with ACtl.LCLObject do
    begin
      writeln(Format('TGtk3Window.WindowSizeAllocate %s Gdk x %d y %d w %d h %d  LCL l %d t %d w %d h %d applied w %d h %d cliRect %s WMap %s',[dbgsName(ACtl.LCLObject), AGdkRect^.x, AGdkRect^.y, AGdkRect^.width, AGdkRect^.height, Left, Top, Width, Height, ACtl.LCLWidth, ACtl.LCLHeight, dbgs(ACtl.LCLObject.ClientRect), BoolToStr(ACtl.WidgetMapped, True)]));
    end;
    if (AGdkRect^.x = 0) and (AGdkRect^.y = 0) and (AGdkRect^.width = 200) and (AGdkRect^.height = 200) and ACtl.WidgetMapped then
    begin
      // this is wrong size. This one is sent by kwin.
      writeln('***** Dump size values  for ',G_OBJECT_TYPE_NAME(AWidget));
      with PGtkWindow(AWidget)^ do
      begin
        get_allocation(@Alloc);
        get_size(@NewSize.cx, @NewSize.cy);
        get_default_size(@ADefW, @ADefH);
      end;
      with Alloc do
        writeln(Format('WSA Alloc x %d y %d w %d h %d NS w %d h %d DEF w %d h %d', [x, y, width, height, NewSize.cx, NewSize.cy, ADefW, ADefH]));

    end;
  end;
  {$ENDIF}

  NewSize.cx := AGdkRect^.width;
  NewSize.cy := AGdkRect^.height;

  if not Assigned(ACtl.LCLObject) then exit;

  // do not loop with LCL  !
  if not (csDesigning in ACtl.LCLObject.ComponentState) and ACtl.InUpdate then
    exit;

  MenuH := 0;
  if Gtk3IsGtkWindow(AWidget) and
     not Assigned(ACtl.LCLObject.Parent) and
     (not (ACtl.LCLObject is TCustomForm) or (TCustomForm(ACtl.LCLObject).FormStyle <> fsMDIChild)) then
    MenuH := ACtl.GetMenuBarHeight;
  if (MenuH > 0)
  and (AWidget^.get_mapped or (AGdkRect^.height >= ACtl.LCLObject.Height + MenuH)) then
    NewSize.cy := Max(0, NewSize.cy - MenuH);

  {$IFDEF GTK3DEBUGSCROLLEDWIN}
  writeln(Format('[%d] WindowSizeAllocate %s gdk w=%d h=%d LCL w=%d h=%d InUpd=%s',
    [GetTickCount64, dbgsName(ACtl.LCLObject), NewSize.cx, NewSize.cy,
     ACtl.LCLObject.Width, ACtl.LCLObject.Height, BoolToStr(ACtl.InUpdate, True)]));
  {$ENDIF}

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_SIZE;
  Msg.SizeType := SIZE_RESTORED;

  AState := TGtk3Window(ACtl).getWindowState;
  if GDK_WINDOW_STATE_ICONIFIED in AState  then
    Msg.SizeType := SIZE_MINIMIZED
  else
  if GDK_WINDOW_STATE_MAXIMIZED in AState  then
    Msg.SizeType := SIZE_MAXIMIZED
  else
  if GDK_WINDOW_STATE_FULLSCREEN in AState  then
    Msg.SizeType := SIZE_FULLSCREEN;

  Msg.SizeType := Msg.SizeType or Size_SourceIsInterface;

  Msg.Width := Word(NewSize.cx);
  Msg.Height := Word(NewSize.cy);

  if Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(AWidget) and AWidget^.get_mapped then
  begin
    SzW := 0;
    SzH := 0;
    PGtkWindow(AWidget)^.get_size(@SzW, @SzH);
    {$IFDEF GTK3DEBUGSIZE}
    writeln(Format('[%d] WindowSizeAllocate %s Wayland get_size w=%d h=%d LCL w=%d h=%d AGdk w=%d h=%d',
      [GetTickCount64, dbgsName(ACtl.LCLObject), SzW, SzH,
       ACtl.LCLObject.Width, ACtl.LCLObject.Height,
       AGdkRect^.Width, AGdkRect^.Height]));
    {$ENDIF}

    if (SzW > 0) and (SzH > 0) and
       (SzW <= AGdkRect^.Width) and (SzH <= AGdkRect^.Height) and
       (AGdkRect^.Width - SzW < 250) and (AGdkRect^.Height - SzH < 250) then
    begin
      UpdateShadowAndHints;
      {$IFDEF GTK3DEBUGSIZE}
      writeln(Format('[%d] WindowSizeAllocate %s shadow updated to %dx%d (AGdk=%dx%d sz=%dx%d)',
        [GetTickCount64, dbgsName(ACtl.LCLObject),
         TGtk3Window(ACtl).FResizeState.ShadowW, TGtk3Window(ACtl).FResizeState.ShadowH,
         AGdkRect^.Width, AGdkRect^.Height, SzW, SzH]));
      {$ENDIF}
    end;

    if (TGtk3Window(ACtl).FResizeState.WaylandChromeTries < 5) and
       (TGtk3Window(ACtl).FResizeState.ShadowH > 0) and Assigned(ACtl.LCLObject) and
       (ACtl.LCLObject.Width > 0) and (ACtl.LCLObject.Height > 0) and
       (SzH < ACtl.LCLObject.Height div 2) and (ACtl.LCLObject is TCustomForm) and
       (TCustomForm(ACtl.LCLObject).BorderStyle <> bsNone) and
       ([wtHintWindow, wtMDIChild] * ACtl.WidgetType = []) and
       not (csDesigning in ACtl.LCLObject.ComponentState) and
       (AState * [GDK_WINDOW_STATE_ICONIFIED, GDK_WINDOW_STATE_MAXIMIZED, GDK_WINDOW_STATE_FULLSCREEN] = []) then
    begin
      Inc(TGtk3Window(ACtl).FResizeState.WaylandChromeTries);
      {$IFDEF GTK3DEBUGSIZE}
      writeln(Format('[%d] WindowSizeAllocate %s Wayland CHROME-COMPENSATE resize(%d, %d) try=%d [LCL=%dx%d shadow=%dx%d content_was=%dx%d]',
        [GetTickCount64, dbgsName(ACtl.LCLObject),
         ACtl.LCLObject.Width, ACtl.LCLObject.Height,
         TGtk3Window(ACtl).FResizeState.WaylandChromeTries, ACtl.LCLObject.Width, ACtl.LCLObject.Height,
         TGtk3Window(ACtl).FResizeState.ShadowW, TGtk3Window(ACtl).FResizeState.ShadowH, SzW, SzH]));
      {$ENDIF}
      PGtkWindow(AWidget)^.resize(ACtl.LCLObject.Width, ACtl.LCLObject.Height + MenuH);
    end;

    if (NewSize.cx = ACtl.LCLObject.Width) and (NewSize.cy = ACtl.LCLObject.Height) then
      exit;
    if (SzW > 0) and (SzH > 0) and
       (SzW = ACtl.LCLObject.Width) and (SzH = ACtl.LCLObject.Height) then
      exit;
    if (SzW > 0) and (SzH > 0) and
       ((SzH < (ACtl.LCLObject.Height + MenuH) div 2) or
        (SzW < ACtl.LCLObject.Width div 2)) then
      exit;
    NewSize.cx := SzW;
    if MenuH > 0 then
      NewSize.cy := Max(0, SzH - MenuH)
    else
      NewSize.cy := SzH;
    Msg.Width := Word(NewSize.cx);
    Msg.Height := Word(NewSize.cy);
  end else
  if not (GDK_WINDOW_STATE_ICONIFIED  in AState) and
     not (GDK_WINDOW_STATE_MAXIMIZED  in AState) and
     not (GDK_WINDOW_STATE_FULLSCREEN in AState) and
     (NewSize.cx = ACtl.LCLObject.Width) and
     (NewSize.cy = ACtl.LCLObject.Height) then
  begin
    if not ACtl.LCLObject.ClientRectNeedsInterfaceUpdate then
      exit;
  end;

  {$IFDEF GTK3DEBUGSCROLLEDWIN}
  writeln(Format('[%d] WindowSizeAllocate %s DeliverMessage w=%d h=%d stype=%d',
    [GetTickCount64, dbgsName(ACtl.LCLObject), NewSize.cx, NewSize.cy, Msg.SizeType]));
  {$ENDIF}
  // Update CSD shadow: allocation (from size-allocate) minus content (from get_size).
  // On X11 with SSD there is no shadow so get_size = allocation => ShadowW/H = 0.
  // On Wayland with CSD the shadow is included in AGdkRect but not in get_size().
  // resize() takes content size, so SetBounds and DeferredResizeCB subtract shadow.
  // Only valid for top-level GtkWindow widgets, embedded forms use GtkScrolledWindow.
  SzW := 0; SzH := 0;
  if Gtk3IsGtkWindow(AWidget) then
    PGtkWindow(AWidget)^.get_size(@SzW, @SzH);
  if (SzW > 0) and (SzH > 0) and
     (SzW <= AGdkRect^.Width) and (SzH <= AGdkRect^.Height) and
     (AGdkRect^.Width - SzW < 250) and (AGdkRect^.Height - SzH < 250) then
  begin
    UpdateShadowAndHints;
    {$IFDEF GTK3DEBUGSIZE}
    DebugLn(Format('[%d] WindowSizeAllocate %s shadow updated to %dx%d (AGdk=%dx%d sz=%dx%d)',
      [GetTickCount64, dbgsName(ACtl.LCLObject),
       TGtk3Window(ACtl).FResizeState.ShadowW, TGtk3Window(ACtl).FResizeState.ShadowH,
       AGdkRect^.Width, AGdkRect^.Height, SzW, SzH]));
    {$ENDIF}
  end;

  if Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(AWidget) and AWidget^.get_mapped and
     (TGtk3Window(ACtl).FResizeState.WaylandChromeTries < 5) and
     (TGtk3Window(ACtl).FResizeState.ShadowH > 0) and Assigned(ACtl.LCLObject) and
     (ACtl.LCLObject.Width > 0) and (ACtl.LCLObject.Height > 0) and
     (SzH < ACtl.LCLObject.Height) then
  begin
    Inc(TGtk3Window(ACtl).FResizeState.WaylandChromeTries);
    {$IFDEF GTK3DEBUGSIZE}
    writeln(Format('[%d] WindowSizeAllocate %s Wayland CHROME-COMPENSATE resize(%d, %d) try=%d [LCL=%dx%d shadow=%dx%d content_was=%dx%d]',
      [GetTickCount64, dbgsName(ACtl.LCLObject), ACtl.LCLObject.Width, ACtl.LCLObject.Height,
       TGtk3Window(ACtl).FResizeState.WaylandChromeTries, ACtl.LCLObject.Width, ACtl.LCLObject.Height,
       TGtk3Window(ACtl).FResizeState.ShadowW, TGtk3Window(ACtl).FResizeState.ShadowH, SzW, SzH]));
    {$ENDIF}
    PGtkWindow(AWidget)^.resize(ACtl.LCLObject.Width, ACtl.LCLObject.Height + MenuH);
  end;

  TGtk3Window(ACtl).FResizeState.PrevWSATime := TGtk3Window(ACtl).FResizeState.LastWSATime;
  TGtk3Window(ACtl).FResizeState.LastWSATime := GetTickCount64;
  {$IFDEF GTK3USEDEFERREDRESIZING}
  Gtk3StorePendingOuterSize(ACtl.LCLObject, Msg.Width, Msg.Height);
  Gtk3SaveSizeNotification(ACtl.LCLObject);
  {$IFDEF GTK3DEBUGSCROLLEDWIN}
  writeln(Format('[%d] WindowSizeAllocate %s DEFERRED w=%d h=%d',
    [GetTickCount64, dbgsName(ACtl.LCLObject), Msg.Width, Msg.Height]));
  {$ENDIF}
  {$ELSE}
  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(ACtl.LCLObject) then
    writeln(Format('[%d] WindowSizeAllocate %s pre-DeliverMessage Msg=%dx%d LCL=%dx%d',
      [GetTickCount64, dbgsName(ACtl.LCLObject), Msg.Width, Msg.Height,
       ACtl.LCLObject.Width, ACtl.LCLObject.Height]));
  {$ENDIF}
  TGtk3Window(ACtl).FResizeState.InWindowSizeAllocate := True;
  try
    ACtl.DeliverMessage(Msg);
  finally
    TGtk3Window(ACtl).FResizeState.InWindowSizeAllocate := False;
  end;
  {$IFDEF GTK3DEBUGSIZE}
  if Assigned(ACtl.LCLObject) then
    writeln(Format('[%d] WindowSizeAllocate %s post-DeliverMessage Msg=%dx%d LCL=%dx%d',
      [GetTickCount64, dbgsName(ACtl.LCLObject), Msg.Width, Msg.Height,
       ACtl.LCLObject.Width, ACtl.LCLObject.Height]));
  {$ENDIF}
  {$IFDEF GTK3DEBUGSCROLLEDWIN}
  writeln(Format('[%d] WindowSizeAllocate %s DeliverMessage DONE',
    [GetTickCount64, dbgsName(ACtl.LCLObject)]));
  {$ENDIF}
  {$ENDIF GTK3USEDEFERREDRESIZING}
end;

class function TGtk3Window.WindowMapEvent(awidget: PGtkWindow; AEvent: PGdkEventAny; adata: gpointer): gboolean; cdecl;
var
  wx:gint;
  wy:gint;
  w:gint;
  h:gint;
  Alloc:TGtkAllocation;
begin
  if Gtk3IsGtkWindow(aWidget) then
  begin
    gtk_window_get_position(aWidget, @wx, @wy);
    gtk_window_get_size(aWidget, @w, @h);
  end;
  gtk_widget_get_allocation(aWidget, @Alloc);
  //under some window managers there's discrepancy gdk window have it's default gtk size, not lcl one
  //so sends 2 size-allocate events. I've introduced "lcl-window-first-map" gobject data to control
  //if we are out of sync. Alloc contains correct data.
  if not TGtk3Widget(AData).WidgetMapped and ((Alloc.width <> w) or (Alloc.height <> h) or (wx <> Alloc.x) or (wy <> Alloc.y)) then
  begin
    g_object_set_data(aWidget,'lcl-window-first-map', aData);
    TGtk3Window(aData).FFirstMapRect := RectFromGdkRect(Alloc);
  end;
  TGtk3Widget(AData).WidgetMapped := True;
  Result := gtk_false;
end;

class function TGtk3Window.WindowUnMapEvent(awidget: PGtkWindow; AEvent: PGdkEventAny; adata: gpointer): gboolean; cdecl;
begin
  TGtk3Widget(AData).WidgetMapped := False;
  Result := gtk_false;
end;

class function TGtk3Window.WindowMoveEvent(awidget: PGtkWindow; AEvent: PGdkEventConfigure; adata: gpointer): gboolean; cdecl;
var
  MoveMsg: TLMMove;
  X, Y: gint;
begin
  if Gtk3IsGtkWindow(aWidget) then
  begin
    if Gtk3WidgetSet.IsWayland and
      (TGtk3Window(aData).GetWindowState * [GDK_WINDOW_STATE_MAXIMIZED,
        GDK_WINDOW_STATE_FULLSCREEN, GDK_WINDOW_STATE_TILED] <> []) then
    begin
      Result := gtk_false;
      exit;
    end;
    MoveMsg.Result := 0;
    MoveMsg.Msg := LM_MOVE;
    MoveMsg.MoveType := Move_SourceIsInterface;
    if GTK3WidgetSet.IsWayland or not aWidget^.get_mapped then
    begin
      MoveMsg.XPos := SmallInt(AEvent^.x);
      MoveMsg.YPos := SmallInt(AEvent^.y);
    end else
    begin // #42039
      gtk_window_get_position(aWidget, @X, @Y);
      MoveMsg.XPos := SmallInt(X);
      MoveMsg.YPos := SmallInt(Y);
    end;

    with TGtk3Window(aData).FResizeState do
    begin
      if HaveLastMove and (LastMoveX = MoveMsg.XPos) and (LastMoveY = MoveMsg.YPos) then
      begin
        Result := gtk_false;
        exit;
      end;
      HaveLastMove := True;
      LastMoveX := MoveMsg.XPos;
      LastMoveY := MoveMsg.YPos;
    end;

    Result := TGtk3Window(aData).DeliverMessage(MoveMsg) <> 0;
  end else
    Result := gtk_false;
end;

{$IFDEF GTK3USEDEFERREDRESIZING}
class procedure TGtk3Window.WindowSizeAllocateAfter(AWidget: PGtkWidget;
  AGdkRect: PGdkRectangle; Data: gpointer); cdecl;
var
  Clock: PGdkFrameClock;
  Counter, LastCounter, RetryCnt: PtrInt;
begin
  if Data = nil then ;
  if AWidget = nil then
    Exit;
  if AGdkRect = nil then ;
  Clock := gtk_widget_get_frame_clock(AWidget);
  if Assigned(Clock) then
    Counter := PtrInt(gdk_frame_clock_get_frame_counter(Clock))
  else
    Counter := 0;
  LastCounter := PtrInt(g_object_get_data(PGObject(AWidget), 'lcl-wsaa-frame'));
  RetryCnt := PtrInt(g_object_get_data(PGObject(AWidget), 'lcl-wsaa-retry'));
  if Counter <> LastCounter then
  begin
    RetryCnt := 0;
    g_object_set_data(PGObject(AWidget), 'lcl-wsaa-frame', Pointer(Counter));
  end;
  Inc(RetryCnt);
  g_object_set_data(PGObject(AWidget), 'lcl-wsaa-retry', Pointer(RetryCnt));
  if RetryCnt <= 2 then
    Gtk3DrainResizeQueue
  else
    Gtk3ScheduleDrainResizeQueue;
end;
{$ENDIF}

procedure TGtk3Window.ConnectSizeAllocateSignal(ToWidget:PGtkWidget);
begin
  g_signal_connect_data(ToWidget,'size-allocate',TGCallback(@WindowSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(ToWidget,'map-event',TGCallback(@WindowMapEvent), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(ToWidget,'unmap-event',TGCallback(@WindowUnMapEvent), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(ToWidget,'configure-event',TGCallback(@WindowMoveEvent), Self, nil, G_CONNECT_DEFAULT);
  if Assigned(FCentralWidget) then
    g_signal_connect_data(FCentralWidget,'size-allocate',TGCallback(@ScrolledLayoutSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
  {$IFDEF GTK3USEDEFERREDRESIZING}
  g_signal_connect_data(ToWidget,'size-allocate',TGCallback(@WindowSizeAllocateAfter), Self, nil, [G_CONNECT_AFTER]);
  {$ENDIF}
end;

class function TGtk3Window.decoration_flags(Aform: TCustomForm): TGdkWMDecoration;
var
  icns:TBorderIcons;
  bs:TFormBorderStyle;
begin
  Result := [];
  icns:=AForm.BorderIcons;
  if csDesigning in AForm.ComponentState then
    bs := bsSizeable
  else
    bs := AForm.BorderStyle;

  case bs of
  bsSingle: Include(Result, GDK_DECOR_TITLE{GDK_DECOR_BORDER});
  bsDialog:
      Result += [GDK_DECOR_BORDER, GDK_DECOR_TITLE];
  bsSizeable:
    begin
      if biMaximize in icns then
        Include(Result, GDK_DECOR_MAXIMIZE);
      if biMinimize in icns then
        Include(Result, GDK_DECOR_MINIMIZE);
      Result += [GDK_DECOR_BORDER, GDK_DECOR_RESIZEH, GDK_DECOR_TITLE];
    end;
  bsSizeToolWin:
    Result += [GDK_DECOR_BORDER, GDK_DECOR_RESIZEH, GDK_DECOR_TITLE];
  bsToolWindow:
    Include(Result, GDK_DECOR_BORDER);
  bsNone: Result := [];
  end;

  if GDK_DECOR_TITLE in Result then
  if biSystemMenu in icns then
     Include(Result, GDK_DECOR_MENU);
end;

procedure TGtk3Window.DoBeforeLCLPaint;
var
  DC: TGtk3DeviceContext;
  NColor: TColor;
begin
  inherited DoBeforeLCLPaint;
  if FInitialBackground then
  begin
    FInitialBackground := False;
    if Gtk3IsGtkWindow(FWidget) and Gtk3IsGdkWindow(FWidget^.get_window) then
      gdk_window_set_background_pattern(FWidget^.get_window, nil);
  end;
  if not Visible then
    exit;

  DC := TGtk3DeviceContext(Context);

  NColor := LCLObject.Color;
  if (NColor <> clNone) and (NColor <> clDefault) and (NColor <> clForm) then
  begin
    DC.CurrentBrush.Color := ColorToRGB(NColor);
    DC.fillRect(0, 0, LCLObject.Width, LCLObject.Height);
  end;

  if BorderStyle <> bsNone then
  begin
    DC.CurrentPen.Color := ColorToRGB(clBtnShadow); // not sure what color to use here?
    DC.drawRect(0, 0, LCLObject.Width, LCLObject.Height, False, True);
  end;
end;

function TGtk3Window.ShowState(nstate:integer):boolean; // winapi ShowWindow
var
  AState: TGdkWindowState;
begin
  if not Gtk3IsGtkWindow(fWidget) then
  begin
    if nstate = SW_HIDE then
      FWidget^.hide
    else
      FWidget^.show;
    exit(true);
  end;
  case nstate of
    SW_HIDE: PGtkWindow(FWidget)^.hide;
    SW_SHOWNORMAL:
      begin
        AState:=fWidget^.window^.get_state;
        if GDK_WINDOW_STATE_ICONIFIED in AState then
          PgtkWindow(fWidget)^.deiconify
        else if GDK_WINDOW_STATE_MAXIMIZED in AState then
          PgtkWindow(fWidget)^.unmaximize
        else if GDK_WINDOW_STATE_FULLSCREEN in AState then
          PgtkWindow(fWidget)^.unfullscreen
        else if FWaylandIconified then
        begin
          fWidget^.hide;
          fWidget^.show;
          PgtkWindow(fWidget)^.present;
        end else
          PgtkWindow(fWidget)^.show;
        if FWaylandIconified then
        begin
          FWaylandIconified := False;
          if Assigned(LCLObject) and (LCLObject = Application.MainForm) then
            Application.IntfAppRestore;
        end;
      end;
    SW_SHOWMAXIMIZED: PgtkWindow(fWidget)^.maximize;
    SW_MINIMIZE:
      begin
        PgtkWindow(fWidget)^.iconify;
        if Gtk3WidgetSet.IsWayland and fWidget^.get_mapped and
          not FWaylandIconified then
        begin
          FWaylandIconified := True;
          if Assigned(LCLObject) and (LCLObject = Application.MainForm) then
            Application.IntfAppMinimize;
        end;
      end;
    SW_SHOWFULLSCREEN: PgtkWindow(fWidget)^.fullscreen;
  else
    PgtkWindow(fWidget)^.show;
  end;
  Result:=true
end;

procedure TGtk3Window.UpdateWindowFunctions;
var
  LWindow: PGdkWindow;
begin
  if Gtk3IsGtkWindow(Widget) then
  begin
    LWindow := Widget^.window;
    if LWindow <> nil then
    begin
      LWindow^.set_decorations(decoration_flags(TCustomForm(LCLObject)));
      LWindow^.set_functions(GetWindowFunction(TCustomForm(LCLObject))); // required for Fly DM
    end;
  end;
end;

procedure TGtk3Window.UpdateWindowState; // LCL WindowState
const
  ShowCommands: array[TWindowState] of Integer =
      (SW_SHOWNORMAL, SW_MINIMIZE, SW_SHOWMAXIMIZED, SW_SHOWFULLSCREEN);
begin
  ShowState(ShowCommands[TCustomForm(LCLObject).WindowState]);
end;

class procedure TGtk3Window.TrackWindowActivate(AObject: PGObject; APSpec: PGParamSpec; Data: gpointer); cdecl;
var
  IsActive: gboolean;
  MsgActivate: TLMActivate;
  AIsActivated: Boolean;
begin
  g_object_get(AObject, 'is-active', [@IsActive, nil]);
  if IsActive then
    TGtk3Window(Data).FWasActive := True;

  {$IFDEF GTK3DEBUGACTIVATION}
  DebugLn(['[', GetTickCount64, '] TrackWindowActivate: ', TGtk3Window(Data).LCLObject.ClassName,
    ' IsActive=', IsActive,
    ' AppActive=', Application.Active,
    ' Parent=', TGtk3Window(Data).LCLObject.Parent <> nil]);
  {$ENDIF}

  if IsActive and Assigned(Application) and not Application.Terminated then
  begin
    Gtk3StopAppFocusTimer;
    Gtk3WidgetSet.LastFocusIn := TGtk3Window(Data).Widget;
  end;

  FillChar(MsgActivate{%H-}, SizeOf(MsgActivate), #0);
  AIsActivated := TCustomForm(TGtk3Window(Data).LCLObject).Active;
  if (IsActive = AIsActivated) or (TGtk3Window(Data).LCLObject.Parent <> nil) then
    exit;

  MsgActivate.Msg := LM_ACTIVATE;
  if IsActive then
    MsgActivate.Active := WA_ACTIVE
  else
    MsgActivate.Active := WA_INACTIVE;
  MsgActivate.ActiveWindow := HWND(TGtk3Window(Data).LCLObject.Handle);

  if IsActive then
    Include(TGtk3Window(Data).FStateFlags, wwiActivating)
  else
    Include(TGtk3Window(Data).FStateFlags, wwiDeactivating);
  Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel + 1;
  try
    TGtk3Window(Data).DeliverMessage(MsgActivate);
  finally
    Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel - 1;
    if IsActive then
      Exclude(TGtk3Window(Data).FStateFlags, wwiActivating)
    else
      Exclude(TGtk3Window(Data).FStateFlags, wwiDeactivating);
  end;
end;

class function TGtk3Window.WindowFocusIn(AWidget: PGtkWidget; AEvent: PGdkEventFocus; AData: gpointer): gboolean; cdecl;
begin
  Result := gtk_false;
  Gtk3StopAppFocusTimer;
  Gtk3WidgetSet.LastFocusIn := AWidget;
  {$IFDEF GTK3DEBUGACTIVATION}
  DebugLn(['[', GetTickCount64, '] WindowFocusIn: ', TGtk3Window(AData).LCLObject.ClassName,
    ' AppActive=', Assigned(Application) and Application.Active]);
  {$ENDIF}
  if Assigned(Application) and not Application.Terminated and not Application.Active then
  begin
    Application.IntfAppActivate;
    Gtk3WidgetSet.AppRestoreStayOnTopFlags(False);
  end;
end;

class function TGtk3Window.WindowFocusOut(AWidget: PGtkWidget; AEvent: PGdkEventFocus; AData: gpointer): gboolean; cdecl;
var
  I: Integer;
  AForm: TCustomForm;
begin
  Result := gtk_false;
  Gtk3WidgetSet.LastFocusOut := AWidget;
  {$IFDEF GTK3DEBUGACTIVATION}
  DebugLn(['[', GetTickCount64, '] WindowFocusOut: ', TGtk3Window(AData).LCLObject.ClassName,
    ' LastFocusIn=', PtrUInt(Gtk3WidgetSet.LastFocusIn),
    ' LastFocusOut=', PtrUInt(Gtk3WidgetSet.LastFocusOut)]);
  {$ENDIF}
  if Assigned(Application) then
    Application.CancelHint;
  if Assigned(Screen) then
    for I := Screen.CustomFormCount - 1 downto 0 do
    begin
      AForm := Screen.CustomForms[I];
      if AForm.Visible and (AForm is THintWindow) then
        AForm.Hide;
    end;
  if Gtk3WidgetSet.LastFocusOut = Gtk3WidgetSet.LastFocusIn then
    Gtk3StartAppFocusTimer;
end;

class procedure TGtk3Window.WindowHideSignal(AWidget: PGtkWidget; AData: gpointer); cdecl;
var
  TransientFor: PGtkWindow;
begin
  if not (Assigned(Application) and Application.Active) then Exit;
  if Gtk3WidgetSet.AppFocusTimerID <> 0 then Exit;
  if not Gtk3IsGtkWindow(AWidget) then Exit;
  TransientFor := PGtkWindow(AWidget)^.get_transient_for;
  if TransientFor <> nil then
  begin
    {$IFDEF GTK3DEBUGACTIVATION}
    DebugLn(['[', GetTickCount64, '] WindowHideSignal: presetting LastFocusIn to transient parent']);
    {$ENDIF}
    Gtk3WidgetSet.LastFocusIn := PGtkWidget(TransientFor);
    Exit;
  end;
  if Assigned(Application.MainForm) and Application.MainForm.HandleAllocated and
     Application.MainForm.Visible and
     (TGtk3Window(Application.MainForm.Handle).Widget <> AWidget) then
  begin
    {$IFDEF GTK3DEBUGACTIVATION}
    DebugLn(['[', GetTickCount64, '] WindowHideSignal: presetting LastFocusIn to MainForm']);
    {$ENDIF}
    Gtk3WidgetSet.LastFocusIn := TGtk3Window(Application.MainForm.Handle).Widget;
  end;
end;

function TGtk3Window.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AForm: TCustomForm;
  ABorderStyle: TFormBorderStyle;
  decor: TGdkWMDecoration;
  ActiveWin: PGtkWindow;
  ActiveW: TGtk3Widget;
  OtherPopup: Boolean;
begin
  FIcon := nil;
  FFirstMapRect := Rect(0, 0, 0, 0);

  FHasPaint := True;
  FMenuBar := nil;
  AForm := TCustomForm(LCLObject);
  if csDesigning in AForm.ComponentState then
    ABorderStyle := bsSizeable
  else
    ABorderStyle := AForm.BorderStyle;

  if (not Assigned(LCLObject.Parent)) and (not (wtMDIChild in FWidgetType)) then
  begin
    if FWidgetType = [wtHintWindow] then
      Result := TGtkWindow.new(GTK_WINDOW_POPUP)
    else
    // On Wayland GTK_WINDOW_POPUP is a subsurface or an xdg_popup without
    // keyboard focus, so only drop-down forms may use it; other borderless forms
    // are ordinary undecorated toplevels. (#42799)
    if (ABorderStyle = bsNone) and
       ((not Gtk3WidgetSet.IsWayland and (csNoFocus in AForm.ControlStyle)) or
        (Gtk3WidgetSet.IsWayland and IsPopupForm(AForm))) then
    begin
      // Wayland allows only one xdg_popup at a time, parented to the topmost popup;
      // a second calendar/time popup is refused by GDK. Use an ordinary undecorated
      // toplevel then: the old popup closes on deactivation and the new one works.
      OtherPopup := False;
      if Gtk3WidgetSet.IsWayland then
      begin
        ActiveWin := GetActiveGtkWindow;
        if ActiveWin <> nil then
        begin
          ActiveW := Gtk3WidgetFromGtkWidget(PGtkWidget(ActiveWin));
          OtherPopup := (ActiveW <> nil) and (ActiveW.LCLObject is TCustomForm) and
             (TCustomForm(ActiveW.LCLObject) <> AForm) and
             (TCustomForm(ActiveW.LCLObject).BorderStyle = bsNone) and
             TCustomForm(ActiveW.LCLObject).Visible and
             IsPopupForm(TCustomForm(ActiveW.LCLObject));
        end;
      end;
      if OtherPopup then
        Result := TGtkWindow.new(GTK_WINDOW_TOPLEVEL)
      else
      begin
        Result := TGtkWindow.new(GTK_WINDOW_POPUP);
        if not (csNoFocus in AForm.ControlStyle) then
        begin
          PGtkWindow(Result)^.set_accept_focus(True);
          PGtkWindow(Result)^.set_focus_on_map(True);
        end;
      end;
    end else
      Result := TGtkWindow.new(GTK_WINDOW_TOPLEVEL);
    FWidget:=Result;
    FWidget^.set_events(GDK_DEFAULT_EVENTS_MASK);
    Title:=Params.Caption;
    if (FWidgetType = [wtHintWindow]) or
       ((ABorderStyle = bsNone) and
        (Gtk3WidgetSet.IsWayland or (csNoFocus in AForm.ControlStyle))) then
      decor := []
    else
      decor:=decoration_flags(AForm);
    gtk_window_set_decorated(PGtkWindow(Result),(decor <> []));
    if AForm.AlphaBlend then
      gtk_widget_set_opacity(Result, TForm(LCLObject).AlphaBlendValue/255);
    if not gtk_window_get_decorated(PGtkWindow(Result)) then
    begin
      if FWidgetType = [wtHintWindow] then
        gtk_window_set_type_hint(PGtkWindow(Result), GDK_WINDOW_TYPE_HINT_TOOLTIP)
      else
        gtk_window_set_type_hint(PGtkWindow(Result), GDK_WINDOW_TYPE_HINT_NORMAL);
    end;
    if FWidgetType = [wtHintWindow] then
      FWidgetType := [wtWidget, wtLayout, wtScrollingWin, wtScrollingWinControl, wtWindow, wtHintWindow]
    else
      FWidgetType := [wtWidget, wtLayout, wtScrollingWin, wtScrollingWinControl, wtWindow];
  end else
  begin
    if wtMDIChild in FWidgetType then
    begin
      Result := PGtkScrolledWindow(LCLGtkScrolledWindowNew); // PGtkScrolledWindow(TGtkScrolledWindow.new(nil, nil));
      PGtkScrolledWindow(Result)^.set_policy(GTK_POLICY_NEVER, GTK_POLICY_NEVER);
      FWidgetType := [wtWidget, wtLayout, wtScrollingWin, wtScrollingWinControl, wtMDIChild];
    end else
    begin
      Result := TGtkEventBox.new;
      FWidgetType := [wtWidget, wtLayout, wtScrollingWin, wtScrollingWinControl];
    end;
  end;
  if (Params.Caption = '') and (LCLObject is TCustomForm) then
    Text := TCustomForm(LCLObject).Caption
  else
    Text := Params.Caption;

  FBox := TGtkVBox.new(GTK_ORIENTATION_VERTICAL, 0);

  FScrollWin := PGtkScrolledWindow(LCLGtkScrolledWindowNew); //PGtkScrolledWindow(TGtkScrolledWindow.new(nil, nil));
  g_object_set_data(FScrollWin,'lclscrollingwindow',GPointer(1));
  g_object_set_data(PGObject(FScrollWin), 'lclwidget', Self);

  FCentralWidget := PGtkWidget(LCLGtkLayoutNew);
  FScrollWin^.add(FCentralWidget);
  FScrollWin^.show;
  FBox^.pack_end(FScrollWin, True, True, 0);
  FBox^.show;

  FScrollWin^.get_vscrollbar^.set_can_focus(False);
  FScrollWin^.get_hscrollbar^.set_can_focus(False);
  FScrollWin^.set_policy(GTK_POLICY_NEVER, GTK_POLICY_NEVER);
  PGtkContainer(Result)^.add(FBox);

  if Gtk3IsGtkWindow(Result) and (LCLObject.Width > 0) and (LCLObject.Height > 0) then
  begin
    {$IFDEF GTK3DEBUGSIZE}
    DebugLn(Format('TGtk3Window.CreateWidget %s set_default_size(%d, %d) IsWayland=%s',
      [dbgsName(LCLObject), LCLObject.Width, LCLObject.Height,
       BoolToStr(Gtk3WidgetSet.IsWayland, True)]));
    {$ENDIF}
    PGtkWindow(Result)^.set_default_size(LCLObject.Width, LCLObject.Height);
  end;

  g_signal_connect_data(Result,'window-state-event', TGCallback(@WindowStateSignal), Self, nil, G_CONNECT_DEFAULT);

  if Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(Result) then
    g_signal_connect_data(Result, 'map-event', TGCallback(@Gtk3WindowMapCSDHookCB), Self, nil, G_CONNECT_DEFAULT);

  //notify::is-active: dispatches LM_ACTIVATE for form-level activate/deactivate.
  g_signal_connect_data(Result, 'notify::is-active', TGCallback(@TrackWindowActivate), Self, nil, G_CONNECT_DEFAULT);
  //focus-in/out: tracks app-level activation using GTK2-style 50ms timer.
  //Works on both x11 and Wayland.
  g_signal_connect_data(Result, 'focus-in-event', TGCallback(@WindowFocusIn), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'focus-out-event', TGCallback(@WindowFocusOut), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(Result, 'hide', TGCallback(@WindowHideSignal), Self, nil, G_CONNECT_DEFAULT);

  g_object_set(PGObject(FCentralWidget), 'resize-mode', [GTK_RESIZE_QUEUE, nil]);
  gtk_layout_set_size(PGtkLayout(FCentralWidget), 1, 1);

  with PGtkScrolledWindow(FScrollWin)^.get_vadjustment^ do
    LCLVAdj := gtk_adjustment_new(value, lower, upper, step_increment, page_increment, page_size);
  g_object_ref_sink(PGObject(LCLVAdj));
  with PGtkScrolledWindow(FScrollWin)^.get_hadjustment^ do
    LCLHAdj := gtk_adjustment_new(value, lower, upper, step_increment, page_increment, page_size);
  g_object_ref_sink(PGObject(LCLHAdj));

  if (not Assigned(LCLObject.Parent)) and (not (wtMDIChild in FWidgetType)) then
  begin
    // xdg-popup requires transient_for set BEFORE realize so the compositor
    // has a parent surface to anchor the popup to.
    if GTK3WidgetSet.IsWayland and (ABorderStyle = bsNone) and
       not (wtHintWindow in FWidgetType) then
    begin
      // An explicit popup belongs to the form it was opened from, not the active
      // window: a click on a blocked window can activate it, and a recreated popup
      // would anchor there (same as the bsNone branch in ShowHide). (#42799)
      if AForm.PopupMode = pmExplicit then
      begin
        if Assigned(AForm.PopupParent) and AForm.PopupParent.HandleAllocated and
           Gtk3IsGtkWindow(PGtkWindow(TGtk3Widget(AForm.PopupParent.Handle).Widget)) then
          PGtkWindow(Result)^.set_transient_for(Gtk3GetPopupRoot(
            PGtkWindow(TGtk3Widget(AForm.PopupParent.Handle).Widget)));
        // without a usable PopupParent the window stays unparented here;
        // ShowHide sets the transient parent later if it can
      end
      else
        PGtkWindow(Result)^.set_transient_for(Gtk3GetPopupRoot(GetActiveGtkWindow));
    end;
    if (LCLObject.Width > 0) and (LCLObject.Height > 0) then
      PGtkWindow(Result)^.set_default_size(LCLObject.Width, LCLObject.Height);
    gtk_widget_realize(Result);
  end;

  if not (wtHintWindow in FWidgetType) then
  begin
    if (not Assigned(LCLObject.Parent)) and (not (wtMDIChild in FWidgetType)) then
      gdk_window_set_decorations(Result^.window, decor);
    if not (csDesigning in AForm.ComponentState) then
      if AForm.WindowState <> wsNormal then // issue #42025
        UpdateWindowState;
  end;
  Result^.Hide; // issue #41412
end;

function TGtk3Window.EatArrowKeys(const AKey: Word): Boolean;
begin
  Result := False;
end;

function TGtk3Window.GetWindowFunction(AForm: TCustomForm): TGdkWMFunction;
var
  LBorderIcons: TBorderIcons;
  LBorderStyle: TFormBorderStyle;
begin
  if csDesigning in AForm.ComponentState then
    LBorderStyle := bsSizeable
  else
    LBorderStyle := AForm.BorderStyle;

  LBorderIcons := AForm.BorderIcons;
  if not (LBorderStyle in [bsSizeable]) then
    Exclude(LBorderIcons, biMaximize);
  if not (LBorderStyle in [bsSizeable, bsSingle]) then
    Exclude(LBorderIcons, biMinimize);

  Result := [GDK_FUNC_MOVE];
  if (LBorderStyle in [bsNone, bsSizeable, bsSizeToolWin]) then
    Include(Result, GDK_FUNC_RESIZE);
  if biSystemMenu in LBorderIcons then
    Include(Result, GDK_FUNC_CLOSE);
  if biMinimize in LBorderIcons then
    Include(Result, GDK_FUNC_MINIMIZE);
  if biMaximize in LBorderIcons then
    Include(Result, GDK_FUNC_MAXIMIZE);

  if (AForm.Constraints.MinWidth  > 0) and (AForm.Constraints.MinWidth  = AForm.Constraints.MaxWidth) and
     (AForm.Constraints.MinHeight > 0) and (AForm.Constraints.MinHeight = AForm.Constraints.MaxHeight)
  then
    Exclude(Result, GDK_FUNC_RESIZE);
end;

function TGtk3Window.getText: String;
begin
  // query widget
  Result:=Title;
  // return cached
  if Result='' then
    Result := inherited GetText;
end;

procedure TGtk3Window.setText(const AValue: String);
begin
  // set cached text
  inherited SetText(AValue);
  // set widget text
  Title := AValue;
end;

{$IFDEF GTK3DEBUGFORMS}
procedure ChildCallback(Child: PGtkWidget; Data: gpointer); cdecl;
var
  Level: PtrInt;
  S: string;
  I:Integer;
begin
  // Log the child widget type
  S := '';
  Level := PtrInt(Data^);
  for I := 1 to Level - 1 do
    S := S + ' ';
  WriteLn(S + 'Found child widget of type: ', g_type_name(PGObject(Child)^.g_type_instance.g_class^.g_type));
  if Gtk3IsContainer(Child) then
  begin
    inc(Level);
    gtk_container_foreach(PGtkContainer(Child), @ChildCallback, @Level);
  end;
end;
{$ENDIF}

function TGtk3Window.getViewport:PGtkViewport;
var
  W: PGtkWidget;
  {$IFDEF GTK3DEBUGFORMS}
  AInt: PtrInt;
  {$ENDIF}
begin
  W := FScrollWin^.get_child;
  if Gtk3IsViewPort(W) then
    Result := PGtkViewport(W)
  else
    Result := nil;
  {$IFDEF GTK3DEBUGFORMS}
  if Result <> nil then
    writeln('TGtk3Window.GetViewport: result class is ' +g_type_name(PGObject(Result)^.g_type_instance.g_class^.g_type)+ '. Found type=',g_type_name(PGObject(W)^.g_type_instance.g_class^.g_type),' g_type=',PGObject(W)^.g_type_instance.g_class^.g_type,' g_type_is_a=',g_type_is_a(PGObject(W)^.g_type_instance.g_class^.g_type, gtk_viewport_get_type))
  else
  begin
    writeln('TGtk3Window.GetViewport: result is nil, check if we are GtkLayout ? ',Gtk3IsLayout(W));
    if Gtk3IsLayout(W) then
    begin
      AInt := 1;
      gtk_container_foreach(PGtkContainer(W), @ChildCallback, @AInt);
    end;
  end;
  {$ENDIF}
end;

function TGtk3Window.getClientRect: TRect;
var
  Allocation: TGtkAllocation;
  R: TRect;
  w: gint;
  h: gint;
  x: gint;
  y: gint;
  AViewPort: PGtkViewport;
  Bar: PGtkScrollbar;
begin
  AViewPort := PGtkViewPort(FCentralWidget^.get_parent);
  if WidgetMapped and Gtk3IsViewPort(AViewPort) and Gtk3IsGdkWindow(AViewPort^.get_view_window) then
  begin
    //On Wayland CSD the viewport geometry is shrunk by shadow + titlebar.
    //We use LCLObject dimensions instead, which reflect what LCL actually requested.
    if Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(FWidget) and
       not Assigned(LCLObject.Parent) and not (wtHintWindow in FWidgetType) then
    begin
      Result := Rect(0, 0, LCLObject.Width, LCLObject.Height);
      exit;
    end;
    AViewPort^.get_view_window^.get_geometry(@x, @y, @w, @h);
    Result := Rect(0, 0, AViewPort^.get_view_window^.get_width, AViewPort^.get_view_window^.get_height);
    exit;
  end else
  begin
    if not FCentralWidget^.get_realized and not FCentralWidget^.get_mapped then
    begin
      // calculate our own client rect somehow.
      if (LCLObject is TCustomForm) then
      begin
        Allocation.x := LCLObject.Left;
        Allocation.y := LCLObject.Top;
        if Assigned(LCLObject.Parent) or (wtHintWindow in WidgetType) then
        begin
          Allocation.width := LCLObject.Width;
          Allocation.Height := LCLObject.Height;
        end else
        begin
          Allocation.width := LCLObject.Width - 1; // border
          Allocation.Height := LCLObject.Height - 1;
        end;
      end else
      begin
        Allocation.X := -1;
        Allocation.Y := -1;
        Allocation.Width := 1;
        Allocation.Height := 1;
      end;
    end else
    begin
      FCentralWidget^.get_allocation(@Allocation);
      //After reparenting into a realized site, FCentralWidget is realized but
      //not yet size-allocated by a GTK layout pass, allocation is still 1x1.
      //In that case we use LCLObject dimensions which were updated by SetBounds.
      if Assigned(LCLObject.Parent) and (LCLObject is TCustomForm) and
         (Allocation.Height < 2) then
      begin
        Allocation.width := LCLObject.Width;
        Allocation.Height := LCLObject.Height;
      end else
      if Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(FWidget) and
         not Assigned(LCLObject.Parent) and not (wtHintWindow in FWidgetType) and
         (FResizeState.ShadowH > 0) and
         (Allocation.Height < FResizeState.ShadowH) and
         (LCLObject.Width > 0) and (LCLObject.Height > 0) then
      begin
        Allocation.x := 0;
        Allocation.y := 0;
        Allocation.width := LCLObject.Width;
        Allocation.Height := LCLObject.Height;
      end;
    end;
  end;

  with Allocation do
    R := Rect(x, y, width + x, height + y);

  if IsRectEmpty(R) then
    R := Rect(0, 0, 0, 0);

  Result := R;
  Types.OffsetRect(Result, -Result.Left, -Result.Top);

  if GTK3WidgetSet.OverlayScrolling then
  begin
    Bar := getHorizontalScrollbar;
    if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.is_visible then
      Result.Height := Result.Height - Bar^.get_allocated_height;
    Bar := getVerticalScrollbar;
    if (Bar <> nil) and Gtk3IsWidget(Bar) and Bar^.is_visible then
      Result.Width := Result.Width - Bar^.get_allocated_width;
  end;

  {$IF DEFINED(GTK3DEBUGFORMS) OR DEFINED(GTK3DEBUGSIZE)}
  DebugLn(Format('TGtk3Window.getClientRect %s Result=%s LCL=%dx%d Alloc=%dx%d shadow=%dx%d CW(real=%s map=%s)',
    [dbgsName(LCLObject), dbgs(Result),
     LCLObject.Width, LCLObject.Height,
     Allocation.width, Allocation.height,
     FResizeState.ShadowW, FResizeState.ShadowH,
     BoolToStr(FCentralWidget^.get_realized, True),
     BoolToStr(FCentralWidget^.get_mapped, True)]));
  {$ENDIF}
end;

class function TGtk3Window.DeferredResizeCB(data: gpointer): gboolean; cdecl;
{ Idle callback: fires when the GDK event queue is empty - no WM events pending.
  data is the TGtk3Window instance passed from SetBounds. }
var
  AWin: TGtk3Window;
  WinW, WinH, SizeW,SizeH: gint;
  Alloc: TGtkAllocation;
  AFrameClock: PGdkFrameClock;
begin
  Result := gtk_false;
  AWin := TGtk3Window(data);
  AWin.FResizeState.PendingResizeSource := 0;
  if AWin.InUpdate then Exit;
  if not Gtk3IsWidget(AWin.Widget) then
    exit;

  if Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(AWin.Widget) then
  begin
    PGtkWindow(AWin.Widget)^.get_size(@WinW, @WinH);
  end else
  begin
    AWin.Widget^.get_allocation(@Alloc);
    WinW := Alloc.width;
    WinH := Alloc.height;
  end;

  // Skip if the WM has already given us what we want.
  if (AWin.FResizeState.PendingResizeW = WinW) and (AWin.FResizeState.PendingResizeH = WinH) then
  begin
    AWin.FResizeState.LastResizeW := 0;
    AWin.FResizeState.LastResizeH := 0;
    // On X11: get_size() (from ConfigureNotify) may briefly lag behind
    // get_allocation() (from size-allocate). queue_resize + queue_draw force
    // GTK to re-layout from the current allocation so children get the right size.
    if Gtk3IsGtkWindow(AWin.Widget) then
    begin
      if not Gtk3WidgetSet.IsWayland then
      begin
        PGtkWindow(AWin.Widget)^.get_size(@SizeW, @SizeH);
        if (SizeW <> WinW) or (SizeH <> WinH) then
        begin
          PGtkWindow(AWin.Widget)^.queue_resize;
          AFrameClock := AWin.Widget^.get_frame_clock;
          if Assigned(AFrameClock) then
            AFrameClock^.request_phase([GDK_FRAME_CLOCK_PHASE_LAYOUT]);
        end;
      end;
    end;
    Exit;
  end;

  // Skip if we already tried this exact size and the WM bounced it back.
  // Without this guard the cycle: resize(H_lcl) -> WM gives H_wm_min ->
  // WSA -> SetBounds(H_lcl) -> DeferredResizeCB -> resize(H_lcl) -> ...
  if (AWin.FResizeState.LastResizeW = AWin.FResizeState.PendingResizeW) and
     (AWin.FResizeState.LastResizeH = AWin.FResizeState.PendingResizeH) then
    Exit;

  AWin.FResizeState.LastResizeW := AWin.FResizeState.PendingResizeW;
  AWin.FResizeState.LastResizeH := AWin.FResizeState.PendingResizeH;
  if not Gtk3IsGtkWindow(AWin.Widget) then Exit;
  if Gtk3WidgetSet.IsWayland then
    PGtkWindow(AWin.Widget)^.resize(
      AWin.FResizeState.PendingResizeW,
      AWin.FResizeState.PendingResizeH)
  else
    PGtkWindow(AWin.Widget)^.resize(
      AWin.FResizeState.PendingResizeW - AWin.FResizeState.ShadowW,
      AWin.FResizeState.PendingResizeH - AWin.FResizeState.ShadowH);
  AFrameClock := AWin.Widget^.get_frame_clock;
  if Assigned(AFrameClock) then
    AFrameClock^.request_phase([GDK_FRAME_CLOCK_PHASE_LAYOUT]);
end;

procedure TGtk3Window.SetBounds(ALeft,ATop,AWidth,AHeight:integer);
var
  ARect: TGdkRectangle;
  Geometry: TGdkGeometry;
  AHints: TGdkWindowHints;
  AFixedWidthHeight, AIsWayland: Boolean;
  AForm: TCustomForm;
  Alloc:TGtkAllocation;
  x, y: gint;
  WSAInterval: Int64;
  MenuH: gint;
  AShadowW, AShadowH: gint;
begin
  AForm := TCustomForm(LCLObject);
  AFixedWidthHeight := False;
  BeginUpdate;
  MenuH := 0;
  if Gtk3IsGtkWindow(fWidget) and
     not Assigned(AForm.Parent) and (AForm.FormStyle <> fsMDIChild) then
    MenuH := GetMenuBarHeight;
  if MenuH > 0 then
    Inc(AHeight, MenuH);
  ARect.x := ALeft;
  ARect.y := ATop;
  ARect.width := AWidth;
  ARect.Height := AHeight;
  AIsWayland := Gtk3WidgetSet.IsWayland;
  AShadowW := FResizeState.ShadowW;
  AShadowH := FResizeState.ShadowH;
  if AIsWayland and Gtk3IsGtkWindow(fWidget) and
    (GetWindowState * [GDK_WINDOW_STATE_MAXIMIZED, GDK_WINDOW_STATE_FULLSCREEN,
      GDK_WINDOW_STATE_TILED] <> []) then
  begin
    AShadowW := 0;
    AShadowH := 0;
  end;
  try
    Widget^.get_allocation(@Alloc);
    {$IF DEFINED(GTK3DEBUGFORMS) OR DEFINED(GTK3DEBUGSIZE)}
    with Alloc do
      DebugLn(Format('TGtk3Window.setBounds %s (%d, %d, %d, %d) alloc x %d y %d w %d h %d  realized=%s mapped=%s visible=%s WMap=%s',
        [dbgsName(LCLObject), ALeft, ATop, AWidth, AHeight, x, y, width, height,
         BoolToStr(Widget^.get_realized, True),
         BoolToStr(Widget^.get_mapped, True),
         BoolToStr(Widget^.get_visible, True),
         BoolToStr(WidgetMapped, True)]));
    {$ENDIF}
    if (AWidth <= 1) and (AHeight <= 1) and Gtk3IsGtkWindow(fWidget) and
       not Widget^.get_visible and not Widget^.get_mapped then
    begin
      {$IF DEFINED(GTK3DEBUGFORMS) OR DEFINED(GTK3DEBUGSIZE)}
      DebugLn(Format('TGtk3Window.setBounds %s degenerate %dx%d on hidden window',
        [dbgsName(LCLObject), AWidth, AHeight]));
      {$ENDIF}
    end;
    if not Gtk3IsGtkWindow(fWidget) then
    begin
      Widget^.set_size_request(AWidth, AHeight);
      Move(ALeft, ATop);
      if (csDesigning in LCLObject.ComponentState) then
        LCLObject.InvalidateClientRectCache(False);
    end;

    if not ((AForm.BorderStyle = bsNone) and Gtk3IsGtkWindow(fWidget) and
      not (csDesigning in AForm.ComponentState) and Widget^.get_realized) then
      if Gtk3IsGtkWindow(fWidget) or ((ARect.width >= 2) and (ARect.height >= 2)) then
      begin
        if AIsWayland and Gtk3IsGtkWindow(fWidget) then
        begin
          ARect.width := ARect.width + AShadowW;
          ARect.height := ARect.height + AShadowH;
        end;
        Widget^.size_allocate(@ARect);
      end;
    if not Gtk3IsGtkWindow(fWidget) and Assigned(AForm.Parent) and
      not (csDesigning in AForm.ComponentState) and
      (Widget^.get_allocated_width = AWidth) and
      (Widget^.get_allocated_height = AHeight) and
      AForm.ClientRectNeedsInterfaceUpdate then
      AForm.InvalidateClientRectCache(False);
    if Gtk3IsGtkWindow(fWidget)
        and not (csDesigning in AForm.ComponentState) {and (AForm.Parent = nil) and (AForm.ParentWindow = 0)} then
    begin
      AFixedWidthHeight := (AForm.BorderStyle in [bsDialog, bsSingle, bsToolWindow]);
      with Geometry do
      begin
        if not AFixedWidthHeight and (AForm.Constraints.MinWidth > 0) then
          min_width := AForm.Constraints.MinWidth + AShadowW
        else if AFixedWidthHeight then
          min_width := AForm.Width
        else
          min_width := 1;
        if not AFixedWidthHeight and (AForm.Constraints.MaxWidth > 0) then
          max_width := AForm.Constraints.MaxWidth + AShadowW
        else if AFixedWidthHeight then
          max_width := AForm.Width
        else
          max_width := 32767;
        if not AFixedWidthHeight and (AForm.Constraints.MinHeight > 0) then
          min_height := AForm.Constraints.MinHeight + AShadowH + MenuH
        else if AFixedWidthHeight then
          min_height := AForm.Height + MenuH
        else
          min_height := 1;
        if not AFixedWidthHeight and (AForm.Constraints.MaxHeight > 0) then
          max_height := AForm.Constraints.MaxHeight + AShadowH + MenuH
        else if AFixedWidthHeight then
          max_height := AForm.Height + MenuH
        else
          max_height := 32767;

        base_width := AForm.Width;
        base_height := AForm.Height + MenuH;
        width_inc := 1;
        height_inc := 1;
        min_aspect := 0;
        max_aspect := 1;
        win_gravity := PGtkWindow(Widget)^.get_gravity;
      end;

      if AFixedWidthHeight and not AIsWayland then
        PGtkWindow(Widget)^.set_geometry_hints(nil, @Geometry,
          [GDK_HINT_POS, GDK_HINT_MIN_SIZE, GDK_HINT_MAX_SIZE])

      else
      begin
        if AForm.BorderStyle <> bsNone then
        begin
          AHints := [GDK_HINT_POS];
          if (AForm.Constraints.MinHeight > 0) or (AForm.Constraints.MinWidth > 0) then
            Include(AHints, GDK_HINT_MIN_SIZE);
          if (AForm.Constraints.MaxHeight > 0) or (AForm.Constraints.MaxWidth > 0) then
            Include(AHints, GDK_HINT_MAX_SIZE);

          PGtkWindow(Widget)^.set_geometry_hints(nil, @Geometry, AHints);
        end;
      end;
    end;

    if Gtk3IsGtkWindow(FWidget) then
    begin
      if (AForm.BorderStyle = bsNone) and not (csDesigning in AForm.ComponentState) and
        Widget^.get_realized then
      begin
        Widget^.size_allocate(@ARect);
        if (AWidth > 0) and (AHeight > 0) then
        begin
          Widget^.set_size_request(AWidth, AHeight);
          FillChar(Geometry{%H-}, SizeOf(Geometry), 0);
          Geometry.min_width := AWidth;
          Geometry.max_width := AWidth;
          Geometry.min_height := AHeight;
          Geometry.max_height := AHeight;
          PGtkWindow(Widget)^.set_geometry_hints(nil, @Geometry,
            [GDK_HINT_MIN_SIZE, GDK_HINT_MAX_SIZE]);
        end;
        Widget^.window^.move_resize(ALeft, ATop, AWidth, AHeight);
        gdk_display_flush(gdk_window_get_display(Widget^.window));
        Exit;
      end;
      PGtkWindow(Widget)^.set_resizable(true);
      if not AFixedWidthHeight and
         (AForm.Constraints.MinWidth = 0) and (AForm.Constraints.MaxWidth = 0) and
         (AForm.Constraints.MinHeight = 0) and (AForm.Constraints.MaxHeight = 0) then
      begin
        FillChar(Geometry, SizeOf(Geometry), 0);
        Geometry.min_width := 1;
        Geometry.min_height := 1;
        PGtkWindow(Widget)^.set_geometry_hints(nil, @Geometry, [GDK_HINT_MIN_SIZE]);
        {$IFDEF GTK3DEBUGSIZE}
        writeln(Format('SetBounds geom-hints min 1x1 for %s (no constraints)',
          [dbgsName(LCLObject)]));
        {$ENDIF}
      end;
      {$IF DEFINED(GTK3DEBUGCORE) OR DEFINED(GTK3DEBUGSIZE)}
      writeln('Window ',dbgsName(LCLObject),' move/size ',dbgs(Bounds(ALeft, ATop, AWidth, AHeight)));
      {$ENDIF}
      if FResizeState.InWindowSizeAllocate then
      begin
        // Inside WindowSizeAllocate: decide defer vs sync based on drag speed.
        // WSAInterval = time between the two most recent WSA calls (ms).
        // During active mouse drag on X11: ConfigureNotify fires per mouse move,
        // so WSA fires every 16-33ms => interval < 50ms => defer.
        // Re-entrant WSA from our own move() => check_resize: interval ≈ 0ms
        // => also defers => breaks the CONFIGURE SEND=1 storm after one level.
        // Form show / programmatic / slow drag: large interval => sync directly.
        // Wayland: always defer (move() is compositor no-op but resize() async
        // without defer causes slow compositor-roundtrip loop).
        WSAInterval := FResizeState.LastWSATime - FResizeState.PrevWSATime;
        if AIsWayland or
           (Gtk3IsPointerButtonDown(Widget) and (WSAInterval < 50)) then
        begin
          // Defer: user is drag-resizing fast (X11), or Wayland path.
          if (FResizeState.PendingResizeW <> AWidth) or (FResizeState.PendingResizeH <> AHeight) then
          begin
            FResizeState.LastResizeW := 0;
            FResizeState.LastResizeH := 0;
          end;
          FResizeState.PendingResizeW := AWidth;
          FResizeState.PendingResizeH := AHeight;
          PGtkWindow(Widget)^.queue_resize;
          {$IF DEFINED(GTK3DEBUGSCROLLEDWIN) OR DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGDEFERREDRESIZE)}
          writeln(Format('SetBounds DIRECT ADD DeferredResizeCB: %dx%d InWSA=False GTC64=%d WAYLAND=%s',
            [AWidth, AHeight, GetTickCount64, BoolToStr(Gtk3WIdgetSet.IsWayland, True)]));
          {$ENDIF}

          if not AIsWayland and (FResizeState.PendingResizeSource = 0) then
            FResizeState.PendingResizeSource := g_idle_add(@TGtk3Window.DeferredResizeCB, Self);
        end else
        begin
          {$IF DEFINED(GTK3DEBUGSCROLLEDWIN) OR DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGDEFERREDRESIZE)}
          writeln(Format('SetBounds DIRECT DRAG STOPPED: %dx%d InWSA=False GTC64=%d',
            [AWidth, AHeight, GetTickCount64]));
          {$ENDIF}
          // Sync: slow/stopped drag, form show, or programmatic resize.
          // Safe here: large WSA interval means no rapid re-entrance expected.
          // If move() does trigger re-entrant WSA, its interval ~ 0ms => defers.
          PGtkWindow(Widget)^.resize(AWidth, AHeight);
          x := 0;
          y := 0;
          if not PGtkWindow(Widget)^.get_decorated and (PGtkWindow(Widget)^.transient_for <> nil) then
            Gtk3SafeWindowOrigin(PGtkWindow(Widget)^.transient_for^.window, @x, @y);
          PGtkWindow(Widget)^.move(ALeft + x, ATop + y);
        end;
      end else
      begin
        {$IF DEFINED(GTK3DEBUGSCROLLEDWIN) OR DEFINED(GTK3DEBUGSIZE) OR DEFINED(GTK3DEBUGDEFERREDRESIZE)}
        writeln(Format('SetBounds DIRECT: %dx%d InWSA=False GTC64=%d shadow=%dx%d',
          [AWidth, AHeight, GetTickCount64,
           FResizeState.ShadowW, FResizeState.ShadowH]));
        {$ENDIF}
        if (AWidth > 1) and (AHeight > 1) then
          PGtkWindow(Widget)^.set_default_size(AWidth, AHeight);
        if AIsWayland then
          PGtkWindow(Widget)^.resize(AWidth, AHeight)
        else
          PGtkWindow(Widget)^.resize(
            AWidth - FResizeState.ShadowW,
            AHeight - FResizeState.ShadowH);
        {Must apply transient window origin here. Not sure if this is needed for
         decorated windows, but non decorated with popupparent must align.}
        x := 0;
        y := 0;
        if not PGtkWindow(Widget)^.get_decorated and (PGtkWindow(Widget)^.transient_for <> nil) then
          Gtk3SafeWindowOrigin(PGtkWindow(Widget)^.transient_for^.window, @x, @y);
        PGtkWindow(Widget)^.move(ALeft + x, ATop + y);
      end;
    end;
  finally
    EndUpdate;
  end;
end;

function TGtk3Window.getHorizontalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(FScrollWin^.get_hscrollbar);
end;

function TGtk3Window.getVerticalScrollbar: PGtkScrollbar;
begin
  Result := nil;
  if not IsWidgetOk then
    exit;
  Result := PGtkScrollBar(FScrollWin^.get_vscrollbar);
end;

function TGtk3Window.GetScrolledWindow: PGtkScrolledWindow;
begin
  if IsWidgetOK then
    Result := FScrollWin
  else
    Result := nil;
end;

class procedure TGtk3Window.WaylandPopupSetFocus(AWindow: PGtkWindow;
  AWidget: PGtkWidget; AData: gpointer); cdecl;
var
  AOldWidget: PGtkWidget;
  AFocusEvent: TGdkEvent;
begin
  //used only for wayland, and only if
  if AWindow^.is_active then
    exit;
  if AWindow^.get_window_type <> GTK_WINDOW_POPUP then
    exit;
  if not AWindow^.get_accept_focus then
    exit;

  if AWidget = nil then
    exit;

  AOldWidget := AWindow^.get_focus; //old focus widget, before default handler runs

  //Send focus-out to old widget
  if (AOldWidget <> nil) and (AOldWidget <> AWidget) then
  begin
    FillChar(AFocusEvent{%H-}, SizeOf(AFocusEvent), 0);
    AFocusEvent.focus_change.type_ := GDK_FOCUS_CHANGE;
    AFocusEvent.focus_change.send_event := 1;
    AFocusEvent.focus_change.in_ := 0;
    gtk_widget_send_focus_change(AOldWidget, @AFocusEvent);
  end;

  // Send focus-in to new widget (only if actually changing widget)
  if (AWidget <> nil) and (AWidget <> AOldWidget) then
  begin
    FillChar(AFocusEvent{%H-}, SizeOf(AFocusEvent), 0);
    AFocusEvent.focus_change.type_ := GDK_FOCUS_CHANGE;
    AFocusEvent.focus_change.send_event := 1;
    AFocusEvent.focus_change.in_ := 1;
    gtk_widget_send_focus_change(AWidget, @AFocusEvent);
  end;
end;

class procedure TGtk3Window.WindowRealizeBackground(AWidget: PGtkWidget; AData: gpointer); cdecl;
var
  AWindow: PGdkWindow;
  AColor: TColor;
  ARGBA: TGdkRGBA;
begin
  if (AData = nil) or (TGtk3Window(AData).LCLObject = nil) then
    exit;
  AWindow := AWidget^.get_window;
  if not Gtk3IsGdkWindow(AWindow) then
    exit;
  AColor := TGtk3Window(AData).LCLObject.Color;
  if (AColor = clDefault) or (AColor = clNone) then
    AColor := clForm;
  ARGBA := TColortoTGdkRGBA(ColorToRGB(AColor));
  gdk_window_set_background_rgba(AWindow, @ARGBA);
  TGtk3Window(AData).FInitialBackground := True;
end;

class procedure TGtk3Window.WaylandAnnounceCSD(AWidget: PGtkWidget;
  AData: gpointer); cdecl;
var
  AWindow: PGdkWindow;
begin
  AWindow := AWidget^.get_window;
  if not Gtk3IsGdkWindow(AWindow) then
    exit;
  gdk_wayland_window_announce_csd(AWindow);
end;

procedure TGtk3Window.InitializeWidget;
begin
  inherited InitializeWidget;
  if GTK3WidgetSet.IsWayland and (wtWindow in FWidgetType) then
    g_signal_connect_data(PGtkWidget(FWidget), 'set-focus',
      TGCallback(@WaylandPopupSetFocus), Self, nil, G_CONNECT_DEFAULT);
  if GTK3WidgetSet.IsWayland and (wtWindow in FWidgetType) and
     (LCLObject is TCustomForm) and (TCustomForm(LCLObject).BorderStyle = bsNone) then
  begin
    g_signal_connect_data(PGtkWidget(FWidget), 'realize',
      TGCallback(@WaylandAnnounceCSD), Self, nil, [G_CONNECT_AFTER]);
    if FWidget^.get_realized then
      WaylandAnnounceCSD(PGtkWidget(FWidget), Self);
  end;
  if not GTK3WidgetSet.IsWayland and (wtWindow in FWidgetType) and
    not (wtHintWindow in FWidgetType) and not IsDesigning and
    Gtk3IsGtkWindow(FWidget) and (LCLObject is TCustomForm) and
    (TCustomForm(LCLObject).BorderStyle <> bsNone) then
  begin
    g_signal_connect_data(PGtkWidget(FWidget), 'realize',
      TGCallback(@WindowRealizeBackground), Self, nil, [G_CONNECT_AFTER]);
    if FWidget^.get_realized then
      WindowRealizeBackground(PGtkWidget(FWidget), Self);
  end;
  if not IsDesigning then
  begin
    g_signal_connect_data(gtk_scrolled_window_get_hscrollbar(GetScrolledWindow), 'change-value',
      TGCallback(@RangeChangeValue), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(gtk_scrolled_window_get_vscrollbar(GetScrolledWindow), 'change-value',
      TGCallback(@RangeChangeValue), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(gtk_scrolled_window_get_hscrollbar(GetScrolledWindow), 'event-after',
      TGCallback(@RangeEventAfter), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(gtk_scrolled_window_get_vscrollbar(GetScrolledWindow), 'event-after',
      TGCallback(@RangeEventAfter), Self, nil, G_CONNECT_DEFAULT);

    g_signal_connect_data(PGtkRange(gtk_scrolled_window_get_hscrollbar(GetScrolledWindow)),'value-changed',
      TGCallback(@RangeValueChanged), Self, nil, G_CONNECT_DEFAULT);
    g_signal_connect_data(PGtkRange(gtk_scrolled_window_get_vscrollbar(GetScrolledWindow)),'value-changed',
      TGCallback(@RangeValueChanged), Self, nil, G_CONNECT_DEFAULT);

    UpdateWindowFunctions;
  end;

  if IsMdiForm and (FMDIArea = nil) then
  begin
    FMDIArea := TGtk3MDIArea.Create(LCLObject);
    FMDIArea.Workspace.OnChildActivated := @MDIChildActivated;
    FMDIArea.Workspace.OnChildDeactivated := @MDIChildDeactivated;
    FMDIArea.Workspace.OnChildCloseQuery := @MDIChildCloseQuery;
    FMDIArea.Workspace.OnChildStateChanged := @MDIChildStateChanged;
    FMDIArea.Workspace.OnNoActiveChild := @MDINoActiveChild;
    FMDIArea.Workspace.OwnerForm := LCLObject;
    if FCentralWidget <> nil then
    begin
      gtk_layout_put(PGtkLayout(FCentralWidget), FMDIArea.Widget, 0, 0);
      if (LCLObject.Width > 0) and (LCLObject.Height > 0) then
        PGtkWidget(FMDIArea.Widget)^.set_size_request(
          LCLObject.Width, LCLObject.Height);
      if FScrollWin <> nil then
        g_signal_connect_data(PGObject(FScrollWin), 'size-allocate',
          TGCallback(@MDILayoutSizeAllocate), Self, nil, G_CONNECT_DEFAULT);
    end;
    FWidgetType := FWidgetType + [wtMDIForm];
  end;
end;

class procedure TGtk3Window.MDILayoutSizeAllocate(AWidget: PGtkWidget;
  AAlloc: PGdkRectangle; AData: gpointer); cdecl;
var
  Win: TGtk3Window absolute AData;
  Parent: TWinControl;
  Ctrl: TControl;
  i, TopOff, BottomOff, LeftOff, RightOff: Integer;
  WSX, WSY, WSW, WSH: Integer;
  WS: TGtk3MDIWorkspace;
  Frame: TGtk3MDIChildFrame;
begin
  if (Win = nil) or (Win.FMDIArea = nil) or (Win.LCLObject = nil) then
    exit;

  {Reserve space for sibling LCL controls aligned to the form edges e.g.TStatusBar alBottom, toolbars alTop etc
   The MDI workspace must NOT cover them, minimised children dock to the workspace's bottom and wuld otherwise sit on top of the status bar.
   //TODO: Better idea to do this ?}

  Parent := TWinControl(Win.LCLObject);
  TopOff := 0;
  BottomOff := 0;
  LeftOff := 0;
  RightOff := 0;
  for i := 0 to Parent.ControlCount - 1 do
  begin
    Ctrl := Parent.Controls[i];
    if not Ctrl.Visible then
      continue;
    case Ctrl.Align of
      alTop: Inc(TopOff, Ctrl.Height);
      alBottom: Inc(BottomOff, Ctrl.Height);
      alLeft: Inc(LeftOff, Ctrl.Width);
      alRight: Inc(RightOff, Ctrl.Width);
    end;
  end;

  WSX := LeftOff;
  WSY := TopOff;
  WSW := AAlloc^.width - LeftOff - RightOff;
  WSH := AAlloc^.height - TopOff - BottomOff;

  if WSW < 0 then
    WSW := 0;
  if WSH < 0 then
    WSH := 0;

  if (Win.FMDIArea.FAppliedX = WSX) and (Win.FMDIArea.FAppliedY = WSY)
    and (Win.FMDIArea.FAppliedW = WSW) and (Win.FMDIArea.FAppliedH = WSH) then
      exit;

  Win.FMDIArea.FAppliedX := WSX;
  Win.FMDIArea.FAppliedY := WSY;
  Win.FMDIArea.FAppliedW := WSW;
  Win.FMDIArea.FAppliedH := WSH;

  if Win.FCentralWidget <> nil then
    gtk_layout_move(PGtkLayout(Win.FCentralWidget), Win.FMDIArea.Widget, WSX, WSY);

  PGtkWidget(Win.FMDIArea.Widget)^.set_size_request(WSW, WSH);

  WS := Win.FMDIArea.Workspace;
  if WS <> nil then
  begin
    for i := 0 to WS.Children.Count - 1 do
    begin
      Frame := TGtk3MDIChildFrame(WS.Children[i]);
      if Frame.State = mwsMaximized then
        Frame.RefitMaximized(WSW, WSH);
    end;
    WS.RelayoutMinimized;
  end;
end;

destructor TGtk3Window.Destroy;
var
  NextFocus: PGtkWidget;
  TransientFor: PGtkWindow;
begin
  if (Gtk3WidgetSet.LastFocusIn = FWidget) or (Gtk3WidgetSet.LastFocusOut = FWidget) then
  begin
    if Gtk3WidgetSet.LastFocusOut = FWidget then
      Gtk3WidgetSet.LastFocusOut := nil;
    if Assigned(Application) and Application.Active then
    begin
      NextFocus := nil;
      if Gtk3IsGtkWindow(FWidget) then
        TransientFor := PGtkWindow(FWidget)^.get_transient_for
      else
        TransientFor := nil;
      if TransientFor <> nil then
        NextFocus := PGtkWidget(TransientFor)
      else if Assigned(Application.MainForm) and Application.MainForm.HandleAllocated and
              Application.MainForm.Visible and (Application.MainForm.Handle <> HWND(Self)) then
        NextFocus := TGtk3Window(Application.MainForm.Handle).Widget;
      if NextFocus <> nil then
      begin
        Gtk3StopAppFocusTimer;
        Gtk3WidgetSet.LastFocusIn := NextFocus;
      end else
      begin
        if Gtk3WidgetSet.LastFocusIn = FWidget then
          Gtk3WidgetSet.LastFocusIn := nil;
        if Gtk3WidgetSet.AppFocusTimerID = 0 then
          Gtk3WidgetSet.AppFocusTimerID := g_timeout_add(50, TGSourceFunc(@Gtk3AppFocusTimerCB), nil);
      end;
    end else
    begin
      if Gtk3WidgetSet.LastFocusIn = FWidget then
        Gtk3WidgetSet.LastFocusIn := nil;
    end;
  end;
  if FResizeState.PendingResizeSource <> 0 then
  begin
    g_source_remove(FResizeState.PendingResizeSource);
    FResizeState.PendingResizeSource := 0;
  end;
  if Gtk3IsGdkPixbuf(FIcon) then
  begin
    FIcon^.unref;
    FIcon := nil;
  end;
  if FMDIArea <> nil then
  begin
    FMDIArea.Free;
    FMDIArea := nil;
  end;
  if IsValidHandle and Gtk3WidgetSet.IsWayland and Gtk3IsGtkWindow(FWidget) and
     (PGtkWindow(FWidget)^.get_window_type = GTK_WINDOW_POPUP) and
     PGtkWindow(FWidget)^.get_accept_focus then
    gtk_grab_remove(PGtkWidget(FWidget));
  inherited Destroy;
end;

procedure TGtk3Window.Activate;
var
  ATime: guint32;
  AList, L: PGList;
  AWin: PGtkWindow;
  PopupActive: Boolean;
  Msg: TLMActivate;
begin
  if not Assigned(LCLObject) then
    exit;
  if Gtk3IsGtkWindow(fWidget) then
  begin
    if Gtk3IsGdkWindow(PGtkWindow(FWidget)^.window) then
    begin
      ATime := gtk_get_current_event_time;
      if ATime = 0 then
        ATime := Gtk3WidgetSet.LastUserEventTime;
      if ATime <> 0 then
      begin
        PGtkWindow(FWidget)^.window^.raise_;
        PGtkWindow(FWidget)^.present_with_time(ATime);
      end else
        PGtkWindow(FWidget)^.activate;

      if Gtk3WidgetSet.IsWayland and (LCLObject is TCustomForm) and
        not TCustomForm(LCLObject).Active and
        not PGtkWindow(FWidget)^.is_active then
      begin
        PopupActive := False;
        AList := gtk_window_list_toplevels;
        L := AList;
        while L <> nil do
        begin
          AWin := PGtkWindow(L^.data);
          if Assigned(AWin) and Gtk3IsGtkWindow(PGtkWidget(AWin)) then
          begin
            if AWin^.is_active then
            begin
              PopupActive := (PGtkWidget(AWin) <> FWidget) and
                (AWin^.get_window_type = GTK_WINDOW_POPUP);
              break;
            end;
          end;
          L := L^.next;
        end;
        if AList <> nil then
          g_list_free(AList);
        if PopupActive then
        begin
          FillChar(Msg{%H-}, SizeOf(Msg), 0);
          Msg.Msg := LM_ACTIVATE;
          Msg.Active := WA_ACTIVE;
          Msg.ActiveWindow := HWND(LCLObject.Handle);
          Include(FStateFlags, wwiActivating);
          Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel + 1;
          try
            DeliverMessage(Msg);
          finally
            Gtk3WidgetSet.MsgActivationLevel := Gtk3WidgetSet.MsgActivationLevel - 1;
            Exclude(FStateFlags, wwiActivating);
          end;
        end;
      end;
    end;
  end;
end;

function TGtk3Window.CloseQuery: Boolean;
var
  Msg : TLMessage;
begin
  {$IFDEF GTK3DEBUGCORE}
    DebugLn('TGtk3Window.CloseQuery');
  {$ENDIF}
  FillChar(Msg{%H-}, SizeOf(Msg), 0);

  Msg.Msg := LM_CLOSEQUERY;

  DeliverMessage(Msg);

  Result := False;
end;

function TGtk3Window.GetWindow: PGdkWindow;
begin
  Result := FWidget^.window;
end;

class function TGtk3Window.MenuBarEnterNotify(AWidget: PGtkWidget;
  AEvent: PGdkEventCrossing; AData: gpointer): gboolean; cdecl;
var
  Win: TGtk3Window;
  CursorHdl: HCURSOR;
begin
  Result := False;
  Win := TGtk3Window(AData);
  if not Win.IsWidgetOk then
    exit;
  CursorHdl := Screen.Cursors[TWinControl(Win.LCLObject).Cursor];
  if (CursorHdl <> 0) and (AEvent^.window <> nil) then
    gdk_window_set_cursor(AEvent^.window,
      PGdkCursor(TGtk3Cursor(CursorHdl).Handle));
end;

function TGtk3Window.GetMenuBarHeight: gint;
var
  MinH, NatH: gint;
  HasMenu: Boolean;
begin
  Result := 0;
  HasMenu := Assigned(FMenuBar) or
    ((LCLObject is TCustomForm) and (TCustomForm(LCLObject).Menu <> nil));
  if not HasMenu then
    exit;
  if Assigned(FMenuBar) then
  begin
    MinH := 0;
    NatH := 0;
    PGtkWidget(FMenuBar)^.get_preferred_height(@MinH, @NatH);
    Result := NatH;
  end;
  if Result <= 0 then
    Result := GetSystemMetrics(SM_CYMENU);
end;

function TGtk3Window.GetMenuBar: PGtkMenuBar;
var
  ABox:PGtkBox;
begin
  if not Assigned(FMenuBar) then
  begin
    FMenuBar := TGtkMenuBar.new; // our menubar (needed for main menu)

    //min width 1 so GTK does not report full menu-item sum as WM min_width
    PGtkWidget(FMenuBar)^.set_size_request(1, GetSystemMetrics(SM_CYMENU));

    g_object_set_data(Widget,'lclmenubar',GPointer(1));
    if not (Assigned(LCLObject) and (csDesigning in LCLObject.ComponentState)
      and Assigned(LCLObject.Parent)) then
    begin
      ABox := PGtkBox(PGtkWindow(Widget)^.get_child);
      ABox^.pack_start(FMenuBar, False, False, 0);
      PGtkWidget(FMenuBar)^.show;
      g_signal_connect_data(PGObject(FMenuBar), 'enter-notify-event',
        TGCallback(@MenuBarEnterNotify), Self, nil, G_CONNECT_DEFAULT);
      if Assigned(LCLObject) and
         Gtk3IsGtkWindow(Widget) and not Assigned(LCLObject.Parent) then
        SetBounds(LCLObject.Left, LCLObject.Top, LCLObject.Width, LCLObject.Height);
    end;
  end;
  Result := FMenuBar;
end;

function TGtk3Window.GetBox: PGtkBox;
begin
  Result := FBox;
end;

function TGtk3Window.GetWindowState: TGdkWindowState;
begin
  Result := [];
  if IsWidgetOK and (FWidget^.get_realized) then
    Result := FWidget^.window^.get_state;
end;

{ TGtk3HintWindow }

function TGtk3HintWindow.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AForm: THintWindow;
begin
  FText := '';
  FHasPaint := True;
  FWidgetType := [wtHintWindow];
  Result := inherited CreateWidget(Params);
end;

{ TGtk3MDIChildWindow }

function TGtk3MDIChildWindow.CreateWidget(const Params: TCreateParams): PGtkWidget;
var
  AForm: TCustomForm;
  Workspace: TGtk3MDIWorkspace;
  InnerForm: PGtkWidget;
begin
  AForm := TCustomForm(LCLObject);
  Workspace := FindMDIParentWorkspace(AForm);
  if Workspace = nil then
  begin
    //No MDI parent yet, so fallback to normal toplevel.
    Result := inherited CreateWidget(Params);
    exit;
  end;
  FWidgetType := FWidgetType + [wtMDIChild];
  InnerForm := inherited CreateWidget(Params);

  if InnerForm <> nil then
    PGtkWidget(InnerForm)^.set_can_focus(False);

  if FScrollWin <> nil then
    PGtkWidget(FScrollWin)^.set_can_focus(False);

  FMDIFrame := Workspace.AddChild(AForm.Caption);
  FMDIFrame.UserData := Self;
  FMDIFrame.SetBorderStyle(AForm.BorderStyle);

  //here we are
  FMDIFrame.AddClientHost(InnerForm);

  AForm.Left := FMDIFrame.GetBounds.Left;
  AForm.Top := FMDIFrame.GetBounds.Top;

  ApplyMDIPosition(AForm);

  Result := FMDIFrame.Frame;
  FWidget := Result;
end;

procedure TGtk3MDIChildWindow.InitializeWidget;
begin
  inherited InitializeWidget;
end;

procedure TGtk3MDIChildWindow.ApplyMDIPosition(AForm: TCustomForm);
var
  WS: TGtkAllocation;
  L, T: Integer;
begin

  if FMDIFrame = nil then
    exit;

  case AForm.Position of
    poDesigned, poDefaultPosOnly:
      FMDIFrame.SetBounds(AForm.Left, AForm.Top, AForm.Width, AForm.Height);
    poScreenCenter, poWorkAreaCenter, poDesktopCenter,
    poMainFormCenter, poOwnerFormCenter:
    begin
      if (FMDIFrame.Workspace = nil) or (FMDIFrame.Workspace.Widget = nil) then
        exit;
      PGtkWidget(FMDIFrame.Workspace.Widget)^.get_allocation(@WS);
      L := (WS.width  - AForm.Width)  div 2;
      T := (WS.height - AForm.Height) div 2;

      if L < 0 then
        L := 0;
      if T < 0 then
        T := 0;

      FMDIFrame.SetBounds(L, T, AForm.Width, AForm.Height);

      AForm.Left := L;
      AForm.Top := T;

    end;
  end;
end;

procedure TGtk3MDIChildWindow.setText(const AValue: String);
begin
  FText := AValue;
  if FMDIFrame <> nil then
    FMDIFrame.Caption := AValue;
end;

destructor TGtk3MDIChildWindow.Destroy;
var
  WS: TGtk3MDIWorkspace;
begin
  if FMDIFrame <> nil then
  begin
    WS := FMDIFrame.Workspace;
    if WS <> nil then
      WS.RemoveChild(FMDIFrame);
    FMDIFrame := nil;
  end;
  inherited Destroy;
end;

procedure TGtk3MDIChildWindow.SetBounds(ALeft, ATop, AWidth, AHeight: Integer);
begin
  if FMDIFrame <> nil then
    FMDIFrame.SetBounds(ALeft, ATop, AWidth, AHeight)
  else
    inherited SetBounds(ALeft, ATop, AWidth, AHeight);
end;

procedure TGtk3MDIChildWindow.Activate;
begin
  if FMDIFrame <> nil then
    FMDIFrame.BringToFront
  else
    inherited Activate;
end;

{ TGtk3MDIArea }

constructor TGtk3MDIArea.Create(const AMDIForm: TWinControl);
begin
  FWorkspace := TGtk3MDIWorkspace.Create;
  inherited CreateFrom(AMDIForm, FWorkspace.Widget);
  FCentralWidget := FWorkspace.Container;
  FHasPaint := True;
  FWidgetType := [wtWidget, wtLayout, wtScrollingWin];

  FAppliedX := MaxInt;
  FAppliedY := MaxInt;
  FAppliedW := -1;
  FAppliedH := -1;
  LCLIntf.SetProp(HWND(Self), 'lclwidget', Self);
end;

destructor TGtk3MDIArea.Destroy;
begin
  if FWorkspace <> nil then
  begin
    FWorkspace.Free;
    FWorkspace := nil;
  end;
  //already destroyed in FWorkspace destructor, just nil to not propagate dangling pointer forward.
  FWidget := nil;
  FCentralWidget := nil;
  FOwnWidget := False;
  inherited Destroy;
end;

function TGtk3MDIArea.getClientRect: TRect;
var
  Alloc: TGtkAllocation;
begin
  if FCentralWidget <> nil then
  begin
    PGtkWidget(FCentralWidget)^.get_allocation(@Alloc);
    Result := Rect(0, 0, Alloc.width, Alloc.height);
  end else
  if FWidget <> nil then
  begin
    PGtkWidget(FWidget)^.get_allocation(@Alloc);
    Result := Rect(0, 0, Alloc.width, Alloc.height);
  end else
    Result := Rect(0, 0, 0, 0);
end;

{ TGtk3Dialog }

procedure TGtk3Dialog.SetCallbacks;
begin
  // common callbacks for all kind of dialogs
  g_signal_connect_data(fWidget,
    'destroy', TGCallback(@TGtk3Dialog.DestroyCB), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(fWidget,
    'delete-event', TGCallback(@TGtk3Dialog.CloseQueryCB), Self, nil, G_CONNECT_DEFAULT);

  g_signal_connect_data(fWidget,
    'response', TGCallback(@Tgtk3DIalog.ResponseCB), Self, nil, G_CONNECT_DEFAULT);

  g_signal_connect_data(fWidget,
    'close', TGCallback(@Tgtk3DIalog.CloseCB), Self, nil, G_CONNECT_DEFAULT);

  g_signal_connect_data(fWidget,
    'realize', TGCallback(@Tgtk3Dialog.RealizeCB), Self, nil, G_CONNECT_DEFAULT);
end;

class function Tgtk3Dialog.RealizeCB(dlg: TGtk3Dialog): GBoolean; cdecl;
begin
  Result := False;
  if (dlg=nil) then exit;
  // actually key intercepion is not required
  {if dlg.FWidget^.get_has_window and Gtk3IsGdkWindow(dlg.FWidget^.window) then
  begin
    gdk_window_set_events(dlg.FWidget^.window,
      gdk_window_get_events(dlg.FWidget^.window)
        or GDK_KEY_RELEASE_MASK or GDK_KEY_PRESS_MASK);

  end;}

  if (wtDialog in dlg.WidgetType) then
  begin
    if Assigned(dlg.CommonDialog) then
      TCommonDialog(dlg.CommonDialog).DoShow;
  end;
  Result := True;
end;


class function TGtk3Dialog.DestroyCB(dlg:TGtk3Dialog): GBoolean; cdecl;
begin
  Result := True;
//  if (AWidget=nil) then ;
  if not Assigned(dlg) then exit;
  dlg.CommonDialog.UserChoice := mrCancel;
  dlg.CommonDialog.Close;
end;

class function TGtk3Dialog.ResponseCB(response_id:gint; dlg: TGtk3Dialog): GBoolean; cdecl;
begin
  if Assigned(dlg) then
    Result:=dlg.response_handler(TGtkResponseType(response_id))
  else
    Result:= false;
end;

function TGtk3Dialog.response_handler(response_id:TGtkResponseType):boolean;
begin
 (* case response_id of
  GTK_RESPONSE_NONE:;
  GTK_RESPONSE_REJECT: ;
  GTK_RESPONSE_ACCEPT:;
  GTK_RESPONSE_DELETE_EVENT:;
  GTK_RESPONSE_OK:;
  GTK_RESPONSE_CANCEL:;
  GTK_RESPONSE_CLOSE:;
  GTK_RESPONSE_YES:;
  GTK_RESPONSE_NO:;
  GTK_RESPONSE_APPLY:;
  GTK_RESPONSE_HELP:;
  end;*)
  if response_id=GTK_RESPONSE_YES then
  begin
    Self.CommonDialog.UserChoice:=mrYes;
  end else
  if response_id=GTK_RESPONSE_NO then
  begin
    Self.CommonDialog.UserChoice:=mrNo;
  end else
  if response_id=GTK_RESPONSE_OK then
  begin
    Self.CommonDialog.UserChoice:=mrOk;
  end else
  if (response_id=GTK_RESPONSE_CANCEL) or (response_id=GTK_RESPONSE_DELETE_EVENT) or
     (response_id=GTK_RESPONSE_NONE) or (response_id=GTK_RESPONSE_REJECT) then
  begin
    Self.CommonDialog.UserChoice:=mrCancel;
  end else
  if response_id=GTK_RESPONSE_CLOSE then
  begin
    Self.CommonDialog.UserChoice:=mrClose;
  end;
  Result:=false;
end;

function TGtk3Dialog.close_handler(): boolean;
begin
  Result:=false;
end;

class function TGtk3Dialog.CloseCB(dlg: TGtk3Dialog): GBoolean;
  cdecl;
begin
  if Assigned(dlg) then
    Result:=dlg.close_handler()
  else
    Result:= true;
end;

class function TGtk3Dialog.CloseQueryCB(w:PGtkWidget;dlg:TGtk3Dialog): GBoolean;
  cdecl;
var
  theDialog : TCommonDialog;
  CanClose: boolean;
  //AHandle: HWND;
begin
  Result := False; // true = do nothing, false = destroy or hide window
  if (dlg=nil) then exit;
  // data is not the commondialog. Get it manually.
//  AHandle := HwndFromGtkWidget(AWidget);
  if (dlg <> nil) and (wtDialog in TGtk3Widget(dlg).WidgetType) then
  begin
    theDialog := dlg.CommonDialog;
    if theDialog = nil then exit;
    if theDialog.OnCanClose<>nil then
    begin
      CanClose:=True;
      theDialog.DoCanClose(CanClose);
      Result := not CanClose;
    end;
  end;
end;

function TGtk3Dialog.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  FWidgetType := [wtWidget, wtDialog];
  Result := TGtkDialog.new;
  DebugLn('WARNING: TGtk3Dialog.CreateWidget should be used in real dialog constructor .');
end;

procedure TGtk3Dialog.InitializeWidget;
begin
  g_object_set_data(FWidget,'lclwidget', Self);
end;

procedure TGtk3Dialog.CloseDialog;
begin
  if fWidget<>nil then
    fWidget^.destroy_;
end;


{ TGtk3FileDialog }

function TGtk3FileDialog.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  DebugLn('ERROR: TGtk3FileDialog.CreateWidget error.');
  // Result := nil;
  Result := TGtkFileChooserDialog.new;
  // gtk_file_chooser_dialog_new();
end;

constructor TGtk3FileDialog.Create(const ACommonDialog: TCommonDialog);
var
  FileDialog: TFileDialog absolute ACommonDialog;
  Action: TGtkFileChooserAction;
  Button1: String;
  AFileDialog: PGtkFileChooserDialog;
  AParams: TCreateParams;
begin
  inherited Create;
  FOwnWidget := True;
  // Initializes the properties
  FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  FWidgetType := [wtWidget, wtDialog];

  // FHasPaint := False;
  CommonDialog := ACommonDialog;
  Gtk3WidgetSet.AddHandle(Self);
  // Defines an action for the dialog and creates it
  Action := GTK_FILE_CHOOSER_ACTION_OPEN;
  Button1 := GTK_STOCK_OPEN;

  if (FileDialog is TSaveDialog) or (FileDialog is TSavePictureDialog) then
  begin
    Action := GTK_FILE_CHOOSER_ACTION_SAVE;
    Button1 := GTK_STOCK_SAVE;
  end
  else
  if FileDialog is TSelectDirectoryDialog then
    Action := GTK_FILE_CHOOSER_ACTION_SELECT_FOLDER;

  FWidget := gtk_file_chooser_dialog_new(PgChar(FileDialog.Title), nil,
    Action, PChar(GTK_STOCK_CANCEL),
    [GTK_RESPONSE_CANCEL, PChar(Button1), GTK_RESPONSE_OK, nil]);

  AFileDialog := PGtkFileChooserDialog(FWidget);
  if FileDialog is TSaveDialog then
  begin
    gtk_file_chooser_set_do_overwrite_confirmation(PGtkFileChooser(AFileDialog),
      ofOverwritePrompt in TOpenDialog(FileDialog).Options);
  end;

  if FileDialog.InitialDir <> '' then
    gtk_file_chooser_set_current_folder(PGtkFileChooser(AFileDialog), Pgchar(FileDialog.InitialDir));

  if gtk_file_chooser_get_action(PGtkFileChooser(AFileDialog)) in
    [GTK_FILE_CHOOSER_ACTION_SAVE, GTK_FILE_CHOOSER_ACTION_CREATE_FOLDER]
  then
    gtk_file_chooser_set_current_name(PGtkFileChooser(AFileDialog), Pgchar(FileDialog.FileName));

  InitializeWidget;
  // gtk destroys the dialog itself on delete-event (Escape, close button)
  // -> clear FWidget, otherwise DestroyWidget accesses the freed widget
  g_signal_connect_data(FWidget, 'destroy', TGCallback(@DestroyWidgetEvent), Self, nil, G_CONNECT_DEFAULT);
end;

{ TGtk3FontSelectionDialog }

procedure TGtk3FontSelectionDialog.InitializeWidget;
var
  fnt:TFont;
  pch:PgtkFontChooser;
  fontDesc: PPangoFontDescription;
  family: String;
  stretch: TPangoStretch;
  weight: TPangoWeight;
begin
  fWidget:=TGtkFontChooserDialog.new(PChar(CommonDialog.Title),nil);
  fontDesc := TPangoFontDescription.new;
  try
    fnt:=TFontDialog(CommonDialog).Font;
    if fnt.Size = 0 then
      FontDesc^.set_size(10 * PANGO_SCALE)
    else
      FontDesc^.set_size(fnt.Size * PANGO_SCALE);

    family := fnt.Name;
    ExtractPangoFontFaceSuffixes(family, stretch, weight);
    fontDesc^.set_family(PChar(family));

    if (fsBold in fnt.Style) and (weight < PANGO_WEIGHT_SEMIBOLD) then
      // bold is specified by the fsBold flag only
      fontDesc^.set_weight(PANGO_WEIGHT_BOLD)
    else
      fontDesc^.set_weight(weight);

    if fsItalic in fnt.Style then
    begin
      // we need to specify the exact style for the font dialog
      if PangoFontHasItalicFace(fWidget^.get_pango_context, family) then
        fontDesc^.set_style(PANGO_STYLE_ITALIC)
      else
        fontDesc^.set_style(PANGO_STYLE_OBLIQUE);
    end
    else
      fontDesc^.set_style(PANGO_STYLE_NORMAL);

    if (stretch = PANGO_STRETCH_NORMAL) then
      fontDesc^.set_stretch(GetPangoFontDefaultStretch(family))
    else
      fontDesc^.set_stretch(stretch);

    pch:=PGtkFontChooser(fWidget);
    pch^.set_font_desc(fontDesc);
  finally
    fontDesc^.free;
  end;
  inherited InitializeWidget;
end;

function TGtk3FontSelectionDialog.response_handler(resp_id: TGtkResponseType): boolean;
var
  fnt:TFont;
  pch:PgtkFontChooser;
  pfc:PPangoFontFace;
  pfd:PPangoFontDescription;
  fnts:TfontStyles;
  family: Pgchar;
begin
  if resp_id=GTK_RESPONSE_OK then
  begin
    fnt:=TFontDialog(CommonDialog).Font;
    pch:=PGtkFontChooser(fWidget);
    pfc:=pch^.get_font_face();
    if pfc <> nil then
    begin
      pfd:=pfc^.describe;
      { this stuff is implemened in gtk3objects.Tgtk3Font.UpdateLogFont
        so this is backward mapping of properties }

      family := pfd^.get_family();
      fnt.Name:=AppendPangoFontFaceSuffixes(family, pfd^.get_stretch, pfd^.get_weight);
      fnt.Size:=pch^.get_font_size() div PANGO_SCALE;

      fnts:=[];
      if pfd^.get_weight >= PANGO_WEIGHT_SEMIBOLD then
       include(fnts,fsBold);

      // do not differentiate oblique and italic
      if (pfd^.get_style >= PANGO_STYLE_OBLIQUE) then
        include(fnts,fsItalic);
      fnt.Style:=fnts;
      // pango_font_face_describe returns a new description (transfer full)
      pango_font_description_free(pfd);
    end;
  end;
  Result:=inherited response_handler(resp_id);
end;

constructor TGtk3FontSelectionDialog.Create(const ACommonDialog: TCommonDialog);
begin
  inherited Create;
  FOwnWidget := True;
  // Initializes the properties
  FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  FWidgetType := [wtWidget, wtDialog];

  // FHasPaint := False;
  CommonDialog := ACommonDialog;
  Gtk3WidgetSet.AddHandle(Self);
  InitializeWidget;
  Self.SetCallbacks;
end;

{ TGtk3ColorSelectionDialog }

procedure TGtk3ColorSelectionDialog.InitializeWidget;
var
  clr:TColor;
  rgba:TGdkRGBA;
begin
  fWidget := TGtkColorSelectionDialog.new(PChar(Self.CommonDialog.Title));
  clr:=ColorToRgb(TColorDialog(Self.CommonDialog).Color);
  rgba.red:=Red(clr)/255;
  rgba.blue:=Blue(clr)/255;
  rgba.green:=Green(clr)/255;
  rgba.alpha:=(clr shl 24)/255;
  gtk_color_selection_set_current_rgba (
     PgtkColorSelection(PGtkColorSelectionDialog(fWidget)^.color_selection),
     @rgba);
end;

constructor TGtk3ColorSelectionDialog.Create(const ACommonDialog: TCommonDialog
  );
begin
  inherited Create;
  FOwnWidget := True;
  // Initializes the properties
  FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  FWidgetType := [wtWidget, wtDialog];

  // FHasPaint := False;
  CommonDialog := ACommonDialog;
  Gtk3WidgetSet.AddHandle(Self);
  TGtk3Widget(Self).InitializeWidget;
  Self.SetCallbacks;
end;


{ TGtk3newColorSelectionDialog }

procedure TGtk3newColorSelectionDialog.InitializeWidget;
var
  rgba:TGdkRGBA;
  dlg:TColorDialog;
begin
  dlg:=TColorDialog(CommonDialog);
  fWidget:= TGtkColorChooserDialog.new(PChar(Self.CommonDialog.Title), nil);
  self.color_to_rgba(dlg.Color, rgba);
  PGtkColorChooser(fWidget)^.use_alpha:=(cdShowAlphaChannel in dlg.Options);
  if (cdPreventFullOpen in dlg.Options) then // drop basic palette that way
    PGtkColorChooser(fWidget)^.add_palette(GTK_ORIENTATION_HORIZONTAL,9,10,nil);
  PGtkColorChooser(fWidget)^.set_rgba(@rgba);
  inherited;
end;

function TGtk3newColorSelectionDialog.response_handler(resp_id: TGtkResponseType): boolean;
var
  clr:TColor;
  rgba:TGdkRGBA;
begin
  if resp_id=GTK_RESPONSE_OK then
  begin
    PGtkColorChooser(fWidget)^.get_rgba(@rgba);
    clr:=self.rgba_to_color(rgba);
    if not PGtkColorChooser(fWidget)^.use_alpha then
      clr:=clr and $00ffffff;
    TColorDialog(Self.CommonDialog).Color:=clr;
  end;
  Result:=inherited response_handler(resp_id);
end;

constructor TGtk3newColorSelectionDialog.Create(const ACommonDialog: TCommonDialog
  );
begin
  inherited Create;
  FOwnWidget := True;
  // Initializes the properties
  LCLObject := nil;
  FKeysToEat := [VK_TAB, VK_RETURN, VK_ESCAPE];
  FWidgetType := [wtWidget, wtDialog];

  // FHasPaint := False;
  CommonDialog := ACommonDialog;
  Gtk3WidgetSet.AddHandle(Self);
  TGtk3Widget(Self).InitializeWidget;
  Self.SetCallbacks;
end;

class procedure TGtk3newColorSelectionDialog.color_to_rgba(clr: TColor; out
  rgba: TgdkRGBA);
begin
  rgba := TColortoTGdkRGBA(clr);
end;

class function TGtk3newColorSelectionDialog.rgba_to_color(const rgba: TgdkRGBA
  ): TColor;
begin
  Result := TGdkRGBAToTColor(rgba);
end;


{ TGtk3GLArea }

procedure TGtk3GLArea.Update(ARect: PRect);
begin
  if IsWidgetOK then
    PGtkGLArea(Widget)^.queue_render;
end;

function TGtk3GLArea.CreateWidget(const Params: TCreateParams): PGtkWidget;
begin
  FWidgetType := [wtWidget, wtGLArea];
  if IsDesigning then
  begin
    Result := PGtkWidget(TGtkDrawingArea.new);
    FHasPaint := True;
  end
  else
  begin
    Result := TGtkGLArea.new;
    if Assigned(LCLObject) and not (csNoFocus in LCLObject.ControlStyle) then
      Result^.set_can_focus(True);
  end;
end;

{ TGtk3DesignWidget }

procedure TGtk3DesignWidget.BringDesignerToFront;
begin
  {$IFDEF GTK3DEBUGDESIGNER}
  writeln('>BringDesignerToFront ');
  {$ENDIF}
  if Gtk3IsLayout(getContainerWidget) and Gtk3IsGdkWindow(PGtkLayout(getContainerWidget)^.get_bin_window) then
    PGtkLayout(getContainerWidget)^.get_bin_window^.raise_
  else
  if Gtk3IsGdkWindow(getContainerWidget^.window) then
    getContainerWidget^.window^.raise_;
  {$IFDEF GTK3DEBUGDESIGNER}
  writeln('<BringDesignerToFront ');
  {$ENDIF}
end;

procedure TGtk3DesignWidget.ResizeDesigner;
var
  R: TGdkRectangle;
begin
  // Design control must be same as form area,
  gtk_widget_get_allocation(getContainerWidget, @R);
  with R do
  begin
    //gtk_widget_set_allocation(FDesignControl, @R);
    //gtk_widget_queue_resize(FDesignControl);
  end;
end;

class function TGtk3DesignWidget.Gtk3DrawDesignerBg(AWidget: PGtkWidget;
  AContext: Pcairo_t; AData: gpointer): gboolean; cdecl;
var
  This: TGtk3DesignWidget;
  NColor: TColor;
  RGB: LongInt;
  W, H: gint;
begin
  Result := False;
  if AData = nil then exit;
  This := TGtk3DesignWidget(AData);
  if This.LCLObject = nil then
    exit;
  if not This.Visible then
    exit;
  NColor := This.LCLObject.Color;
  if (NColor = clNone) or (NColor = clDefault) or (NColor = clForm) then
    exit;
  RGB := ColorToRGB(NColor);
  W := AWidget^.get_allocated_width;
  H := AWidget^.get_allocated_height;
  cairo_save(AContext);
  cairo_set_source_rgb(AContext, Red(RGB) / 255.0, Green(RGB) / 255.0, Blue(RGB) / 255.0);
  cairo_rectangle(AContext, 0, 0, W, H);
  cairo_fill(AContext);
  cairo_restore(AContext);
end;

class function TGtk3DesignWidget.Gtk3DrawDesigner(AWidget: PGtkWidget; AContext: Pcairo_t; Data: gpointer): gboolean; cdecl;
var
  ARect: TGdkRectangle;
begin
  Result := False;
  if Data <> nil then
  begin
    gdk_cairo_get_clip_rectangle(AContext, @ARect);
    {$IFDEF GTK3DEBUGDESIGNER}
    writeln('>Gtk3DrawDesigner ');
    {$ENDIF}
    Result := TGtk3DesignWidget(Data).GtkEventPaint(AWidget, AContext);
    // workaround for lcl painted widgets until we found why gtk3 sends wrong rect
    // if (TGtk3Widget(Data).FHasPaint) and
    if (ARect.height < (TGtk3DesignWidget(Data).getContainerWidget^.get_allocated_height div 4) ) then
    begin
      {$IFDEF GTK3DEBUGDESIGNER}
      with ARect do
        writeln('Queued new draw for designer ?!? x=',x,' y=',y,' w=',width,' h=',height);
      {$ENDIF}
      //do not queue any draw for now
      //with ARect do
      //  AWidget^.queue_draw_area(x, y , width, height);
    end;
    {$IFDEF GTK3DEBUGDESIGNER}
    writeln('<Gtk3DrawDesigner ');
    {$ENDIF}
  end;
end;

function TGtk3DesignWidget.CreateWidget(const Params: TCreateParams
  ): PGtkWidget;
begin
  Result := inherited CreateWidget(Params);
  gtk_widget_set_has_window(Result, True);
  gtk_widget_set_has_window(GetContainerWidget, True);
end;

function TGtk3DesignWidget.GetContext: HDC;
begin
  if FDesignContext <> 0 then
    Result := FDesignContext
  else
    Result := inherited GetContext;
end;

procedure TGtk3DesignWidget.InitializeWidget;
begin
  inherited InitializeWidget;
  g_signal_handler_disconnect(getContainerWidget, FDrawSignal);
  //connect background draw before, so it won't repaint over forms children.
  g_signal_connect_data(getContainerWidget, 'draw', TGCallback(@TGtk3DesignWidget.Gtk3DrawDesignerBg), Self, nil, G_CONNECT_DEFAULT);
  g_signal_connect_data(getContainerWidget, 'draw', TGCallback(@TGtk3DesignWidget.Gtk3DrawDesigner), Self, nil, [G_CONNECT_AFTER]);
  BringDesignerToFront;
end;

function TGtk3DesignWidget.GtkEventPaint(Sender: PGtkWidget; AContext: Pcairo_t
  ): Boolean; cdecl;
var
  Msg: TLMPaint;
  AStruct: TPaintStruct;
  AClipRect: TGdkRectangle;
  localClip:TRect;
  P: TPoint;
  AScrolledWin: PGtkScrolledWindow;
  HScrollPolicy, VScrollPolicy: TGtkPolicyType;
begin
  Result := gtk_false;

  if not FHasPaint then
    exit;

  FillChar(Msg{%H-}, SizeOf(Msg), #0);

  Msg.Msg := LM_PAINT;

  FillChar(AStruct{%H-}, SizeOf(TPaintStruct), 0);
  Msg.PaintStruct := @AStruct;

  with PaintData do
  begin
    PaintWidget := Sender;
    ClipRegion := nil;
    gdk_cairo_get_clip_rectangle(AContext, @AClipRect);
    localClip:=RectFromGdkRect(AClipRect);
    ClipRect := @localClip;
  end;
  FContext := 0;
  FCairoContext := AContext;
  Msg.DC := BeginPaint(HWND(Self), AStruct);
  FDesignContext := Msg.DC;
  FContext := Msg.DC;
  Msg.PaintStruct^.rcPaint := PaintData.ClipRect^;
  Msg.PaintStruct^.hdc := FDesignContext;

  try
    try
      if wtScrollingWinControl in WidgetType then
      begin
        P := getClientOffset;
        AScrolledWin := TGtk3ScrollingWinControl(Self).GetScrolledWindow;
        AScrolledWin^.get_policy(@HScrollPolicy, @VScrollPolicy);
        if HScrollPolicy < GTK_POLICY_NEVER then
          P.X := P.X + Round(AScrolledWin^.get_hadjustment^.get_value);
        if VScrollPolicy < GTK_POLICY_NEVER then
          P.Y := P.Y + Round(AScrolledWin^.get_vadjustment^.get_value);
        TGtk3DeviceContext(Msg.DC).ScrollbarsOffset := Point(P.X, P.Y);
        cairo_translate(AContext, -P.X, -P.Y);
        // Matches winapi - ACanvas.ClipRect is in logical/content coords.
        inc(localClip.Left,  P.X);
        inc(localClip.Top,   P.Y);
        inc(localClip.Right, P.X);
        inc(localClip.Bottom, P.Y);
        Msg.PaintStruct^.rcPaint := localClip;

      end;

      {$IFDEF GTK3DEBUGDESIGNER}
      writeln('>TGtk3DesignWidget.Paint DC=',dbgHex(Msg.DC),' offset=',dbgs(P),' surface=',cairo_surface_get_type(cairo_get_target(AContext)));
      {$ENDIF}
      LCLObject.WindowProc(TLMessage(Msg));
      if wtScrollingWinControl in WidgetType then
        cairo_translate(AContext, P.X, P.Y);
      {$IFDEF GTK3DEBUGDESIGNER}
      writeln('<TGtk3DesignWidget.Paint');
      {$ENDIF}
    finally
      FCairoContext := nil;
      Fillchar(FPaintData, SizeOf(FPaintData), 0);
      FContext := 0;
      FDesignContext := 0;
      EndPaint(HWND(Self), AStruct);
    end;
  except
    Application.HandleException(nil);
  end;
end;

procedure TGtk3DesignWidget.lowerWidget;
begin
  inherited lowerWidget;
  BringDesignerToFront;
end;

procedure TGtk3DesignWidget.raiseWidget;
begin
  inherited raiseWidget;
  BringDesignerToFront;
end;

end.

