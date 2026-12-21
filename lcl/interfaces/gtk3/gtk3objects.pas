{
 *****************************************************************************
 *                             gtk3objects.pas                               *
 *                             -----------------                             *
 *                                                                           *
 *                                                                           *
 *****************************************************************************

 *****************************************************************************
  This file is part of the Lazarus Component Library (LCL)

  See the file COPYING.modifiedLGPL.txt, included in this distribution,
  for details about the license.
 *****************************************************************************
}
unit Gtk3Objects;

{$mode objfpc}{$H+}
{$i gtk3defines.inc}

interface

uses
  Classes, SysUtils, Types, Math, FPCanvas,
  // LazUtils
  LazUTF8, IntegerList, LazStringUtils, LazTracer, Maps,
  // LCL
  LCLType, LCLProc, Graphics,
  //
  LazGtk3, LazGdk3, LazGObject2, LazGLib2, LazGdkPixbuf2,
  LazPango1, LazPangoCairo1, LazCairo1, gtk3procs, LazLogger;

type
  TGtk3DeviceContext = class;

  { TGtk3Object }

  TGtk3Object = class(TObject)
  private
    FUpdateCount: Integer;
  public
    constructor Create; virtual; overload;
    procedure Release; virtual;
    procedure BeginUpdate; virtual;
    procedure EndUpdate; virtual;
    function InUpdate: Boolean;
  end;

  { TGtk3ContextObject }

  TGtk3ContextObject = class(TGtk3Object)
  private
    FShared: Boolean;
    fContext:TGtk3DeviceContext;
  public
    constructor Create; override;
    destructor Destroy; override;
    function Select(ACtx:TGtk3DeviceContext):TGtk3ContextObject; virtual;
    function Get(szbuf:integer;pbuf:pointer):integer; virtual;abstract;
    property Shared: Boolean read FShared write FShared;
  end;

  { TGtk3Font }

  TGtk3Font = class(TGtk3ContextObject)
  private
    FLayout: PPangoLayout;
    FLogFont: TLogFont;
    FFontName: String;
    FHandle: PPangoFontDescription;
    FInternalLeading: Integer; //pango logical top to ink top offset
    FMetricsHeight: Integer; //tmAscent+tmDescent from pango_context_get_metrics, no line spacing
    FAppliedQuality: Integer;
    FAppliedSerial: guint;
    FTextMetric: TTextMetric;
    FTextMetricSerial: guint;
    FHasTextMetric: Boolean;
  public
    constructor Create(ACairo: Pcairo_t; AWidget: PGtkWidget = nil);
    constructor Create(ALogFont: TLogFont; const ALongFontName: String);
    function Select(ACtx:TGtk3DeviceContext):TGtk3ContextObject; override;
    function Get(szbuf:integer;pbuf:pointer):integer; override;
    destructor Destroy; override;
    procedure UpdateLogFont;
    function IsMonospace: boolean;
    function GetCachedTextMetric(out ATM: TTextMetric): Boolean;
    procedure SetCachedTextMetric(const ATM: TTextMetric);
    property FontName: String read FFontName write FFontName;
    property Handle: PPangoFontDescription read FHandle;
    property Layout: PPangoLayout read FLayout;
    property LogFont: TLogFont read FLogFont;
  end;

  { TGtk3Brush }

  TGtk3Brush = class(TGtk3ContextObject)
  private
    FColor: TColor;
    FStyle: LongWord;
    procedure SetColor(AValue: TColor);
    procedure SetStyle(AStyle:longword);
  public
    brush_pattern:pcairo_pattern_t;
    pat_buf:pdword;
    MonoPattern: Boolean;
    LogBrush: TLogBrush;
    constructor Create; override;
    function Select(ACtx:TGtk3DeviceContext):TGtk3ContextObject; override;
    function Get(szbuf:integer;pbuf:pointer):integer; override;
    destructor Destroy; override;
    procedure UpdatePattern(const aColor: TColorRef);
    procedure SetSharedColor(AValue: TColor);
    property Color: TColor read FColor write SetColor;
    property Context: TGtk3DeviceContext read FContext write FContext;
    property Style: LongWord read FStyle write SetStyle;
  end;

  { TGtk3Pen }

  TGtk3Pen = class(TGtk3ContextObject)
  private
    FCosmetic: Boolean;
    FEndCap: TPenEndCap;
    FJoinStyle: TPenJoinStyle;
    FPenMode: TPenMode;
    FStyle: TFPPenStyle;
    FWidth: Integer;
    FColor: TColor;
    FIsExtPen: Boolean;
    procedure SetColor(AValue: TColor);
    procedure setCosmetic(b: Boolean);
    procedure setWidth(p1: Integer);
  public
    LogPen: TLogPen;
    ExtPenStyle: DWord;
    ExtPenBrush: TLogBrush;
    Dashes: array of DWord;
    constructor Create; override;
    function Select(ACtx:TGtk3DeviceContext):TGtk3ContextObject; override;
    function Get(szbuf:integer;pbuf:pointer):integer; override;
    property Color: TColor read FColor write SetColor;
    property Context: TGtk3DeviceContext read FContext write FContext;

    property Cosmetic: Boolean read FCosmetic write SetCosmetic;
    property EndCap: TPenEndCap read FEndCap write FEndCap;
    property IsExtPen: Boolean read FIsExtPen write FIsExtPen;
    property JoinStyle: TPenJoinStyle read FJoinStyle write FJoinStyle;
    property Mode: TPenMode read FPenMode write FPenMode;
    property Style: TFPPenStyle read FStyle write FStyle;
    property Width: Integer read FWidth write SetWidth;
  end;

  { TGtk3Region }

  TGtk3Region = class(TGtk3ContextObject)
  private
    FHandle: Pcairo_region_t;
  public
    property Handle: Pcairo_region_t read FHandle write FHandle;
    constructor Create({%H-}CreateHandle: Boolean); virtual; overload;
    constructor Create({%H-}CreateHandle: Boolean; X1,Y1,X2,Y2: Integer); virtual; overload;
    constructor Create(X1,Y1,X2,Y2,nW,nH: Integer); virtual; overload;
    constructor CreateEllipse(X1,Y1,X2,Y2: Integer); virtual; overload;
    constructor CreatePolygon(Points: PPoint; NumPts: Integer; FillMode: integer); virtual; overload;
    function Select(ACtx:TGtk3DeviceContext):TGtk3ContextObject; override;
    function Get(szbuf:integer;pbuf:pointer):integer; override;
    destructor Destroy; override;
    function GetExtents: TRect;
    function ContainsRect(ARect: TRect): Boolean;
    function ContainsPoint(APoint: TPoint): Boolean;
  end;

  { TGtk3Image }

  TGtk3Image = class(TGtk3ContextObject)
  private
    FData: PByte;
    FDataOwner: Boolean;
    FHandle: PGdkPixbuf;
    FFormat : Tcairo_format_t;
  public
    constructor Create; override;
    constructor Create(vHandle: PGdkPixbuf); overload;
    constructor Create(AData: PByte; width: Integer; height: Integer; format: Tcairo_format_t; const ADataOwner: Boolean = False); overload;
    constructor Create(AData: PByte; width: Integer; height: Integer; bytesPerLine: Integer; format: Tcairo_format_t; const ADataOwner: Boolean = False); overload;
    function Select(ACtx:TGtk3DeviceContext):TGtk3ContextObject; override;
    function Get(szbuf:integer;pbuf:pointer):integer; override;
    destructor Destroy; override;
    procedure CopyFrom(AImage: PGdkPixbuf; x, y, w, h: integer);
    function height: Integer;
    function width: Integer;
    function depth: Integer;
    function dotsPerMeterX: Integer;
    function dotsPerMeterY: Integer;
    function bits: PByte;
    function numBytes: LongWord;
    function bytesPerLine: Integer;
    property Context: TGtk3DeviceContext read fContext;
    property Data: PByte read FData;
    property Format: Tcairo_format_t read FFormat;
    procedure UpdatePixbufFromSurface;
    property Handle: PGdkPixbuf read FHandle;
  end;

  { TGtk3Cursor }

  TGtk3Cursor = class(TGtk3Object)
  private
    fHandle:PGdkCursor;
  public
    constructor Create(ACur:integer); overload;
    constructor Create(pixbuf:PGdkPixbuf;x,y:gint); overload;
    constructor Create(img:TGtk3Image); overload;
    constructor Create(ACur: TGdkCursorType); overload;
    constructor Create(AHandle: PGdkCursor); overload;
    destructor Destroy; override;
    property Handle:PGdkCursor read fHandle;
  end;

  TCairoLastApplied = (claNone, claPen, claBrush, claFontColor);

  PGtk3DCSavedState = ^TGtk3DCSavedState;
  TGtk3DCSavedState = record
    PenColor: TColor;
    PenWidth: Integer;
    PenStyle: TFPPenStyle;
    PenMode: TPenMode;
    PenCosmetic: Boolean;
    PenEndCap: TPenEndCap;
    PenJoinStyle: TPenJoinStyle;
    PenIsExtPen: Boolean;
    PenLogPen: TLogPen;
    PenExtPenStyle: DWord;
    PenExtPenBrush: TLogBrush;
    PenDashes: array of DWord;
    BrushColor: TColor;
    BrushStyle: LongWord;
    BrushLogBrush: TLogBrush;
    FontObj: TGtk3Font;
    BkColor: TColorRef;
    BkMode: Integer;
    LastApplied: TCairoLastApplied;
    TextColor: TColorRef;
    XorMode: Boolean;
    XorROP: Integer;
    MapMode: Integer;
    WindowExt: TPoint;
    ViewPortExt: TPoint;
    ViewPortOrg: TPoint;
    HasTransf: Boolean;
    Opacity: Byte;
  end;

  //Shape selector for drawArcChordPie / drawArcChordPieAngle
  TGtk3ArcShape = (asArc, asChord, asPie);

  { TGtk3DeviceContext }

  TGtk3DeviceContext = class (TGtk3Object)
  private
    FDCSaveCounter: integer;
    FBkColor:TColorRef;
    FBgBrush: TGtk3Brush; //solid brush created when BkColor is setted up.
    FBrush: TGtk3Brush;
    FFont: TGtk3Font;
    FvImage: TGtk3Image;
    FCanRelease: Boolean;
    FCurrentBrush: TGtk3Brush;
    FCurrentFont: TGtk3Font;
    FCurrentImage: TGtk3Image;
    FCurrentTextColor: TColorRef;
    FCurrentRegion: TGtk3Region;
    FOwnsCairo: Boolean;
    FOwnsSurface: Boolean;
    FBackTarget: PCairo_t;
    FBackOriginX: Integer;
    FBackOriginY: Integer;
    FPen: TGtk3Pen;
    FvClipRect: TRect;
    FCurrentPen: TGtk3Pen;
    FBkMode: integer;
    FCanvasScaleFactor: double;
    FXorMode: boolean;
    FXorROP: Integer;
    FRop2: Integer;
    FXorSnapshot: Pcairo_surface_t;
    FXorRect: TGdkRectangle;
    //Accumulated clip region, mirrors what we set via SetClipRegion/ResetClip.
    //Needed because gdk_cairo_get_clip_rectangle returns only the bounding box,
    //causing ExcludeClipRect accumulation to lose intermediate holes.
    FClipRegion: Pcairo_region_t;
    //Per-save-level stack so cairo_save/cairo_restore keeps FClipRegion in sync.
    FClipStack: TFPList;
    FLastApplied: TCairoLastApplied;
    FSavedStateStack: TFPList;
    FScratchPen: TGtk3Pen;
    FScratchBrush: TGtk3Brush;
    FMapMode: Integer;
    FWindowExt: TPoint;
    FViewPortExt: TPoint;
    FViewPortOrg: TPoint;
    FHasTransf: Boolean;
    FOpacity: Byte;
    function GetBkColor:TColorRef;
    function GetCurrentFont: TGtk3Font;
    function GetOffset: TPoint;
    function GetRasterOp: integer;
    procedure setBrush(AValue: TGtk3Brush);
    procedure setBkColor(AValue: TColorRef);
    procedure SetFont(AValue: TGtk3Font);
    procedure SetOffset(AValue: TPoint);
    procedure setPen(AValue: TGtk3Pen);
    procedure SetRasterOp(AValue: integer);
    procedure SetvImage(AValue: TGtk3Image);
    procedure SetOpacity(AValue: Byte);
    function SX(const x: double): Double;
    function SY(const y: double): Double;
    function SX2(const x: double): Double;
    function SY2(const y: double): Double;
    procedure EnsureDefaultOperator;
    procedure FlushPendingXor;
    procedure ApplyBrush;
    procedure ApplyFont;
    procedure ApplyPen;
    procedure FillAndStroke;
    procedure SetCanvasScaleFactor(const AValue: double);
    procedure SetXorMode(var xorSurface: Pcairo_surface_t; AMap: Tcairo_operator_t); // SetRasterOp
    procedure ApplyXorDrawing(xorSurface: Pcairo_surface_t; AMap: Tcairo_operator_t); // after each paint
    procedure ForgetFont(const AFont: TGtk3Font);
  protected
    FCairo: Pcairo_t;
    FXorCairo: PCairo_t;
    FXorSurface: Pcairo_surface_t;
    FLastPenX, FLastPenY: double;
    property XorMode: boolean read FXorMode write FXorMode;
  public
    CairoSurface: Pcairo_surface_t;
    Parent: PGtkWidget;
    ParentPixmap: PGdkPixbuf;
    Window: PGdkWindow;
    fncOrigin:TPoint; // non-client area offsets surface origin
    ScrollbarsOffset: TPoint; // for scrollingwincontrol and forms.
    WindowOrg: TPoint; // set by SetWindowOrgEx; applied to drawing coords only, NOT to clip regions
    constructor Create(AWidget: PGtkWidget; const APaintEvent: Boolean = False); virtual;
    constructor Create(AWindow: PGdkWindow; const APaintEvent: Boolean); virtual;
    constructor CreateFromCairo(AWidget: PGtkWidget; ACairo: PCairo_t); virtual;
    destructor Destroy; override;
    procedure CreateObjects;
    procedure DeleteObjects;
  public
    procedure ApplyBitBltROP(SrcSurface: Pcairo_surface_t; const ADestRect, ASrcRect: TRect; Rop: DWORD);
    procedure drawPixel(x, y: Integer; AColor: TColor);
    function pcr: Pcairo_t;
    function getPixel(x, y: Integer): TColor;
    procedure drawRect(x1, y1, w, h: Integer; const AFill, ABorder: Boolean);
    procedure drawRoundRect(x, y, w, h, rx, ry: Integer);
    procedure drawText(x, y: Integer; AText: PChar; ALen: Integer; const ABgFilled: boolean);
    procedure ApplyFontQualityToLayout(ALayout: PPangoLayout);
    procedure drawEllipse(x, y, w, h: Integer; AFill, ABorder: Boolean);
    procedure drawSurface(targetRect: PRect; Surface: Pcairo_surface_t; sourceRect: PRect;
      aPixBuf: PGdkPixBuf; mask: PGdkPixBuf; maskRect: PRect);
    procedure drawImage(targetRect: PRect; image: PGdkPixBuf; sourceRect: PRect;
      mask: PGdkPixBuf; maskRect: PRect);
    procedure drawImage1(targetRect: PRect; image: PGdkPixBuf; sourceRect: PRect;
      mask: PGdkPixBuf; maskRect: PRect);
    procedure drawPixmap(p: PPoint; pm: PGdkPixbuf; sr: PRect);
    procedure drawArcChordPie(x1,y1,x2,y2,aSx,aSy,aEx,aEy: Integer; const AShape: TGtk3ArcShape);
    procedure drawArcChordPieAngle(x1,y1,x2,y2,angle1_16,angle2_16: Integer; const AShape: TGtk3ArcShape);
    procedure drawPolyLine(P: PPoint; NumPts: Integer);
    procedure drawPolygon(P: PPoint; NumPts: Integer; FillRule: Integer; AFill,
      ABorder: Boolean);
    procedure drawPolyBezier(P: PPoint; NumPoints: Integer; Filled, Continuous: boolean);
    procedure EllipseArcPath(CX, CY, RX, RY: Double; Angle1, Angle2: Double; Clockwise, Continuous: Boolean);
    procedure eraseRect(ARect: PRect);
    procedure fillRect(ARect: PRect; ABrush: HBRUSH); overload;
    procedure fillRect(x, y, w, h: Integer; ABrush: HBRUSH); overload;
    procedure fillRect(x, y, w, h: Integer); overload;
    function RoundRect(X1, Y1, X2, Y2: Integer; RX, RY: Integer): Boolean;
    function drawFrameControl(arect:TRect;uType,uState:cardinal):boolean;
    function drawFocusRect(const aRect: TRect): boolean;
    function getBpp: integer;
    function getDepth: integer;
    function getDeviceSize: TPoint;
    function LineTo(X, Y: Integer): Boolean;
    function MoveTo(const X, Y: Integer; OldPoint: PPoint): Boolean;
    function SetClipRegion(ARgn: TGtk3Region): Integer;
    procedure SetSourceColor(AColor: TColor);
    procedure SetImage(AImage: TGtk3Image);
    function ResetClip: Integer;
    procedure TranslateCairoToDevice;
    procedure Translate(APoint: TPoint);
    procedure set_antialiasing(aamode:boolean);
    procedure Save;
    procedure Restore;
    property BkMode: integer read FBkMode write FBkMode;
    property Opacity: Byte read FOpacity write SetOpacity;
    property BkColor: TColorRef read GetBkColor write SetBkColor;
    property BgBrush: TGtk3Brush read FBgBrush; {bgBrush is created when SetBk is called, otherwise is nil}
    property CanRelease: Boolean read FCanRelease write FCanRelease;
    property CurrentBrush: TGtk3Brush read FCurrentBrush write FCurrentBrush;
    property CurrentFont: TGtk3Font read GetCurrentFont write FCurrentFont;
    property CurrentImage: TGtk3Image read FCurrentImage write FCurrentImage;
    property CurrentPen: TGtk3Pen read FCurrentPen write FCurrentPen;
    property CurrentRegion: TGtk3Region read FCurrentRegion;
    property CurrentTextColor: TColorRef read FCurrentTextColor write FCurrentTextColor;
    property CanvasScaleFactor: double read FCanvasScaleFactor write SetCanvasScaleFactor;
    property ClipRegion: Pcairo_region_t read FClipRegion;
    property Offset: TPoint read GetOffset write SetOffset;
    property OwnsSurface: Boolean read FOwnsSurface;
    property RasterOp: integer read GetRasterOp write SetRasterOp; //automatically maps cairo_operator_t to winapi ROP.
    property vBrush: TGtk3Brush read FBrush write setBrush;
    property vClipRect: TRect read FvClipRect write FvClipRect;
    property vFont: TGtk3Font read FFont write SetFont;
    property vImage: TGtk3Image read FvImage write SetvImage;
    property vPen: TGtk3Pen read FPen write setPen;
    function LToDX(const x: Integer): Integer;
    function LToDY(const y: Integer): Integer;
    function DToLX(const x: Integer): Integer;
    function DToLY(const y: Integer): Integer;
    property MapMode: Integer read FMapMode write FMapMode;
    property WindowExt: TPoint read FWindowExt write FWindowExt;
    property ViewPortExt: TPoint read FViewPortExt write FViewPortExt;
    property ViewPortOrg: TPoint read FViewPortOrg write FViewPortOrg;
    property HasTransf: Boolean read FHasTransf write FHasTransf;
  end;

function CheckBitmap(const ABitmap: HBITMAP; const AMethodName: String;
  const AParamName: String = ''): Boolean;
procedure Gtk3WordWrap(DC: HDC; AText: PChar;
  MaxWidthInPixel: integer; out Lines: PPChar; out LineCount: integer);

function Gtk3DefaultContext: TGtk3DeviceContext;
function Gtk3ScreenContext: TGtk3DeviceContext;
function Gtk3IsValidGDIObject(const AGDIObj: PtrUInt): Boolean;
function Gtk3IsValidDeviceContext(const ADC: PtrUInt): Boolean;

function ReplaceAmpersandsWithUnderscores(const S: string): string; inline;
function ReplaceUnderscoresWithAmpersands(const S: string): string; inline;

implementation

uses gtk3int, Controls;

const
  PixelOffset = 0.5; // Cairo API needs 0.5 pixel offset to not make blurry lines

var
  FGDIHandles: TMap;
  FDCHandles: TMap;

procedure Gtk3AddDeviceContext(AObject: TObject);
var
  Key: PtrUInt;
begin
  if (AObject = nil) or (FDCHandles = nil) then
    exit;
  Key := PtrUInt(AObject);
  if not FDCHandles.HasId(Key) then
    FDCHandles.Add(Key, AObject);
end;

procedure Gtk3RemoveDeviceContext(AObject: TObject);
var
  Key: PtrUInt;
begin
  if (AObject = nil) or (FDCHandles = nil) then
    exit;
  Key := PtrUInt(AObject);
  if FDCHandles.HasId(Key) then
    FDCHandles.Delete(Key);
end;

function Gtk3IsValidDeviceContext(const ADC: PtrUInt): Boolean;
begin
  Result := (ADC <> 0) and (FDCHandles <> nil) and FDCHandles.HasId(ADC);
end;

procedure Gtk3AddGDIObject(AObject: TObject);
var
  Key: PtrUInt;
begin
  if (AObject = nil) or (FGDIHandles = nil) then
    exit;
  Key := PtrUInt(AObject);
  if not FGDIHandles.HasId(Key) then
    FGDIHandles.Add(Key, AObject);
end;

procedure Gtk3RemoveGDIObject(AObject: TObject);
var
  Key: PtrUInt;
begin
  if (AObject = nil) or (FGDIHandles = nil) then
    exit;
  Key := PtrUInt(AObject);
  if FGDIHandles.HasId(Key) then
    FGDIHandles.Delete(Key);
end;

function Gtk3IsValidGDIObject(const AGDIObj: PtrUInt): Boolean;
begin
  Result := (AGDIObj <> 0) and (FGDIHandles <> nil) and FGDIHandles.HasId(AGDIObj);
end;

const
  Dash_Dash:        array [0..1] of double = (3, 2);              //____ ____
  Dash_Dot:         array [0..1] of double = (1, 2);              //.........
  Dash_DashDot:     array [0..3] of double = (3, 2, 1, 2);        //__ . __ .
  Dash_DashDotDot:  array [0..5] of double = (3, 2, 1, 2, 1, 2);  //__ . . __

var
  FDefaultContext: TGtk3DeviceContext = nil;
  FScreenContext: TGtk3DeviceContext = nil;

  function create_stipple(stipple_data:pbyte;width,height:integer):pcairo_pattern_t;forward;

  const clr_A = $FF008000;// $3093BA52;
  const clr_B = $FFFFFFFF;// $30FFFFFF;

  const
        (* the stipple patten should look like that
         *	    1 1 1 0  0 0 0 1
         *	    1 1 0 0  0 0 1 1
         *	    1 0 0 0  0 1 1 1
         *	    0 0 0 0  1 1 1 1
         *
         *	    0 0 0 1  1 1 1 0
         *	    0 0 1 1  1 1 0 0
         *	    0 1 1 1  1 0 0 0
         *	    1 1 1 1  0 0 0 0
         *)

       stipple_bdiag: array[0..8 * 8-1] of dword = (
            clr_A, clr_A, clr_A, clr_B, clr_B, clr_B, clr_B, clr_A,
            clr_A, clr_A, clr_B, clr_B, clr_B, clr_B, clr_A, clr_A,
            clr_A, clr_B, clr_B, clr_B, clr_B, clr_A, clr_A, clr_A,
            clr_B, clr_B, clr_B, clr_B, clr_A, clr_A, clr_A, clr_A,
            //-----------------------------------------------------
            clr_B, clr_B, clr_B, clr_A, clr_A, clr_A, clr_A, clr_B,
            clr_B, clr_B, clr_A, clr_A, clr_A, clr_A, clr_B, clr_B,
            clr_B, clr_A, clr_A, clr_A, clr_A, clr_B, clr_B, clr_B,
            clr_A, clr_A, clr_A, clr_A, clr_B, clr_B, clr_B, clr_B);

        stipple_fdiag: array[0..8 * 8-1] of dword = (
            clr_A, clr_A, clr_A, clr_A, clr_B, clr_B, clr_B, clr_B,
            clr_B, clr_A, clr_A, clr_A, clr_A, clr_B, clr_B, clr_B,
            clr_B, clr_B, clr_A, clr_A, clr_A, clr_A, clr_B, clr_B,
            clr_B, clr_B, clr_B, clr_A, clr_A, clr_A, clr_A, clr_B,
            //-----------------------------------------------------
            clr_B, clr_B, clr_B, clr_B, clr_A, clr_A, clr_A, clr_A,
            clr_A, clr_B, clr_B, clr_B, clr_B, clr_A, clr_A, clr_A,
            clr_A, clr_A, clr_B, clr_B, clr_B, clr_B, clr_A, clr_A,
            clr_A, clr_A, clr_A, clr_B, clr_B, clr_B, clr_B, clr_A);



       //bsHorizontal
       stipple_horz: array[0..15] of dword = (
          clr_B, clr_B, clr_B, clr_B,
          clr_B, clr_B, clr_B, clr_B,
          clr_B, clr_B, clr_B, clr_B,
          clr_A, clr_A, clr_A, clr_A
       );

       stipple_vert: array[0..15] of dword = (
          clr_A, clr_B, clr_B, clr_B,
          clr_A, clr_B, clr_B, clr_B,
          clr_A, clr_B, clr_B, clr_B,
          clr_A, clr_B, clr_B, clr_B
       );

      (* , bsVertical, bsFDiagonal,
                   bsBDiagonal, bsCross, bsDiagCross, bsImage, bsPattern);*)


       stipple_cross0: array[0..8] of dword = (
          clr_B, clr_A, clr_B,
          clr_A, clr_A, clr_A,
          clr_B, clr_A, clr_B
       );

       stipple_cross1: array[0..63] of dword = (
          clr_B, clr_B, clr_B, clr_A, clr_A, clr_B, clr_B, clr_B,
          clr_B, clr_B, clr_B, clr_A, clr_A, clr_B, clr_B, clr_B,
          clr_B, clr_B, clr_B, clr_A, clr_A, clr_B, clr_B, clr_B,
          clr_A, clr_A, clr_A, clr_A, clr_A, clr_A, clr_A, clr_A,
          clr_A, clr_A, clr_A, clr_A, clr_A, clr_A, clr_A, clr_A,
          clr_B, clr_B, clr_B, clr_A, clr_A, clr_B, clr_B, clr_B,
          clr_B, clr_B, clr_B, clr_A, clr_A, clr_B, clr_B, clr_B,
          clr_B, clr_B, clr_B, clr_A, clr_A, clr_B, clr_B, clr_B
       );

       stipple_dcross0: array[0..8] of dword = (
          clr_A, clr_B, clr_A,
          clr_B, clr_A, clr_B,
          clr_A, clr_B, clr_A
       );

       stipple_dcross: array[0..63] of dword = (
          clr_A, clr_B, clr_B, clr_B, clr_B, clr_B, clr_B, clr_A,
          clr_A, clr_A, clr_B, clr_B, clr_B, clr_B, clr_A, clr_A,
          clr_B, clr_A, clr_A, clr_B, clr_B, clr_A, clr_A, clr_B,
          clr_B, clr_B, clr_A, clr_A, clr_A, clr_A, clr_B, clr_B,
          //----------------------------------------------------
          clr_B, clr_B, clr_B, clr_A, clr_A, clr_B, clr_B, clr_B,
          clr_B, clr_B, clr_A, clr_A, clr_A, clr_A, clr_B, clr_B,
          clr_B, clr_A, clr_A, clr_B, clr_B, clr_A, clr_A, clr_B,
          clr_A, clr_A, clr_B, clr_B, clr_B, clr_B, clr_A, clr_A
       );

function Gtk3DefaultContext: TGtk3DeviceContext;
begin
  if FDefaultContext = nil then
    FDefaultContext := TGtk3DeviceContext.Create(PGtkWidget(nil), False);
  Result := FDefaultContext;
end;

function Gtk3ScreenContext: TGtk3DeviceContext;
begin
  if FScreenContext = nil then
    FScreenContext := TGtk3DeviceContext.Create(gdk_get_default_root_window, False);
  Result := FScreenContext;
end;

{------------------------------------------------------------------------------
  Name:    CheckBitmap
  Params:  Bitmap      - Handle to a bitmap (TGtk3Image)
           AMethodName - Method name
           AParamName  - Param name
  Returns: If the bitmap is valid
 ------------------------------------------------------------------------------}
function CheckBitmap(const ABitmap: HBITMAP; const AMethodName: String;
  const AParamName: String): Boolean;
begin
  Result := TObject(ABitmap) is TGtk3Image;
  if Result then Exit;

  if Pos('.', AMethodName) = 0 then
    DebugLn('Gtk3WidgetSet ' + AMethodName + ' Error - invalid bitmap ' +
      AParamName + ' = ' + DbgS(ABitmap) + '!')
  else
    DebugLn(AMethodName + ' Error - invalid bitmap ' + AParamName + ' = ' +
      DbgS(ABitmap) + '!');
end;

{Map winapi ROP to Tcairo_operator_t}
function MapRasterOpToCairo(AValue: Integer): Tcairo_operator_t;
begin
  case AValue of
    BLACKNESS,
    R2_BLACK:
      Result := CAIRO_OPERATOR_CLEAR;

    SRCCOPY,
    R2_COPYPEN:
      Result := CAIRO_OPERATOR_OVER;

    MERGEPAINT,
    R2_MASKNOTPEN:
      Result := CAIRO_OPERATOR_OUT;

    SRCAND,
    R2_MASKPEN:
      Result := CAIRO_OPERATOR_IN;

    SRCERASE,
    R2_MASKPENNOT:
      Result := CAIRO_OPERATOR_OUT;

    R2_MERGENOTPEN:
      Result := CAIRO_OPERATOR_OVER;

    SRCPAINT,
    R2_MERGEPEN:
      Result := CAIRO_OPERATOR_OVER;

    R2_MERGEPENNOT:
      Result := CAIRO_OPERATOR_OVER;

    R2_NOP:
      Result := CAIRO_OPERATOR_DEST;

    R2_NOT:
      Result := CAIRO_OPERATOR_OUT;

    NOTSRCCOPY,
    R2_NOTCOPYPEN:
      Result := CAIRO_OPERATOR_OVER;

    PATPAINT,
    R2_NOTMASKPEN:
      Result := CAIRO_OPERATOR_XOR;

    NOTSRCERASE,
    R2_NOTMERGEPEN:
      Result := CAIRO_OPERATOR_CLEAR;

    DSTINVERT,
    R2_NOTXORPEN:
      Result := CAIRO_OPERATOR_DIFFERENCE; //Issue #42089

    WHITENESS,
    R2_WHITE:
      Result := CAIRO_OPERATOR_SCREEN;

    SRCINVERT,
    R2_XORPEN:
      Result := CAIRO_OPERATOR_XOR;

  else
    Result := CAIRO_OPERATOR_OVER;
  end;
end;

{Map cairo_operator_t to winapi ROP}
function MapCairoRasterOpToRasterOp(AValue: Tcairo_operator_t): Integer;
begin
  case AValue of
    CAIRO_OPERATOR_CLEAR:
      Result := R2_BLACK;

    CAIRO_OPERATOR_SOURCE:
      Result := R2_COPYPEN;

    CAIRO_OPERATOR_OVER:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_IN:
      Result := R2_MASKPEN;

    CAIRO_OPERATOR_OUT:
      Result := R2_MASKPENNOT;

    CAIRO_OPERATOR_ATOP:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_DEST:
      Result := R2_NOP;

    CAIRO_OPERATOR_DEST_OVER:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_DEST_IN:
      Result := R2_MASKPEN;

    CAIRO_OPERATOR_DEST_OUT:
      Result := R2_MASKPENNOT;

    CAIRO_OPERATOR_DEST_ATOP:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_XOR:
      Result := R2_XORPEN;

    CAIRO_OPERATOR_ADD:
      Result := R2_MERGEPEN; // Similar to add-blend effect

    CAIRO_OPERATOR_SATURATE:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_MULTIPLY:
      Result := R2_MASKPEN;

    CAIRO_OPERATOR_SCREEN:
      Result := R2_WHITE;

    CAIRO_OPERATOR_OVERLAY:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_DARKEN:
      Result := R2_MASKPEN;

    CAIRO_OPERATOR_LIGHTEN:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_COLOR_DODGE:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_COLOR_BURN:
      Result := R2_MASKPEN;

    CAIRO_OPERATOR_HARD_LIGHT:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_SOFT_LIGHT:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_DIFFERENCE:
      Result := R2_NOTXORPEN;

    CAIRO_OPERATOR_EXCLUSION:
      Result := R2_XORPEN;

    CAIRO_OPERATOR_HSL_HUE:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_HSL_SATURATION:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_HSL_COLOR:
      Result := R2_MERGEPEN;

    CAIRO_OPERATOR_HSL_LUMINOSITY:
      Result := R2_MERGEPEN;

  else
    Result := R2_NOP; // Default fallback
  end;
end;

{ TGtk3Cursor }

constructor TGtk3Cursor.Create(ACur:integer);
var gdk_cur: TGdkCursorType;
begin
  inherited Create;
  case ACur of
    crArrow: gdk_cur:=GDK_ARROW;
  else
    gdk_cur:=GDK_ARROW;
  end;

  Fhandle:=TGdkCursor.new_for_display(gdk_display_get_default, gdk_cur);
end;

constructor TGtk3Cursor.Create(pixbuf: PGdkPixbuf; x,y:gint);
begin
  inherited Create;
  FHandle := TGdkCursor.new_from_pixbuf(TGdkDisplay.get_default(),pixbuf,x,y);
end;

constructor TGtk3Cursor.Create(img: TGtk3Image);
begin
  inherited Create;
  FHandle := TGdkCursor.new_from_pixbuf(TGdkDisplay.get_default(),img.Handle, img.Width, img.Height);
end;

constructor TGtk3Cursor.Create(ACur: TGdkCursorType);
begin
  inherited Create;
  FHandle := gdk_cursor_new(ACur);
end;

constructor TGtk3Cursor.Create(AHandle: PGdkCursor);
begin
  inherited Create;
  FHandle := AHandle;
end;

destructor TGtk3Cursor.Destroy;
begin
  if FHandle <> nil then
    FHandle^.unref;
  inherited Destroy;
end;

{ TGtk3ContextObject }

constructor TGtk3ContextObject.Create;
begin
  inherited Create;
  FShared := False;
  Gtk3AddGDIObject(Self);
end;

destructor TGtk3ContextObject.Destroy;
begin
  Gtk3RemoveGDIObject(Self);
  inherited Destroy;
end;

function TGtk3ContextObject.Select(ACtx:TGtk3DeviceContext): TGtk3ContextObject;
begin
  DebugLn('Default context object selected, please implement');
  Result:=nil;
end;

{ TGtk3Region }

constructor TGtk3Region.Create(CreateHandle: Boolean);
begin
  inherited Create;
  FHandle := cairo_region_create;
end;

constructor TGtk3Region.Create(CreateHandle: Boolean; X1, Y1, X2, Y2: Integer);
var
  ARect: Tcairo_rectangle_int_t;
begin
  inherited Create;
  FHandle := nil;
  ARect.x := x1;
  ARect.y := y1;
  ARect.width := x2 - x1;
  ARect.height := y2 - y1;
  FHandle := cairo_region_create_rectangle(@ARect);
end;

constructor TGtk3Region.Create(X1,Y1,X2,Y2,nW,nH: Integer);
// Like CreateEllipse: the rounded rectangle is drawn in the scratch surface's local
// coordinates (0,0 .. W,H) and the resulting region is translated to X1,Y1.
var
  ASurface: pcairo_surface_t;
  cr:Pcairo_t;
  rr:double;
  w,h:integer;
begin
  inherited Create;
  w:=x2-x1;
  h:=y2-y1;
  if (w<=0) or (h<=0) then
  begin
    FHandle := cairo_region_create;
    exit;
  end;
  rr:=nW/2;

  FHandle := nil;
  ASurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, w, h);
  cr:=cairo_create(ASurface);
  try
    cairo_new_path(cr);

    cairo_move_to(cr,0,h-rr);
    cairo_line_to(cr,0,rr);
    cairo_arc(cr,rr, rr, rr, pi, 3*pi/2);
    cairo_line_to(cr,w-rr,0);
    cairo_arc(cr,w - rr, rr, rr, 3*pi/2, 2*pi);
    cairo_line_to(cr,w,h-rr);
    cairo_arc(cr,w - rr, h - rr, rr, 0, pi/2);
    cairo_line_to(cr,rr,h);
    cairo_arc(cr,rr, h - rr, rr, pi/2, pi);

    cairo_close_path(cr);
    cairo_set_source_rgba(cr,1,1,1,1);
    cairo_fill_preserve(cr);

    FHandle := gdk_cairo_region_create_from_surface(ASurface);
    cairo_region_translate(FHandle, x1, y1);
  finally
    cairo_destroy(cr);
    cairo_surface_destroy(ASurface);
  end;
end;

constructor TGtk3Region.CreateEllipse(X1,Y1,X2,Y2: Integer);
// The ellipse is rasterized into a scratch surface that is only W x H pixels, so it
// must be drawn in surface local coordinates (0,0 .. W,H). The region built from the
// surface is then translated to X1,Y1 to give the caller device coordinates. Drawing
// at X1,Y1 instead would put the ellipse outside the scratch surface and the region
// would come out empty.
var
  ASurface: pcairo_surface_t;
  cr:Pcairo_t;
  w,h:integer;
begin
  inherited Create;
  w:=x2-x1;
  h:=y2-y1;
  if (w<=0) or (h<=0) then
  begin
    FHandle := cairo_region_create;
    exit;
  end;

  FHandle := nil;
  ASurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, w, h);
  cr:=cairo_create(ASurface);
  try
    cairo_translate (cr, w / 2.0 + PixelOffset, h / 2.0 + PixelOffset);
    cairo_scale (cr, w / 2.0, h / 2.0);
    cairo_new_path(cr);
    cairo_arc
        (
          (*cr =*) cr,
          (*xc =*) 0,
          (*yc =*) 0,
          (*radius =*) 1,
          (*angle1 =*) 0,
          (*angle2 =*) 2 * Pi
        );
    cairo_close_path(cr);
    cairo_set_source_rgba(cr,1,1,1,1);
    cairo_fill_preserve(cr);

    FHandle := gdk_cairo_region_create_from_surface(ASurface);
    cairo_region_translate(FHandle, x1, y1);
  finally
    cairo_destroy(cr);
    cairo_surface_destroy(ASurface);
  end;
end;

constructor TGtk3Region.CreatePolygon(Points: PPoint; NumPts: Integer;
  FillMode: integer);
// Like CreateEllipse: the polygon is drawn in the scratch surface's local
// coordinates, i.e. moved by -MinX,-MinY, and the resulting region is translated back.
var
  ASurface: pcairo_surface_t;
  cr: Pcairo_t;
  MinX, MinY, MaxX, MaxY, w, h, i: integer;
begin
  inherited Create;
  if (Points=nil) or (NumPts<3) then
  begin
    FHandle := cairo_region_create;
    exit;
  end;
  MinX:=Points[0].X;
  MinY:=Points[0].Y;
  MaxX:=MinX;
  MaxY:=MinY;
  for i:=1 to NumPts-1 do
  begin
    MinX:=Min(MinX,Points[i].X);
    MinY:=Min(MinY,Points[i].Y);
    MaxX:=Max(MaxX,Points[i].X);
    MaxY:=Max(MaxY,Points[i].Y);
  end;
  w:=MaxX-MinX;
  h:=MaxY-MinY;
  if (w<=0) or (h<=0) then
  begin
    FHandle := cairo_region_create;
    exit;
  end;

  FHandle := nil;
  ASurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, w, h);
  cr:=cairo_create(ASurface);
  try
    if FillMode=WINDING then
      cairo_set_fill_rule(cr,CAIRO_FILL_RULE_WINDING)
    else
      cairo_set_fill_rule(cr,CAIRO_FILL_RULE_EVEN_ODD);
    cairo_new_path(cr);
    cairo_move_to(cr,Points[0].X-MinX,Points[0].Y-MinY);
    for i:=1 to NumPts-1 do
      cairo_line_to(cr,Points[i].X-MinX,Points[i].Y-MinY);
    cairo_close_path(cr);
    cairo_set_source_rgba(cr,1,1,1,1);
    cairo_fill(cr);

    FHandle := gdk_cairo_region_create_from_surface(ASurface);
    cairo_region_translate(FHandle, MinX, MinY);
  finally
    cairo_destroy(cr);
    cairo_surface_destroy(ASurface);
  end;
end;

function TGtk3Region.Select(ACtx: TGtk3DeviceContext): TGtk3ContextObject;
begin
  fContext:=ACtx;
  if not Assigned(fContext) then exit(nil);
  fContext.setClipRegion(Self);
  Result:=Self;
end;

function TGtk3Region.Get(szbuf: integer; pbuf: pointer): integer;
begin
  Result:=0;
end;

destructor TGtk3Region.Destroy;
begin
  if Assigned(FHandle) then
  begin
    cairo_region_destroy(FHandle);
    FHandle := nil;
  end;
  inherited Destroy;
end;

function TGtk3Region.GetExtents: TRect;
var
  ARect: Tcairo_rectangle_int_t;
begin
  Result := Rect(0, 0, 0, 0);
  if Assigned(FHandle) then
  begin
    cairo_region_get_extents(FHandle, @ARect);
    Result.Left := ARect.x;
    Result.Top := ARect.y;
    Result.Right := ARect.width + ARect.x;
    Result.Bottom := ARect.height + ARect.y;
  end;
end;

function TGtk3Region.ContainsRect(ARect: TRect): Boolean;
var
  ACairoRect: Tcairo_rectangle_int_t;
begin
  with ACairoRect do
  begin
    x := ARect.Left;
    y := ARect.Top;
    width := ARect.Right - ARect.Left;
    height := ARect.Bottom - ARect.Top;
  end;
  Result := cairo_region_contains_rectangle(FHandle, @ACairoRect) <> CAIRO_REGION_OVERLAP_OUT;
end;

function TGtk3Region.ContainsPoint(APoint: TPoint): Boolean;
begin
  Result := cairo_region_contains_point(FHandle, APoint.x, APoint.y);
end;

{ TGtk3Font }

procedure TGtk3Font.UpdateLogFont;
var
  sz:integer;
  members:TPangoFontMask;
  AStyle: TPangoStyle;
  AGravity: TPangoGravity;
  stretch: TPangoStretch;
  weight: TPangoWeight;
  AFamily: PChar;
  AFaceStr: string;
  SavedEscapement, SavedOrientation: Longint;
  SavedCharSet: Byte;
  ADpi: gdouble;
begin
  if not Assigned(fHandle) then exit;
  SavedEscapement := fLogFont.lfEscapement;
  SavedOrientation := fLogFont.lfOrientation;
  SavedCharSet := fLogFont.lfCharSet;
  fillchar(fLogFont,sizeof(fLogFont),0);
  members:=fHandle^.get_set_fields;
  AFamily := fHandle^.get_family;
  if PANGO_FONT_MASK_FAMILY in members then
  begin
    if AFamily <> nil then
      StrLCopy(@fLogFont.lfFaceName[0], AFamily, LF_FACESIZE - 1);
  end else
  begin
    if PANGO_FONT_MASK_STRETCH in members then
      stretch := fHandle^.get_stretch
    else
      stretch := PANGO_STRETCH_NORMAL;
    if AFamily <> nil then
    begin
      AFaceStr := AppendPangoFontFaceSuffixes(AFamily, stretch, PANGO_WEIGHT_NORMAL);
      StrPLCopy(@fLogFont.lfFaceName[0], AFaceStr, LF_FACESIZE - 1);
    end;
  end;
  if PANGO_FONT_MASK_STYLE in members then
  begin
    AStyle := fHandle^.get_style;
    if AStyle = PANGO_STYLE_ITALIC then
      fLogFont.lfItalic:=1;
  end;
  if PANGO_FONT_MASK_WEIGHT in members then
    fLogFont.lfWeight := Integer(fHandle^.get_weight());
  if PANGO_FONT_MASK_GRAVITY in members then
  begin
    AGravity := fHandle^.get_gravity;
    if AGravity = PANGO_GRAVITY_SOUTH then
      fLogFont.lfOrientation := 0
    else
    if AGravity = PANGO_GRAVITY_EAST then
      fLogFont.lfOrientation := 900
    else
    if AGravity = PANGO_GRAVITY_NORTH then
      fLogFont.lfOrientation := 1800
    else
    if AGravity = PANGO_GRAVITY_WEST then
      fLogFont.lfOrientation := 2700;
  end;
  if PANGO_FONT_MASK_SIZE in members then
  begin
    sz:=fHandle^.get_size;
    if fHandle^.get_size_is_absolute then
    begin
      sz:= PANGO_PIXELS(sz);
    end else
    begin
      { in points }
      //sz:=round(96*sz/PANGO_SCALE/72);//round(2.03*sz/PANGO_SCALE);
      ADpi := gdk_screen_get_resolution(gdk_screen_get_default);
      if ADpi <= 0 then
        ADpi := 96;
      sz := MulDiv(PANGO_PIXELS(sz), Round(ADpi), 72 );
    end;

    fLogFont.lfHeight:=sz;//round(sz/PANGO_SCALE);
  end;
  fLogFont.lfEscapement := SavedEscapement;
  if SavedOrientation <> 0 then
    fLogFont.lfOrientation := SavedOrientation;
  if SavedCharSet <> 0 then
    fLogFont.lfCharSet := SavedCharSet
  else
    fLogFont.lfCharSet := DEFAULT_CHARSET;
end;

function TGtk3Font.IsMonospace: boolean;
var
  TempLayout: PPangoLayout;
  w1, w2, h: gint;
begin
  Result := False;
  if not Assigned(FLayout) then
    exit;
  TempLayout := pango_layout_copy(FLayout);
  try
    pango_layout_set_text(TempLayout, 'i', -1);
    pango_layout_get_size(TempLayout, @w1, @h);

    pango_layout_set_text(TempLayout, 'm', -1);
    pango_layout_get_size(TempLayout, @w2, @h);

    Result := (w1 = w2) and (w1 > 0);
  finally
    g_object_unref(TempLayout);
  end;
end;

function TGtk3Font.GetCachedTextMetric(out ATM: TTextMetric): Boolean;
begin
  Result := FHasTextMetric and Assigned(FLayout) and
    (FTextMetricSerial = pango_context_get_serial(FLayout^.get_context));
  if Result then
    ATM := FTextMetric
  else
    FillChar(ATM, SizeOf(ATM), 0);
end;

procedure TGtk3Font.SetCachedTextMetric(const ATM: TTextMetric);
begin
  if not Assigned(FLayout) then
    exit;
  FTextMetric := ATM;
  FTextMetricSerial := pango_context_get_serial(FLayout^.get_context);
  FHasTextMetric := True;
end;

constructor TGtk3Font.Create(ACairo: Pcairo_t; AWidget: PGtkWidget);
var
  AContext: PPangoContext;
  AOwnsContext: Boolean;
  ADpi: gdouble;
  inkRect: TPangoRectangle;
  APangoMetrics: PPangoFontMetrics;
begin
  inherited Create;
  FAppliedQuality := -1;
  AOwnsContext := not Gtk3IsWidget(AWidget);
  if not AOwnsContext then
  begin
    AContext := gtk_widget_get_pango_context(AWidget);
    //DebugLn('TGtk3Font.Create AContext created from widget ....context=',dbgHex(PtrUInt(AContext)));
  end else
  begin
    AContext := pango_cairo_create_context(ACairo);
    //Set resolution to the actual screen DPI so compatible DCs match widget DCs.
    ADpi := gdk_screen_get_resolution(gdk_screen_get_default);
    if ADpi <= 0 then ADpi := 96;
    pango_cairo_context_set_resolution(AContext, ADpi);
    //DebugLn('TGtk3Font.Create AContext created from pango cairo ....');
  end;
  FHandle := pango_font_description_copy(pango_context_get_font_description(AContext));
  FFontName := pango_font_description_get_family(FHandle);

  FLayout := pango_layout_new(AContext);
  if FHandle^.get_size_is_absolute then
  begin
    FHandle^.set_absolute_size(FHandle^.get_size);
    //DebugLn(['**TGtk3Font.Create size is absolute ',FFontName,' size ',FHandle^.get_size]);
  end else
  begin
    FHandle^.set_size(FHandle^.get_size);
    //DebugLn(['*TGtk3Font.Create size is not absolute ',FFontName,' size ',FHandle^.get_size]);
  end;

  FLayout^.set_font_description(FHandle);

  FLayout^.set_text('H', 1);
  pango_layout_get_extents(FLayout, @inkRect, nil);
  FInternalLeading := Max(0, PANGO_PIXELS(inkRect.y));
  FLayout^.set_text('', 0);

  APangoMetrics := pango_context_get_metrics(FLayout^.get_context, FHandle, nil);
  if APangoMetrics <> nil then
  begin
    FMetricsHeight := PANGO_PIXELS(pango_font_metrics_get_ascent(APangoMetrics))
                    + PANGO_PIXELS(pango_font_metrics_get_descent(APangoMetrics))
                    - FInternalLeading;
    pango_font_metrics_unref(APangoMetrics);
  end else
    FMetricsHeight := 0;

  //DebugLn('TGtk3Font.Create1 ',FFontName);
  if AOwnsContext then
    g_object_unref(AContext);
  //DebugLn('TGtk3Font.Create1 ',FFontName);
end;

constructor TGtk3Font.Create(ALogFont: TLogFont; const ALongFontName: String);
var
  AContext: PPangoContext;
  AttrList: PPangoAttrList;
  Attr: PPangoAttribute;
  Family: string;
  Stretch: TPangoStretch;
  Weight: TPangoWeight;
  inkRect: TPangoRectangle;
  APangoMetrics: PPangoFontMetrics;
  ADefDesc: PPangoFontDescription;
  AOwnsDesc: Boolean;
  ADpi: gdouble;
  APx: Integer;
begin
  inherited Create;
  FAppliedQuality := -1;
  FLogFont := ALogFont;
  FFontName := ALogFont.lfFaceName;

  Family := FFontName;
  ExtractPangoFontFaceSuffixes(Family, Stretch, Weight);

  AContext := gdk_pango_context_get;
  if IsFontNameDefault(FFontName) or (FFontName = '') then
  begin
    if Gtk3WidgetSet.DefaultAppFontName <> '' then
      FHandle := pango_font_description_from_string(PgChar(Gtk3WidgetSet.DefaultAppFontName))
    else
      FHandle := pango_font_description_copy(pango_context_get_font_description(AContext));
  end else
  begin
    FHandle := TPangoFontDescription.new;
    FHandle^.set_family(PgChar(Family));
  end;
  FFontName := FHandle^.get_family;
  if ALogFont.lfHeight <> 0 then
    FHandle^.set_absolute_size(Abs(ALogFont.lfHeight) * PANGO_SCALE)
  else
  if FHandle^.get_size = 0 then
  begin
    AOwnsDesc := False;
    if Gtk3WidgetSet.DefaultAppFontName <> '' then
    begin
      ADefDesc := pango_font_description_from_string(PgChar(Gtk3WidgetSet.DefaultAppFontName));
      AOwnsDesc := True;
    end else
      ADefDesc := pango_context_get_font_description(AContext);
    if (ADefDesc <> nil) and (ADefDesc^.get_size > 0) then
    begin
      if ADefDesc^.get_size_is_absolute then
        FHandle^.set_absolute_size(ADefDesc^.get_size)
      else
        FHandle^.set_size(ADefDesc^.get_size);
    end;
    if AOwnsDesc and (ADefDesc <> nil) then
      ADefDesc^.free;
  end;
  if (ALogFont.lfHeight = 0) and (FHandle^.get_size > 0) and
     (not FHandle^.get_size_is_absolute) then
  begin
    ADpi := gdk_screen_get_resolution(gdk_screen_get_default);
    if ADpi <= 0 then
      ADpi := 96;
    APx := Round((FHandle^.get_size / PANGO_SCALE) * ADpi / 72.0);
    FHandle^.set_absolute_size(APx * PANGO_SCALE);
  end;
  if ALogFont.lfItalic > 0 then
    FHandle^.set_style(PANGO_STYLE_ITALIC);
  if Stretch <> PANGO_STRETCH_NORMAL then
    FHandle^.set_stretch(Stretch);
  if (ALogFont.lfWeight = FW_DONTCARE) or
    (ALogFont.lfWeight = FW_NORMAL) or
    ((ALogFont.lfWeight = FW_BOLD) and (Weight >= PANGO_WEIGHT_SEMIBOLD)) then
    FHandle^.set_weight(TPangoWeight(Weight))
  else
    FHandle^.set_weight(TPangoWeight(ALogFont.lfWeight));
  FLayout := pango_layout_new(AContext);
  FLayout^.set_font_description(FHandle);

  if (ALogFont.lfUnderline<>0) or (ALogFont.lfStrikeOut<>0) then
  begin
    AttrList := pango_layout_get_attributes(FLayout);
    if (AttrList = nil) then
      AttrList := pango_attr_list_new();
    if ALogFont.lfUnderline <> 0 then
      Attr := pango_attr_underline_new(PANGO_UNDERLINE_SINGLE)
    else
      Attr := pango_attr_underline_new(PANGO_UNDERLINE_NONE);
    pango_attr_list_change(AttrList, Attr);

    Attr := pango_attr_strikethrough_new(ALogFont.lfStrikeOut<>0);
    pango_attr_list_change(AttrList, Attr);
    pango_layout_set_attributes(FLayout, AttrList);
    pango_attr_list_unref(AttrList);
  end;

  //compute internal leading
  FLayout^.set_text('H', 1);
  pango_layout_get_extents(FLayout, @inkRect, nil);
  FInternalLeading := Max(0, PANGO_PIXELS(inkRect.y));
  FLayout^.set_text('', 0);

  APangoMetrics := pango_context_get_metrics(FLayout^.get_context, FHandle, nil);
  if APangoMetrics <> nil then
  begin
    FMetricsHeight := PANGO_PIXELS(pango_font_metrics_get_ascent(APangoMetrics))
                    + PANGO_PIXELS(pango_font_metrics_get_descent(APangoMetrics))
                    - FInternalLeading;
    pango_font_metrics_unref(APangoMetrics);
  end else
    FMetricsHeight := 0;

  g_object_unref(AContext);
end;

function TGtk3Font.Select(ACtx:TGtk3DeviceContext): TGtk3ContextObject;
begin
  fContext:=ACtx;
  if not Assigned(fContext) then exit(nil);
  Result := fContext.CurrentFont;
  if (Result <> nil) and (Result <> Self) then
    Result.fContext := nil;
  fContext.CurrentFont:= Self;
end;

function TGtk3Font.Get(szbuf: integer; pbuf: pointer): integer;
begin
  Result:=sizeof(Self.LogFont);
  if pbuf=nil then exit;
  Self.UpdateLogFont;
  move(LogFont,pbuf^,min(szbuf,Result));
end;

destructor TGtk3Font.Destroy;
var
  AIter: TMapIterator;
  ADC: TGtk3DeviceContext;
begin
  if FDCHandles <> nil then
  begin
    AIter := TMapIterator.Create(FDCHandles);
    try
      AIter.First;
      while not AIter.EOM do
      begin
        AIter.GetData(ADC);
        ADC.ForgetFont(Self);
        AIter.Next;
      end;
    finally
      AIter.Free;
    end;
  end;
  if Assigned(fContext) and (fContext.FCurrentFont = Self) then
    fContext.CurrentFont := nil;
  if Assigned(FLayout) then
  begin
    g_object_unref(FLayout);
    FLayout := nil;
  end;
  if Assigned(FHandle) then
  begin
    pango_font_description_free(FHandle);
    FHandle := nil;
  end;
  inherited Destroy;
end;

{ TGtk3Object }

constructor TGtk3Object.Create;
begin
  FUpdateCount := 0;
end;

procedure TGtk3Object.Release;
begin
  Free;
end;

procedure TGtk3Object.BeginUpdate;
begin
  inc(FUpdateCount);
end;

procedure TGtk3Object.EndUpdate;
begin
  if FUpdateCount > 0 then
    dec(FUpdateCount);
end;

function TGtk3Object.InUpdate: Boolean;
begin
  Result := FUpdateCount > 0;
end;

{ TGtk3Image }

constructor TGtk3Image.Create;
var
  ACairo: Pcairo_t;
  ASurface: Pcairo_surface_t;
  ARect: TGdkRectangle;
begin
  {$IFDEF VerboseGtk3DeviceContext}
    DebugLn('TGtk3Image.Create 1');
  {$ENDIF}
  inherited Create;
  ACairo := gdk_cairo_create(gdk_get_default_root_window);
  gdk_cairo_get_clip_rectangle(ACairo, @ARect);
  cairo_destroy(ACairo);
  ASurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, ARect.width, ARect.height);
  try
    FHandle := gdk_pixbuf_get_from_surface(ASurface, 0 ,0, ARect.Width, ARect.Height);
  finally
    cairo_surface_destroy(ASurface);
  end;
  FData := nil;
  FDataOwner := False;
  FFormat := CAIRO_FORMAT_ARGB32;
end;

constructor TGtk3Image.Create(vHandle: PGdkPixbuf);
begin
  {$IFDEF VerboseGtk3DeviceContext}
    DebugLn('TGtk3Image.Create 2 vHandle=',dbgs(vHandle),' channels ',dbgs(vHandle^.get_n_channels),' bps ',dbgs(vHandle^.get_bits_per_sample),' has_alpha=',dbgs(vHandle^.get_has_alpha));
  {$ENDIF}
  inherited Create;
  FHandle := vHandle^.copy;
  FData := nil;
  FDataOwner := False;

  if FHandle^.get_has_alpha then
    FFormat := CAIRO_FORMAT_ARGB32
  else
    FFormat := CAIRO_FORMAT_RGB24;
end;

function IsPixelDataEmpty(AData: PByte; const Height, BytesPerLine: Integer): Boolean;
var
  y: Integer;
  PixelPtr: PByte;
begin
  Result := True;

  if AData = nil then Exit;

  for y := 0 to Height - 1 do
  begin
    PixelPtr := AData + (y * BytesPerLine);
    if not CompareMem(PixelPtr, AData, BytesPerLine) then
      exit(False);
  end;
end;

constructor TGtk3Image.Create(AData: PByte; width: Integer; height: Integer;
  format: Tcairo_format_t; const ADataOwner: Boolean);
var
  ASurface: Pcairo_surface_t;
  w,h: Integer;
begin
  {$IFDEF VerboseGtk3DeviceContext}
  DebugLn('TGtk3Image.Create 3 AData=',dbgs(AData <> nil),' format=',dbgs(Ord(format)),' w=',dbgs(width),' h=',dbgs(height),' dataowner=',dbgs(ADataOwner));
  {$ENDIF}
  inherited Create;
  FFormat := format;
  FData := AData;
  FDataOwner := ADataOwner;
  if FData = nil then
  begin
    w := width;
    h := height;
    if w <= 0 then
      w := 16;
    if h <= 0 then
      h := 16;

    ASurface := cairo_image_surface_create(format, w, h);
    try
      FHandle := gdk_pixbuf_get_from_surface(ASurface, 0 ,0, w, h);
    finally
      cairo_surface_destroy(ASurface);
    end;
    // gdk_pixbuf_get_from_surface can return nil (e.g. format quirks, memory).
    // Fall back to a plain zeroed pixbuf so FHandle is never nil after construction.
    if FHandle = nil then
      FHandle := gdk_pixbuf_new(GDK_COLORSPACE_RGB, True, 8, w, h);
    if FHandle <> nil then
      gdk_pixbuf_fill(FHandle, 0);
  end else
    FHandle := TGdkPixbuf.new_from_data(AData, GDK_COLORSPACE_RGB, format=CAIRO_FORMAT_ARGB32, 8, width, height, 0, nil, nil);
end;

constructor TGtk3Image.Create(AData: PByte; width: Integer; height: Integer;
  bytesPerLine: Integer; format: Tcairo_format_t; const ADataOwner: Boolean);
var
  ASurface: Pcairo_surface_t;
  w, h: Integer;
begin
  {$ifdef VerboseGtk3DeviceContext}
    DebugLn('TGtk3Image.Create 4 AData=',dbgs(AData <> nil),' format=',dbgs(Ord(format)),' w=',dbgs(width),' h=',dbgs(height),' dataowner=',dbgs(ADataOwner),' bpl=',dbgs(bytesPerLine));
  {$endif}
  inherited Create;
  FFormat := format;
  FData := AData;
  FDataOwner := ADataOwner;

  if FData = nil then
  begin
    w := width;
    h := height;
    if (w <= 0) then
      w := 16;
    if (h <= 0) then
      h := 16;
    ASurface := cairo_image_surface_create(format, w, h);
    try
      FHandle := gdk_pixbuf_get_from_surface(ASurface, 0 ,0, w, h);
    finally
      cairo_surface_destroy(ASurface);
    end;
    if FHandle = nil then
      FHandle := gdk_pixbuf_new(GDK_COLORSPACE_RGB, True, 8, w, h);
    if FHandle <> nil then
      gdk_pixbuf_fill(FHandle, 0);
  end else
  begin
    FHandle := TGdkPixbuf.new_from_data(AData, GDK_COLORSPACE_RGB, format=CAIRO_FORMAT_ARGB32, 8, width, height, bytesPerLine, nil, nil);
  end;
end;

function TGtk3Image.Select(ACtx: TGtk3DeviceContext): TGtk3ContextObject;
begin
  fContext:=ACtx;
  if not Assigned(ACtx) then exit(nil);
  Result := fContext.CurrentImage;
  if (Result <> nil) and (Result <> Self) then
  begin
    TGtk3Image(Result).UpdatePixbufFromSurface;
    TGtk3Image(Result).fContext := nil;
  end;
  fContext.SetImage(Self);
end;

function TGtk3Image.Get(szbuf: integer; pbuf: pointer): integer;
begin
  Result:=0;
end;

destructor TGtk3Image.Destroy;
begin
  if FHandle <> nil then
  begin
    FHandle^.unref;
    FHandle := nil;
  end;
  if (FDataOwner) and (FData <> nil) then
    FreeMem(FData);

  inherited Destroy;
end;

procedure TGtk3Image.CopyFrom(AImage: PGdkPixbuf; x, y, w, h: integer);
begin
  if FHandle = nil then
  begin
    DebugLn('*TGtk3Image.CopyFrom create subpixbuf ...');
    FHandle := gdk_pixbuf_new_subpixbuf(AImage, x, y, w, h);
    //TODO: must
    // FHandle := gdk_pixbuf_copy(AImage);
  end else
  begin
    DebugLn('*TGtk3Image.CopyFrom AImage ...');
    g_object_unref(FHandle);
    FHandle := gdk_pixbuf_new_subpixbuf(AImage, x, y, w, h);
    // gdk_pixbuf_copy_area(AImage, x, y, w, h, FHandle, 0, 0);
  end;
end;

function TGtk3Image.height: Integer;
begin
  Result := FHandle^.get_height;
end;

function TGtk3Image.width: Integer;
begin
  Result := FHandle^.get_width;
end;

function TGtk3Image.depth: Integer;
var
  AOption: Pgchar;
begin
  Result := 32;
  AOption := FHandle^.get_option('depth');
  if AOption <> nil then
  begin
    TryStrToInt(StrPas(AOption), Result);
  end;
end;

function TGtk3Image.dotsPerMeterX: Integer;
begin
  Result := 0;
end;

function TGtk3Image.dotsPerMeterY: Integer;
begin
  Result := 0;
end;

function TGtk3Image.bits: PByte;
begin
  Result := FHandle^.pixels;
end;

function TGtk3Image.numBytes: LongWord;
begin
  Result := FHandle^.get_byte_length;
end;

function TGtk3Image.bytesPerLine: Integer;
begin
  Result := FHandle^.rowstride;
end;

procedure TGtk3Image.UpdatePixbufFromSurface;
var
  ANewPixbuf: PGdkPixbuf;
begin
  if not Assigned(fContext) or not Assigned(fContext.CairoSurface) then
    exit;
  if cairo_surface_get_type(fContext.CairoSurface) <> CAIRO_SURFACE_TYPE_IMAGE then
    exit;
  cairo_surface_flush(fContext.CairoSurface);
  ANewPixbuf := gdk_pixbuf_get_from_surface(fContext.CairoSurface, 0, 0,
    cairo_image_surface_get_width(fContext.CairoSurface), cairo_image_surface_get_height(fContext.CairoSurface));
  if ANewPixbuf <> nil then
  begin
    if FHandle <> nil then
      FHandle^.unref;
    FHandle := ANewPixbuf;
  end;
end;

{ TGtk3Pen }

procedure TGtk3Pen.SetColor(AValue: TColor);
var
  ARed, AGreen, ABlue: Double;
begin
  FColor := AValue;
  ColorToCairoRGB(FColor, ARed, AGreen, ABlue);
  if Assigned(FContext) and Assigned(FContext.pcr) then
  begin
    cairo_stroke(fContext.Pcr);
    cairo_new_path(fContext.Pcr);
    cairo_set_source_rgb(FContext.pcr, ARed, AGreen, ABlue);
  end;
end;

constructor TGtk3Pen.Create;
begin
  inherited Create;
  FillChar(LogPen, SizeOf(LogPen), #0);
  FIsExtPen := False;
  FContext := nil;
  FColor := clBlack;
  FCosmetic := True;
  FWidth := 0;
  FStyle := psSolid;
  FEndCap := pecFlat;
  FJoinStyle := pjsRound;
  FPenMode := pmCopy; // default pen mode
end;

function TGtk3Pen.Select(ACtx:TGtk3DeviceContext): TGtk3ContextObject;
begin
  fContext:=ACtx;
  if not Assigned(fContext) then exit(nil);
  Result := FContext.CurrentPen;
  if (Result <> nil) and (Result <> Self) then
    Result.fContext := nil;
  fContext.CurrentPen := Self;
  Self.SetColor(fColor); // update Cairo
end;

function TGtk3Pen.Get(szbuf: integer; pbuf: pointer): integer;
var
  ExtPen: PExtLogPen;
  I: Integer;
begin
  if not FIsExtPen then
  begin
    Result := SizeOf(TLogPen);
    if pbuf = nil then Exit;
    Move(LogPen, pbuf^, Min(Result, szbuf));
  end else
  begin
    Result := SizeOf(TExtLogPen) + (Max(0, Length(Dashes) - 1)) * SizeOf(DWord);
    if pbuf = nil then Exit;
    ExtPen := PExtLogPen(pbuf);
    ExtPen^.elpPenStyle := ExtPenStyle;
    ExtPen^.elpWidth := FWidth;
    ExtPen^.elpColor := LogPen.lopnColor;
    ExtPen^.elpBrushStyle := ExtPenBrush.lbStyle;
    ExtPen^.elpHatch := ExtPenBrush.lbHatch;
    ExtPen^.elpNumEntries := Length(Dashes);
    for I := 0 to High(Dashes) do
      ExtPen^.elpStyleEntry[I] := Dashes[I];
  end;
end;

procedure TGtk3Pen.setCosmetic(b: Boolean);
begin
  FCosmetic := B;
  if Assigned(FContext) and Assigned(FContext.pcr) then
  begin
    if b then
      cairo_set_line_width(FContext.pcr, 0)
    else
      cairo_set_line_width(FContext.pcr, 1);
  end;
end;

procedure TGtk3Pen.setWidth(p1: Integer);
begin
  FWidth := p1;
  if Assigned(FContext) then
    cairo_set_line_width(FContext.pcr, p1);
end;

{ TGtk3Brush }

procedure TGtk3Brush.SetSharedColor(AValue: TColor);
begin
  FColor := AValue;
end;

procedure TGtk3Brush.SetColor(AValue: TColor);
var
  ARed, AGreen, ABlue: Double;
begin
  FColor := AValue;
  ColorToCairoRGB(FColor, ARed, AGreen, ABlue);
  if Assigned(FContext) then
    cairo_set_source_rgb(FContext.pcr, ARed, AGreen, ABlue);
end;

procedure TGtk3Brush.SetStyle(AStyle: longword);
begin
  if AStyle=fStyle then exit;
  fStyle:=AStyle;
  Self.UpdatePattern(ColorToRGB(FColor));
end;

constructor TGtk3Brush.Create;
begin
  inherited Create;
  FColor := clNone;
  FillChar(LogBrush, SizeOf(TLogBrush), #0);
end;

function TGtk3Brush.Select(ACtx:TGtk3DeviceContext): TGtk3ContextObject;
begin
  fContext:=ACtx;
  if not Assigned(fContext) then exit(nil);
  Result := fContext.CurrentBrush;
  if (Result <> nil) and (Result <> Self) then
    Result.fContext := nil;
  Self.UpdatePattern(ColorToRGB(FColor));
  fContext.CurrentBrush := Self;
end;

function TGtk3Brush.Get(szbuf: integer; pbuf: pointer): integer;
begin
  Result:=sizeof(LogBrush);
  if pbuf=nil then exit;
  move(LogBrush,pbuf^,min(Result,szbuf));
end;

destructor TGtk3Brush.Destroy;
begin
  if Assigned(brush_pattern) then
    cairo_pattern_destroy(brush_pattern);
  if Assigned(pat_buf) then
    FreeMemAndNil(pat_buf);
  inherited Destroy;
end;

procedure TGtk3Brush.UpdatePattern(const aColor: TColorRef);
var
  w,h,i,j:integer;
  rgb:array[0..3] of byte absolute aColor;
  pat_sample,psrc,pdst:pdword;
begin
  if LogBrush.lbStyle = BS_PATTERN then
    exit;
  if LogBrush.lbStyle <> BS_HATCHED then
    exit;

  if Assigned(Self.brush_pattern) then
  begin
     cairo_pattern_destroy(brush_pattern);
     FreeMemAndNil(pat_buf);
     brush_pattern := nil;
  end;
  case TBrushStyle(Self.LogBrush.lbHatch+ord(bsHorizontal)) of
  bsHorizontal:
    begin
      w:=4; h:=4;
      pat_sample:=@stipple_horz[0];
    end;
  bsVertical:
    begin
      w:=4; h:=4;
      pat_sample:=@stipple_vert[0];
    end;
  bsFDiagonal:
    begin
      w:=8; h:=8;
      pat_sample:=@stipple_fdiag[0];
    end;
  bsBDiagonal:
    begin
      w:=8; h:=8;
      pat_sample:=@stipple_bdiag[0];
    end;
  bsCross:
    begin
      w:=8; h:=8;
      pat_sample:=@stipple_cross1[0];
    end;
  bsDiagCross:
    begin
      w:=8; h:=8;
      pat_sample:=@stipple_dcross[0];
    end;
  else
    exit
  end;
  psrc:=pat_sample;
  getmem(pat_buf,w*h*sizeof(dword));
  pdst:=pat_buf;
  for i:=0 to h-1 do
  for j:=0 to w-1 do
  begin
    case psrc^ of
    clr_A: pdst^:=$ff000000 or (rgb[0] shl 16) or (rgb[1] shl 8) or (rgb[2]);
    clr_B: pdst^:=$ffffffff;
    end;
    inc(psrc); inc(pdst);
  end;
  {GTK3 states the buffer must exist, until image that uses the buffer - destroyed}
  brush_pattern:=create_stipple(PByte(pat_buf),w,h);
end;



function create_stipple(stipple_data:pbyte;width,height:integer):pcairo_pattern_t;
var
  surface:pcairo_surface_t;
	pattern:pcairo_pattern_t;
  stride:integer;
begin
	stride := cairo_format_stride_for_width (CAIRO_FORMAT_ARGB32, width);
	surface := cairo_image_surface_create_for_data (stipple_data, CAIRO_FORMAT_ARGB32, width, height,
	                                               stride);
	pattern := cairo_pattern_create_for_surface (surface);
	cairo_surface_destroy (surface);
	cairo_pattern_set_extend (pattern, CAIRO_EXTEND_REPEAT);

	result:= pattern;
end;

function DebugColor(AColor: TColor): string;
var
  R, G, B: double;
begin
  ColorToCairoRGB(AColor, R, G, B);
  Result := Format('DebugColor: R %2.2n G %2.2n B %2.2n',[R, G, B]);
end;

{ TGtk3DeviceContext }

function TGtk3DeviceContext.GetBkColor:TColorRef;
begin
  Result := FBkColor;
end;

function TGtk3DeviceContext.GetOffset: TPoint;
var
  dx,dy: Double;
  ScaleX, ScaleY: Double;
begin
  cairo_surface_get_device_offset(cairo_get_target(pcr), @dx, @dy);
  if (FBackTarget <> nil) and (cairo_get_target(pcr) = CairoSurface) then
  begin
    cairo_surface_get_device_scale(cairo_get_target(pcr), @ScaleX, @ScaleY);
    dx := dx + FBackOriginX * ScaleX;
    dy := dy + FBackOriginY * ScaleY;
  end;
  Result := Point(Round(dx), Round(dy));
end;

function TGtk3DeviceContext.GetRasterOp: integer;
begin
  if FXorMode then
    Result := FXorROP
  else
    Result := MapCairoRasterOpToRasterOp(cairo_get_operator(pcr));
end;

procedure TGtk3DeviceContext.setBrush(AValue: TGtk3Brush);
begin
  if Assigned(FBrush) then
    FBrush.Free;
  FBrush := AValue;
end;

procedure TGtk3DeviceContext.setBkColor(AValue:TColorRef);
begin
  FBkColor := AValue;
  if FBkColor = clNone then
  begin
    if Assigned(FBgBrush) then
      FreeAndNil(FBgBrush);
    exit;
  end;
  if not Assigned(FBgBrush) then
  begin
    FBgBrush := TGtk3Brush.Create;
    FBgBrush.Style := BS_SOLID;
  end;
  FBgBrush.Context := Self;
  FBgBrush.Color := ColorToRGB(LongInt(FBkColor));
end;

function TGtk3DeviceContext.GetCurrentFont: TGtk3Font;
begin
  if FCurrentFont = nil then
  begin
    if FFont = nil then
      FFont := TGtk3Font.Create(FCairo, Parent);
    FCurrentFont := FFont;
  end;
  Result := FCurrentFont;
end;

procedure TGtk3DeviceContext.SetFont(AValue: TGtk3Font);
begin
  if Assigned(FFont) then
    FFont.Free;
  FFont := AValue;
end;

procedure TGtk3DeviceContext.SetOffset(AValue: TPoint);
var
  dx, dy: Double;
  ScaleX, ScaleY: Double;
begin
  dx := AValue.X;
  dy := AValue.Y;
  if (FBackTarget <> nil) and (cairo_get_target(pcr) = CairoSurface) then
  begin
    cairo_surface_get_device_scale(cairo_get_target(pcr), @ScaleX, @ScaleY);
    dx := dx - FBackOriginX * ScaleX;
    dy := dy - FBackOriginY * ScaleY;
  end;
  cairo_surface_set_device_offset(cairo_get_target(pcr), dx, dy);
end;

procedure TGtk3DeviceContext.setPen(AValue: TGtk3Pen);
begin
  if Assigned(FPen) then
    FPen.Free;
  FPen := AValue;
end;

procedure TGtk3DeviceContext.SetRasterOp(AValue: integer);
var
  AMap: Tcairo_operator_t;
begin
  FRop2 := AValue;
  if (not FXorMode) and (MapCairoRasterOpToRasterOp(cairo_get_operator(pcr)) = AValue) then
    exit;
  if FXorMode and ((AValue <> R2_XORPEN) and (AValue <> R2_NOTXORPEN)) then
  begin
    FXorMode := False;
    if FXorROP = R2_NOTXORPEN then
      ApplyXorDrawing(FXorSurface, CAIRO_OPERATOR_DIFFERENCE)
    else
      ApplyXorDrawing(FXorSurface, CAIRO_OPERATOR_XOR);
    if FXorCairo <> nil then
    begin
      cairo_destroy(FXorCairo);
      FXorCairo := nil;
    end;
    if FXorSurface <> nil then
    begin
      cairo_surface_destroy(FXorSurface);
      FXorSurface := nil;
    end;
    if FXorSnapshot <> nil then
    begin
      cairo_surface_destroy(FXorSnapshot);
      FXorSnapshot := nil;
    end;
  end;
  AMap := MapRasterOpToCairo(AValue);
  if (AMap <> CAIRO_OPERATOR_XOR) and (AValue <> R2_NOTXORPEN) then
    cairo_set_operator(pcr, AMap)
  else
  begin
    if FXorMode then
      exit;
    FXorMode := True;
    FXorROP := AValue;
    if FXorSurface <> nil then
    begin
      if FXorCairo <> nil then
        cairo_destroy(FXorCairo);
      FXorCairo := nil;
      cairo_surface_destroy(FXorSurface);
      FXorSurface := nil;
    end;
    if AValue = R2_NOTXORPEN then
      AMap := CAIRO_OPERATOR_DIFFERENCE;
    SetXorMode(FXorSurface, AMap);
  end;
end;

procedure TGtk3DeviceContext.SetXorMode(var xorSurface: Pcairo_surface_t;
  AMap: Tcairo_operator_t);
var
  R: TGdkRectangle;
  TempCairo: Pcairo_t;
  BackMatrix: Tcairo_matrix_t;
  asx, asy: Double;
begin
  if xorSurface <> nil  then
    raise Exception.Create('TGtk3DeviceContext: xorSurface <> nil !');

  if FBackTarget <> nil then
  begin
    cairo_get_matrix(FBackTarget, @BackMatrix);
    cairo_save(FCairo);
    cairo_set_source_surface(FCairo, cairo_get_target(FBackTarget),
      -Round(BackMatrix.x0), -Round(BackMatrix.y0));
    cairo_set_operator(FCairo, CAIRO_OPERATOR_DEST_OVER);
    cairo_paint(FCairo);
    cairo_restore(FCairo);
  end
  else
  begin
    if FXorSnapshot <> nil then
    begin
      cairo_surface_destroy(FXorSnapshot);
      FXorSnapshot := nil;
    end;
    gdk_cairo_get_clip_rectangle(FCairo, @R);
    if (R.width > 0) and (R.height > 0) then
    begin
      asx := 1;
      asy := 1;
      cairo_surface_get_device_scale(cairo_get_target(FCairo), @asx, @asy);
      FXorSnapshot := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, Round(R.width*asx), Round(R.height*asy));
      cairo_surface_set_device_scale(FXorSnapshot, asx, asy);
      TempCairo := cairo_create(FXorSnapshot);
      cairo_set_source_surface(TempCairo, cairo_get_target(FCairo), -R.x-Self.fncOrigin.X, -R.y-Self.fncOrigin.Y);
      cairo_set_operator(TempCairo, CAIRO_OPERATOR_SOURCE);
      cairo_paint(TempCairo);
      cairo_destroy(TempCairo);
      cairo_surface_flush(FXorSnapshot);
    end;
  end;

  gdk_cairo_get_clip_rectangle(FCairo, @R);
  FXorRect := R;

  asx := 1;
  asy := 1;
  cairo_surface_get_device_scale(cairo_get_target(FCairo), @asx, @asy);
  xorSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, Round(R.width*asx), Round(R.height*asy));
  cairo_surface_set_device_scale(xorSurface, asx, asy);
  FXorCairo := cairo_create(xorSurface);

  cairo_translate(FXorCairo, -R.x, -R.y);
  cairo_set_source_rgba(FXorCairo, 0, 0, 0, 0);
  cairo_set_operator(FXorCairo, CAIRO_OPERATOR_CLEAR);
  cairo_paint(FXorCairo);
  cairo_set_operator(FXorCairo, CAIRO_OPERATOR_OVER);
  cairo_set_antialias(FXorCairo, CAIRO_ANTIALIAS_NONE);
end;

procedure TGtk3DeviceContext.ApplyXorDrawing(xorSurface: Pcairo_surface_t;
  AMap: Tcairo_operator_t);
var
  R: TGdkRectangle;
  AOperator: Tcairo_operator_t;
  TargetSurface, TempSurface: Pcairo_surface_t;
  SrcData, TmpData: PByte;
  SrcStride, DstStride, TmpStride: Integer;
  SrcW, SrcH: Integer;
  X, Y, SrcOff, DstOff: Integer;
  TempCairo: Pcairo_t;
  IsNotXor: Boolean;
  asx, asy: Double;
begin
  cairo_surface_flush(xorSurface);
  R := FXorRect;

  SrcW := cairo_image_surface_get_width(xorSurface);
  SrcH := cairo_image_surface_get_height(xorSurface);
  SrcData := PByte(cairo_image_surface_get_data(xorSurface));
  SrcStride := cairo_image_surface_get_stride(xorSurface);

  if (SrcW <= 0) or (SrcH <= 0) or (SrcData = nil) then
    Exit;

  IsNotXor := (AMap = CAIRO_OPERATOR_DIFFERENCE);

  TargetSurface := cairo_get_target(FCairo);

  TempSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, SrcW, SrcH);

  asx := 1;
  asy := 1;

  cairo_surface_get_device_scale(xorSurface, @asx, @asy);
  cairo_surface_set_device_scale(TempSurface, asx, asy);
  TempCairo := cairo_create(TempSurface);
  if FOwnsSurface then
  begin
    cairo_surface_flush(TargetSurface);
    cairo_set_source_surface(TempCairo, TargetSurface, -R.x, -R.y);
  end
  else if FXorSnapshot <> nil then
    cairo_set_source_surface(TempCairo, FXorSnapshot, 0, 0)
  else
  begin
    cairo_destroy(TempCairo);
    cairo_surface_destroy(TempSurface);
    Exit;
  end;
  cairo_set_operator(TempCairo, CAIRO_OPERATOR_SOURCE);
  cairo_paint(TempCairo);
  cairo_destroy(TempCairo);
  cairo_surface_flush(TempSurface);

  TmpData := PByte(cairo_image_surface_get_data(TempSurface));
  TmpStride := cairo_image_surface_get_stride(TempSurface);

  if TmpData <> nil then
  begin
    //Pixel-level XOR. For each pixel where src alpha > 0, XOR with dst
    for Y := 0 to SrcH - 1 do
    begin
      for X := 0 to SrcW - 1 do
      begin
        SrcOff := Y * SrcStride + X * 4;
        DstOff := Y * TmpStride + X * 4;
        //Only XOR pixels that were actually drawn src alpha > 0.
        if SrcData[SrcOff + 3] > 0 then
        begin
          if IsNotXor then
          begin
            //NOT(src XOR dst) = NOT XOR
            TmpData[DstOff + 0] := not (SrcData[SrcOff + 0] xor TmpData[DstOff + 0]); // B
            TmpData[DstOff + 1] := not (SrcData[SrcOff + 1] xor TmpData[DstOff + 1]); // G
            TmpData[DstOff + 2] := not (SrcData[SrcOff + 2] xor TmpData[DstOff + 2]); // R
            TmpData[DstOff + 3] := 255; //A
          end else
          begin
            //src XOR dst
            TmpData[DstOff + 0] := SrcData[SrcOff + 0] xor TmpData[DstOff + 0]; // B
            TmpData[DstOff + 1] := SrcData[SrcOff + 1] xor TmpData[DstOff + 1]; // G
            TmpData[DstOff + 2] := SrcData[SrcOff + 2] xor TmpData[DstOff + 2]; // R
            TmpData[DstOff + 3] := 255; //A
          end;
        end;
      end;
    end;
    cairo_surface_mark_dirty(TempSurface);

    //Blit result back to target.
    AOperator := cairo_get_operator(FCairo);
    cairo_save(FCairo);
    cairo_set_source_surface(FCairo, TempSurface, R.x, R.y);
    cairo_set_operator(FCairo, CAIRO_OPERATOR_SOURCE);
    cairo_rectangle(FCairo, R.x, R.y, SrcW, SrcH);
    cairo_fill(FCairo);
    cairo_restore(FCairo);

    if (Parent = nil) and (Window <> nil) then
      gdk_window_invalidate_rect(Window, @R, False);
  end;

  cairo_surface_destroy(TempSurface);
end;

procedure TGtk3DeviceContext.ApplyBitBltROP(SrcSurface: Pcairo_surface_t;
  const ADestRect, ASrcRect: TRect; Rop: DWORD);
var
  DestSurface, TempSurface, TempDestSurface, ReadSurface: Pcairo_surface_t;
  DstData, SrcData, TmpData: PByte;
  DstStride, SrcStride, TmpStride: Integer;
  DstW, DstH, SrcW, SrcH: Integer;
  CopyW, CopyH: Integer;
  X, Y, SrcOff, DstOff: Integer;
  TempCairo, TargetCairo: Pcairo_t;
  R, G, B: Double;
  BC: Cardinal;
  BrushR, BrushG, BrushB: Byte;
  NeedSource: Boolean;
  AMatrix: Tcairo_matrix_t;
  ReadOffsetX, ReadOffsetY: Double;
  DRect: TRect;
  SrcDevOffX, SrcDevOffY: Double;
  DstDevOffX, DstDevOffY: Double;
begin
  DestSurface := cairo_get_target(FCairo);
  if DestSurface = nil then
    exit;

  DRect := Rect(LToDX(ADestRect.Left), LToDY(ADestRect.Top),
    LToDX(ADestRect.Right), LToDY(ADestRect.Bottom));
  CopyW := DRect.Right - DRect.Left;
  CopyH := DRect.Bottom - DRect.Top;

  if (CopyW <= 0) or (CopyH <= 0) then
    exit;

  if (FBackTarget <> nil) and
    (cairo_surface_get_type(DestSurface) <> CAIRO_SURFACE_TYPE_IMAGE) then
    TargetCairo := FBackTarget
  else
    TargetCairo := FCairo;

  if (Rop = BLACKNESS) or (Rop = WHITENESS) or (Rop = DSTINVERT) or (Rop = PATCOPY) then
  begin

    cairo_save(TargetCairo);
    cairo_rectangle(TargetCairo, DRect.Left, DRect.Top, CopyW, CopyH);
    cairo_clip(TargetCairo);

    case Rop of
      BLACKNESS:
      begin
        cairo_set_operator(TargetCairo, CAIRO_OPERATOR_SOURCE);
        cairo_set_source_rgb(TargetCairo, 0, 0, 0);
      end;
      WHITENESS:
      begin
        cairo_set_operator(TargetCairo, CAIRO_OPERATOR_SOURCE);
        cairo_set_source_rgb(TargetCairo, 1, 1, 1);
      end;
      DSTINVERT:
      begin
        cairo_set_operator(TargetCairo, CAIRO_OPERATOR_DIFFERENCE);
        cairo_set_source_rgb(TargetCairo, 1, 1, 1);
      end;
      PATCOPY:
      begin
        cairo_set_operator(TargetCairo, CAIRO_OPERATOR_SOURCE);
        ColorToCairoRGB(FCurrentBrush.Color, R, G, B);
        cairo_set_source_rgb(TargetCairo, R, G, B);
      end;
    end;
    cairo_paint(TargetCairo);
    cairo_restore(TargetCairo);

    if TargetCairo = FCairo then
      EnsureDefaultOperator;
    exit;

  end;

  NeedSource := not (Rop = PATINVERT);

  TempSurface := nil;
  SrcData := nil;
  SrcStride := 0;
  SrcW := 0;
  SrcH := 0;
  if NeedSource then
  begin
    if SrcSurface = nil then
      exit;

    cairo_surface_flush(SrcSurface);

    cairo_surface_get_device_offset(SrcSurface, @SrcDevOffX, @SrcDevOffY);
    if (cairo_surface_get_type(SrcSurface) <> CAIRO_SURFACE_TYPE_IMAGE) or
      (SrcDevOffX <> 0) or (SrcDevOffY <> 0) then
    begin
      SrcW := ASrcRect.Right - ASrcRect.Left;
      SrcH := ASrcRect.Bottom - ASrcRect.Top;

      TempSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, SrcW, SrcH);
      TempCairo := cairo_create(TempSurface);
      cairo_set_source_surface(TempCairo, SrcSurface, -ASrcRect.Left, -ASrcRect.Top);
      cairo_set_operator(TempCairo, CAIRO_OPERATOR_SOURCE);
      cairo_paint(TempCairo);
      cairo_destroy(TempCairo);

      cairo_surface_flush(TempSurface);

      SrcData := PByte(cairo_image_surface_get_data(TempSurface));
      SrcStride := cairo_image_surface_get_stride(TempSurface);
      SrcW := cairo_image_surface_get_width(TempSurface);
      SrcH := cairo_image_surface_get_height(TempSurface);
    end else
    begin
      SrcData := PByte(cairo_image_surface_get_data(SrcSurface));
      SrcStride := cairo_image_surface_get_stride(SrcSurface);
      SrcW := cairo_image_surface_get_width(SrcSurface);
      SrcH := cairo_image_surface_get_height(SrcSurface);
    end;
    if SrcData = nil then
    begin
      if TempSurface <> nil then
        cairo_surface_destroy(TempSurface);
      exit;
    end;
  end;

  TempDestSurface := nil;

  if TargetCairo = FBackTarget then
  begin
    //x11 type, read from underlying X11 surface via FBackTarget matrix.
    ReadSurface := cairo_get_target(FBackTarget);
    cairo_get_matrix(FBackTarget, @AMatrix);
    ReadOffsetX := -(AMatrix.x0 + DRect.Left);
    ReadOffsetY := -(AMatrix.y0 + DRect.Top);
    TempDestSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, CopyW, CopyH);
    TempCairo := cairo_create(TempDestSurface);
    cairo_set_source_surface(TempCairo, ReadSurface, ReadOffsetX, ReadOffsetY);
    cairo_set_operator(TempCairo, CAIRO_OPERATOR_SOURCE);
    cairo_paint(TempCairo);
    cairo_destroy(TempCairo);
    cairo_surface_flush(TempDestSurface);
    DstData := PByte(cairo_image_surface_get_data(TempDestSurface));
    DstStride := cairo_image_surface_get_stride(TempDestSurface);
    DstW := CopyW;
    DstH := CopyH;
  end else
  begin
    //wayland
    cairo_get_matrix(FCairo, @AMatrix);
    cairo_surface_get_device_offset(DestSurface, @DstDevOffX, @DstDevOffY);
    if (AMatrix.x0 <> 0) or (AMatrix.y0 <> 0) or
       (DstDevOffX <> 0) or (DstDevOffY <> 0) or
       (cairo_surface_get_type(DestSurface) <> CAIRO_SURFACE_TYPE_IMAGE) then
    begin
      ReadOffsetX := -(AMatrix.x0 + DRect.Left);
      ReadOffsetY := -(AMatrix.y0 + DRect.Top);
      TempDestSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, CopyW, CopyH);
      TempCairo := cairo_create(TempDestSurface);
      cairo_set_source_surface(TempCairo, DestSurface, ReadOffsetX, ReadOffsetY);
      cairo_set_operator(TempCairo, CAIRO_OPERATOR_SOURCE);
      cairo_paint(TempCairo);
      cairo_destroy(TempCairo);
      cairo_surface_flush(TempDestSurface);
      DstData := PByte(cairo_image_surface_get_data(TempDestSurface));
      DstStride := cairo_image_surface_get_stride(TempDestSurface);
      DstW := CopyW;
      DstH := CopyH;
    end else
    begin
      //pure image
      cairo_surface_flush(DestSurface);
      DstW := cairo_image_surface_get_width(DestSurface);
      DstH := cairo_image_surface_get_height(DestSurface);
      DstData := PByte(cairo_image_surface_get_data(DestSurface));
      DstStride := cairo_image_surface_get_stride(DestSurface);
    end;
  end;

  if DstData = nil then
  begin
    if TempSurface <> nil then
      cairo_surface_destroy(TempSurface);
    if TempDestSurface <> nil then
      cairo_surface_destroy(TempDestSurface);
    exit;
  end;

  BC := ColorToRgb(FCurrentBrush.Color);

  BrushR := BC and $FF;
  BrushG := (BC shr 8) and $FF;
  BrushB := (BC shr 16) and $FF;

  for Y := 0 to CopyH - 1 do
  begin
    if TempDestSurface = nil then
      if (DRect.Top + Y < 0) or (DRect.Top + Y >= DstH) then
        continue;

    if NeedSource and (TempSurface = nil) then
      if (ASrcRect.Top + Y < 0) or (ASrcRect.Top + Y >= SrcH) then
        continue;

    for X := 0 to CopyW - 1 do
    begin
      if TempDestSurface = nil then
        if (DRect.Left + X < 0) or (DRect.Left + X >= DstW) then
          continue;

      if NeedSource and (TempSurface = nil) then
        if (ASrcRect.Left + X < 0) or (ASrcRect.Left + X >= SrcW) then
          continue;

      if TempDestSurface <> nil then
        DstOff := Y * DstStride + X * 4
      else
        DstOff := (DRect.Top + Y) * DstStride + (DRect.Left + X) * 4;

      SrcOff := 0;
      if NeedSource then
      begin
        if TempSurface <> nil then
          SrcOff := Y * SrcStride + X * 4
        else
          SrcOff := (ASrcRect.Top + Y) * SrcStride + (ASrcRect.Left + X) * 4;
      end;
      // BGRA
      case Rop of
        SRCAND:
        begin
          DstData[DstOff + 0] := DstData[DstOff + 0] and SrcData[SrcOff + 0];
          DstData[DstOff + 1] := DstData[DstOff + 1] and SrcData[SrcOff + 1];
          DstData[DstOff + 2] := DstData[DstOff + 2] and SrcData[SrcOff + 2];
          DstData[DstOff + 3] := 255;
        end;
        SRCPAINT:
        begin
          DstData[DstOff + 0] := DstData[DstOff + 0] or SrcData[SrcOff + 0];
          DstData[DstOff + 1] := DstData[DstOff + 1] or SrcData[SrcOff + 1];
          DstData[DstOff + 2] := DstData[DstOff + 2] or SrcData[SrcOff + 2];
          DstData[DstOff + 3] := 255;
        end;
        SRCINVERT:
        begin
          DstData[DstOff + 0] := DstData[DstOff + 0] xor SrcData[SrcOff + 0];
          DstData[DstOff + 1] := DstData[DstOff + 1] xor SrcData[SrcOff + 1];
          DstData[DstOff + 2] := DstData[DstOff + 2] xor SrcData[SrcOff + 2];
          DstData[DstOff + 3] := 255;
        end;
        NOTSRCCOPY:
        begin
          DstData[DstOff + 0] := not SrcData[SrcOff + 0];
          DstData[DstOff + 1] := not SrcData[SrcOff + 1];
          DstData[DstOff + 2] := not SrcData[SrcOff + 2];
          DstData[DstOff + 3] := 255;
        end;
        SRCERASE:
        begin
          DstData[DstOff + 0] := SrcData[SrcOff + 0] and (not DstData[DstOff + 0]);
          DstData[DstOff + 1] := SrcData[SrcOff + 1] and (not DstData[DstOff + 1]);
          DstData[DstOff + 2] := SrcData[SrcOff + 2] and (not DstData[DstOff + 2]);
          DstData[DstOff + 3] := 255;
        end;
        NOTSRCERASE:
        begin
          DstData[DstOff + 0] := not (DstData[DstOff + 0] or SrcData[SrcOff + 0]);
          DstData[DstOff + 1] := not (DstData[DstOff + 1] or SrcData[SrcOff + 1]);
          DstData[DstOff + 2] := not (DstData[DstOff + 2] or SrcData[SrcOff + 2]);
          DstData[DstOff + 3] := 255;
        end;
        MERGEPAINT:
        begin
          DstData[DstOff + 0] := DstData[DstOff + 0] or (not SrcData[SrcOff + 0]);
          DstData[DstOff + 1] := DstData[DstOff + 1] or (not SrcData[SrcOff + 1]);
          DstData[DstOff + 2] := DstData[DstOff + 2] or (not SrcData[SrcOff + 2]);
          DstData[DstOff + 3] := 255;
        end;
        MERGECOPY:
        begin
          DstData[DstOff + 0] := SrcData[SrcOff + 0] and BrushB;
          DstData[DstOff + 1] := SrcData[SrcOff + 1] and BrushG;
          DstData[DstOff + 2] := SrcData[SrcOff + 2] and BrushR;
          DstData[DstOff + 3] := 255;
        end;
        PATINVERT:
        begin
          DstData[DstOff + 0] := DstData[DstOff + 0] xor BrushB;
          DstData[DstOff + 1] := DstData[DstOff + 1] xor BrushG;
          DstData[DstOff + 2] := DstData[DstOff + 2] xor BrushR;
          DstData[DstOff + 3] := 255;
        end;
        PATPAINT:
        begin
          DstData[DstOff + 0] := DstData[DstOff + 0] or BrushB or (not SrcData[SrcOff + 0]);
          DstData[DstOff + 1] := DstData[DstOff + 1] or BrushG or (not SrcData[SrcOff + 1]);
          DstData[DstOff + 2] := DstData[DstOff + 2] or BrushR or (not SrcData[SrcOff + 2]);
          DstData[DstOff + 3] := 255;
        end;
      else
        // SRCCOPY
        DstData[DstOff + 0] := SrcData[SrcOff + 0];
        DstData[DstOff + 1] := SrcData[SrcOff + 1];
        DstData[DstOff + 2] := SrcData[SrcOff + 2];
        DstData[DstOff + 3] := SrcData[SrcOff + 3];
      end;
    end;
  end;

  if TempDestSurface <> nil then
  begin
    cairo_surface_mark_dirty(TempDestSurface);
    //write back via x11 FBackTarget when X11-backed, else via FCairo.
    cairo_save(TargetCairo);
    cairo_set_operator(TargetCairo, CAIRO_OPERATOR_SOURCE);
    cairo_set_source_surface(TargetCairo, TempDestSurface, DRect.Left, DRect.Top);
    cairo_rectangle(TargetCairo, DRect.Left, DRect.Top, CopyW, CopyH);
    cairo_fill(TargetCairo);
    cairo_restore(TargetCairo);
    if TargetCairo = FCairo then
      EnsureDefaultOperator;
    cairo_surface_destroy(TempDestSurface);
  end else
    cairo_surface_mark_dirty(DestSurface);

  if TempSurface <> nil then
    cairo_surface_destroy(TempSurface);
end;

procedure TGtk3DeviceContext.SetvImage(AValue: TGtk3Image);
begin
  if Assigned(FvImage) then
    FvImage.Free;
  FvImage.Free;
end;

function TGtk3DeviceContext.SX(const x: double): Double;
begin
  Result := 1*(x+vClipRect.Left);
end;

function TGtk3DeviceContext.SY(const y: double): Double;
begin
  Result := 1*(y+vClipRect.Top);
end;

function TGtk3DeviceContext.SX2(const x: double): Double;
begin
  Result := x;
end;

function TGtk3DeviceContext.SY2(const y: double): Double;
begin
  Result := y;
end;

function TGtk3DeviceContext.LToDX(const x: Integer): Integer;
begin
  if FHasTransf then
    Result := MulDiv(x - WindowOrg.X, FViewPortExt.X, FWindowExt.X) + FViewPortOrg.X
  else
    Result := x - WindowOrg.X;
end;

function TGtk3DeviceContext.LToDY(const y: Integer): Integer;
begin
  if FHasTransf then
    Result := MulDiv(y - WindowOrg.Y, FViewPortExt.Y, FWindowExt.Y) + FViewPortOrg.Y
  else
    Result := y - WindowOrg.Y;
end;

function TGtk3DeviceContext.DToLX(const x: Integer): Integer;
begin
  if FHasTransf then
    Result := MulDiv(x - FViewPortOrg.X, FWindowExt.X, FViewPortExt.X) + WindowOrg.X
  else
    Result := x + WindowOrg.X;
end;

function TGtk3DeviceContext.DToLY(const y: Integer): Integer;
begin
  if FHasTransf then
    Result := MulDiv(y - FViewPortOrg.Y, FWindowExt.Y, FViewPortExt.Y) + WindowOrg.Y
  else
    Result := y + WindowOrg.Y;
end;

procedure TGtk3DeviceContext.EnsureDefaultOperator;
begin
  if not FXorMode then
    cairo_set_operator(pcr, CAIRO_OPERATOR_OVER);
end;

procedure TGtk3DeviceContext.FlushPendingXor;
begin
  if not FXorMode then
    Exit;
  FXorMode := False;
  if FXorROP = R2_NOTXORPEN then
    ApplyXorDrawing(FXorSurface, CAIRO_OPERATOR_DIFFERENCE)
  else
    ApplyXorDrawing(FXorSurface, CAIRO_OPERATOR_XOR);
  if FXorCairo <> nil then
  begin
    cairo_destroy(FXorCairo);
    FXorCairo := nil;
  end;
  if FXorSurface <> nil then
  begin
    cairo_surface_destroy(FXorSurface);
    FXorSurface := nil;
  end;
  if FXorSnapshot <> nil then
  begin
    cairo_surface_destroy(FXorSnapshot);
    FXorSnapshot := nil;
  end;
  cairo_set_operator(pcr, CAIRO_OPERATOR_OVER);
end;

procedure TGtk3DeviceContext.ApplyBrush;
begin
  FLastApplied := claBrush;
  SetSourceColor(FCurrentBrush.Color);
  if Self.FCurrentBrush.Style<>0 then
  begin
    if Assigned(Self.FCurrentBrush.brush_pattern) then
    begin
      //According to MSDN hatched brushes uses BkColor when BkMode = opaque
      if (FCurrentBrush.Style = BS_HATCHED) and (BkMode <> TRANSPARENT) then
      begin
        //Setting another style will update pattern again.
        FCurrentBrush.UpdatePattern(FBkColor);
      end;
      cairo_set_source(pcr,Self.FCurrentBrush.brush_pattern);
    end;
  end;
end;

procedure TGtk3DeviceContext.ApplyFont;
var
  AFont: TGtk3Font;
begin
  if Assigned(FCurrentFont) then
    AFont := FCurrentFont
  else
    AFont := FFont;
  if AFont<>nil then ;
  DebugLn(['TGtk3DeviceContext.ApplyFont ToDo']);
end;

procedure TGtk3DeviceContext.ApplyPen;

  procedure SetDash(d: array of double);
  begin
    cairo_set_dash(pcr, @d[0], High(d)+1, 0);
  end;

var
  cap: Tcairo_line_cap_t;
  w: Double;
begin
  FLastApplied := claPen;
  SetSourceColor(FCurrentPen.Color);
  case FCurrentPen.Mode of
    pmBlack: begin
      SetSourceColor(clBlack);
      if not FXorMode then
        cairo_set_operator(pcr, CAIRO_OPERATOR_OVER);
    end;
    pmWhite: begin
      SetSourceColor(clWhite);
      if not FXorMode then
        cairo_set_operator(pcr, CAIRO_OPERATOR_OVER);
    end;
    pmNot: begin
      SetSourceColor(clWhite);
      if not FXorMode then
        cairo_set_operator(pcr, CAIRO_OPERATOR_DIFFERENCE);
    end;
    pmXor:
      if not FXorMode then
        cairo_set_operator(pcr, CAIRO_OPERATOR_XOR);
    pmNotXor:
      if not FXorMode then
        cairo_set_operator(pcr, CAIRO_OPERATOR_DIFFERENCE);
  end;

  if not FXorMode then
    case FRop2 of
      R2_BLACK: SetSourceColor(clBlack);
      R2_WHITE: SetSourceColor(clWhite);
      R2_NOT:
        begin
          SetSourceColor(clWhite);
          cairo_set_operator(pcr, CAIRO_OPERATOR_DIFFERENCE);
        end;
    end;

  if FCurrentPen.Cosmetic then
    cairo_set_line_width(pcr, 1.0)
  else
  begin
    w := FCurrentPen.Width;
    if w <= 1 then
      w := 0.5;
    cairo_set_line_width(pcr, w {* ScaleX}); //line_width is diameter of the pen circle
  end;

  cap := CAIRO_LINE_CAP_BUTT;

  case FCurrentPen.Style of
    psSolid: cairo_set_dash(pcr, nil, 0, 0);
    psDash: SetDash(Dash_Dash);
    psDot: SetDash(Dash_Dot);
    psDashDot: SetDash(Dash_DashDot);
    psDashDotDot: SetDash(Dash_DashDotDot);
  else
    cairo_set_dash(pcr, nil, 0, 0);
  end;

  case FCurrentPen.EndCap of
    pecRound: cap := CAIRO_LINE_CAP_ROUND;
    pecSquare: cap := CAIRO_LINE_CAP_SQUARE;
    pecFlat: cap := CAIRO_LINE_CAP_BUTT;
  end;

  // dashed patterns do not look ok  combined with round or squared caps
  // make it flat until a solution is found
  case FCurrentPen.Style of
    psDash, psDot, psDashDot, psDashDotDot:
      cap := CAIRO_LINE_CAP_BUTT
    else
      ;
  end;
  cairo_set_line_cap(pcr, cap);

  case FCurrentPen.JoinStyle of
    pjsRound: cairo_set_line_join(pcr, CAIRO_LINE_JOIN_ROUND);
    pjsBevel: cairo_set_line_join(pcr, CAIRO_LINE_JOIN_BEVEL);
    pjsMiter: cairo_set_line_join(pcr, CAIRO_LINE_JOIN_MITER);
  end;

end;

constructor TGtk3DeviceContext.Create(AWidget: PGtkWidget;
  const APaintEvent: Boolean);
var
  W: gint;
  H: gint;
  ACairo:pcairo_t;
  ARect: TGdkRectangle;
begin
  {$ifdef VerboseGtk3DeviceContext}
    DebugLn('TGtk3DeviceContext.Create (',
     ' WidgetHandle: ', dbghex(PtrInt(AWidget)),
     ' FromPaintEvent:',BoolToStr(APaintEvent),' )');
  {$endif}
  inherited Create;
  Gtk3AddDeviceContext(Self);
  FXorSurface := nil;
  FXorSnapshot := nil;
  FCanvasScaleFactor := 1;
  FvClipRect := Rect(0, 0, 0, 0);
  Window := nil;
  Parent := nil;
  ParentPixmap := nil;
  CairoSurface := nil;
  FCanRelease := False;
  FOwnsCairo := True;
  FOwnsSurface := False;
  FOpacity := $FF;
  FCurrentTextColor := clBlack;
  FBkColor := clWhite;
  FDCSaveCounter := 0;
  if AWidget = nil then
  begin
    //no need for ParentPixmap, this is Mem DC.
    CairoSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, 10, 10);
    FCairo := cairo_create(CairoSurface);
    FOwnsSurface := True;
  end else
  begin
    Parent := AWidget;
    if not APaintEvent then
    begin
      {avoid paints on null pixmaps !}
      W := gtk_widget_get_allocated_width(AWidget);
      H := gtk_widget_get_allocated_height(AWidget);
      if W <= 0 then W := 1;
      if H <= 0 then H := 1;
      CairoSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, W, H);
      FOwnsSurface := True;
      ParentPixmap := gdk_pixbuf_get_from_surface(CairoSurface, 0, 0, W, H);
      FCairo := cairo_create(CairoSurface);
    end else
    begin
      W := gtk_widget_get_allocated_width(AWidget);
      H := gtk_widget_get_allocated_height(AWidget);
      if W <= 0 then W := 1;
      if H <= 0 then H := 1;
      FCairo := gdk_cairo_create(gtk_widget_get_window(AWidget));
    end;
  end;
  if not FOwnsSurface then
    CairoSurface := cairo_get_target(FCairo);
  CreateObjects;
end;

constructor TGtk3DeviceContext.Create(AWindow: PGdkWindow;
  const APaintEvent: Boolean);
begin
  {$ifdef VerboseGtk3DeviceContext}
    DebugLn('TGtk3DeviceContext.Create (',
     ' WindowHandle: ', dbghex(PtrInt(AWindow)),
     ' FromPaintEvent:',BoolToStr(APaintEvent),' )');
  {$endif}
  inherited Create;
  Gtk3AddDeviceContext(Self);
  FDCSaveCounter := 0;
  FXorSurface := nil;
  FXorSnapshot := nil;
  FCanvasScaleFactor := 1;
  FvClipRect := Rect(0, 0, 0, 0);
  Parent := nil;
  ParentPixmap := nil;
  CairoSurface := nil;
  Window := AWindow;
  FOpacity := $FF;
  FOwnsSurface := False;
  FCanRelease := False;
  FOwnsCairo := True;

  FCurrentTextColor := clBlack;
  FBkColor := clWhite;
  FCairo := gdk_cairo_create(AWindow);
  gdk_cairo_set_source_window(FCairo, AWindow, 0, 0);
  CairoSurface := cairo_get_target(FCairo);
  CreateObjects;
end;

constructor TGtk3DeviceContext.CreateFromCairo(AWidget: PGtkWidget;
  ACairo: PCairo_t);
var
  AGdkRect: TGdkRectangle;
  W, H: Integer;
  ACanvasScale: gint;
  AMatrix: Tcairo_matrix_t;
  ABackRect: TRect;
begin
  {$ifdef VerboseGtk3DeviceContext}
    DebugLn('TGtk3DeviceContext.CreateFromCairo (',
     ' WidgetHandle: ', dbghex(PtrInt(AWidget)),
     ' FromPaintEvent:',BoolToStr(True),' )');
  {$endif}
  inherited Create;
  Gtk3AddDeviceContext(Self);
  FDCSaveCounter := 0;
  FXorSurface := nil;
  FXorSnapshot := nil;
  FCanvasScaleFactor := 1;
  FOwnsCairo := False;
  FOpacity := $FF;
  Window := nil;
  Parent := AWidget;
  ParentPixmap := nil;
  CairoSurface := nil;
  FOwnsSurface := False;
  FBackTarget := nil;
  FBackOriginX := 0;
  FBackOriginY := 0;
  FCurrentTextColor := clBlack;
  FBkColor := clWhite;
  gdk_cairo_get_clip_rectangle(ACairo, @AGdkRect);
  FvClipRect := RectFromGdkRect(AGdkRect);
  FCairo := ACairo;
  CairoSurface := cairo_get_target(FCairo);

  if cairo_surface_get_type(CairoSurface) in
     [CAIRO_SURFACE_TYPE_XLIB, CAIRO_SURFACE_TYPE_XCB] then
  begin
    ACanvasScale := gtk_widget_get_scale_factor(AWidget);
    W := AWidget^.get_allocated_width;
    H := AWidget^.get_allocated_height;
    if W <= 0 then W := 1;
    if H <= 0 then H := 1;
    FBackTarget  := ACairo;
    FBackOriginX := 0;
    FBackOriginY := 0;
    if IntersectRect(ABackRect, FvClipRect, Rect(0, 0, W, H)) then
    begin
      FBackOriginX := ABackRect.Left;
      FBackOriginY := ABackRect.Top;
      W := ABackRect.Right - ABackRect.Left;
      H := ABackRect.Bottom - ABackRect.Top;
    end;
    CairoSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, W * ACanvasScale, H * ACanvasScale);
    cairo_surface_set_device_scale(CairoSurface, ACanvasScale, ACanvasScale);
    cairo_surface_set_device_offset(CairoSurface, -FBackOriginX * ACanvasScale, -FBackOriginY * ACanvasScale);
    FCairo       := cairo_create(CairoSurface);
    FOwnsCairo   := True;
    FOwnsSurface := True;
  end;

  CreateObjects;
end;

destructor TGtk3DeviceContext.Destroy;
begin
  {$ifdef VerboseGtk3DeviceContext}
    DebugLn('TGtk3DeviceContext.Destroy ',dbgHex(PtrUInt(Self)));
  {$endif}
  Gtk3RemoveDeviceContext(Self);
  DeleteObjects;

  if FXorMode then
    RasterOp := R2_COPYPEN;

  if FDCSaveCounter > 0 then
    DebugLn('WARNING: TGtk3DeviceContext: Unpaired Cairo save/restore calls. Current count = ',dbgs(FDCSaveCounter),', but should be 0.');

  if FBackTarget <> nil then
  begin
    cairo_surface_flush(CairoSurface);
    cairo_save(FBackTarget);
    cairo_set_source_surface(FBackTarget, CairoSurface, 0, 0);
    cairo_set_operator(FBackTarget, CAIRO_OPERATOR_OVER);
    cairo_paint(FBackTarget);
    cairo_restore(FBackTarget);
    FBackTarget := nil;
  end;

  if FOwnsCairo and (FCairo <> nil) then
    cairo_destroy(FCairo);

  if FXorCairo <> nil then
  begin
    cairo_destroy(FXorCairo);
    FXorCairo := nil;
  end;
  if FXorSnapshot <> nil then
  begin
    cairo_surface_destroy(FXorSnapshot);
    FXorSnapshot := nil;
  end;
  if (ParentPixmap <> nil) then
    g_object_unref(ParentPixmap);
  if FOwnsSurface and (CairoSurface <> nil) then
    cairo_surface_destroy(CairoSurface);
  Parent := nil;
  FCairo := nil;
  ParentPixmap := nil;
  CairoSurface := nil;
  Window := nil;
  inherited Destroy;
end;

procedure TGtk3DeviceContext.CreateObjects;
var
  Matrix: Tcairo_matrix_t;
begin
  ScrollbarsOffset.X := 0;
  ScrollbarsOffset.Y := 0;
  WindowOrg.X := 0;
  WindowOrg.Y := 0;
  FMapMode := MM_TEXT;
  FWindowExt.X := 1;
  FWindowExt.Y := 1;
  FViewPortExt.X := 1;
  FViewPortExt.Y := 1;
  FViewPortOrg.X := 0;
  FViewPortOrg.Y := 0;
  FHasTransf := False;
  FLastPenX := 0;
  FLastPenY := 0;
  FBgBrush := nil; // created on demand
  FBkMode := TRANSPARENT;
  FClipRegion := nil;
  FClipStack := TFPList.Create;
  FSavedStateStack := TFPList.Create;
  FLastApplied := claNone;
  FScratchPen := TGtk3Pen.Create;
  FScratchPen.Context := Self;
  FScratchBrush := TGtk3Brush.Create;
  FScratchBrush.Context := Self;
  FCurrentImage := nil;
  FCurrentRegion := nil;
  FBrush := TGtk3Brush.Create;
  FBrush.Context := Self;
  FBrush.Color := clNone;
  FBrush.Style := BS_SOLID;
  FPen := TGtk3Pen.Create;
  FPen.Context := Self;
  FPen.Color := clBlack;
  FCurrentPen := FPen;
  FCurrentBrush := FBrush;
  FFont := nil;
  FCurrentFont := nil;
  FvImage := TGtk3Image.Create(nil, 1, 1, 8, CAIRO_FORMAT_ARGB32);
  FCurrentImage := FvImage;

  cairo_get_matrix(FCairo, @Matrix);
  // widget with menu or other non-client exclusions have offset in trasform matrix
  fncOrigin:=Point(round(Matrix.x0),round(Matrix.y0));
end;

procedure TGtk3DeviceContext.ForgetFont(const AFont: TGtk3Font);
var
  i: Integer;
  AReplacement: TGtk3Font;
begin
  if FFont <> AFont then
    AReplacement := FFont
  else
  begin
    AReplacement := nil;
    FFont := nil;
  end;
  if FCurrentFont = AFont then
    FCurrentFont := AReplacement;
  if Assigned(FSavedStateStack) then
    for i := 0 to FSavedStateStack.Count - 1 do
      if (FSavedStateStack[i] <> nil) and
        (PGtk3DCSavedState(FSavedStateStack[i])^.FontObj = AFont) then
        PGtk3DCSavedState(FSavedStateStack[i])^.FontObj := AReplacement;
end;

procedure TGtk3DeviceContext.DeleteObjects;
var
  i: Integer;
begin
  if Assigned(FCurrentFont) and (FCurrentFont.fContext = Self) then
    FCurrentFont.fContext := nil;
  if Assigned(FBrush) then
    FreeAndNil(FBrush);
  if Assigned(FPen) then
    FreeAndNil(FPen);
  if Assigned(FFont) then
    FreeAndNil(FFont);
  if Assigned(FScratchPen) then
    FreeAndNil(FScratchPen);
  if Assigned(FScratchBrush) then
    FreeAndNil(FScratchBrush);
  if Assigned(FvImage) then
    FreeAndNil(FvImage);
  if Assigned(FBgBrush) then
    FreeAndNil(FBgBrush);
  if FClipRegion <> nil then
  begin
    cairo_region_destroy(FClipRegion);
    FClipRegion := nil;
  end;
  if Assigned(FClipStack) then
  begin
    {Stack layout per save, [region_or_nil, WindowOrg.X, WindowOrg.Y]
     Only every 3rd entry (starting at 0) is a cairo_region, the other two
     are WindowOrg integer values cast to Pointer. zeljan}
    i := 0;
    while i < FClipStack.Count do
    begin
      if FClipStack[i] <> nil then
        cairo_region_destroy(Pcairo_region_t(FClipStack[i]));
      Inc(i, 3); // skip WindowOrg.X and WindowOrg.Y entries
    end;
    FClipStack.Clear;
    FreeAndNil(FClipStack);
  end;
  if Assigned(FSavedStateStack) then
  begin
    for i := 0 to FSavedStateStack.Count - 1 do
      if FSavedStateStack[i] <> nil then
        Dispose(PGtk3DCSavedState(FSavedStateStack[i]));
    FSavedStateStack.Clear;
    FreeAndNil(FSavedStateStack);
  end;
end;

procedure TGtk3DeviceContext.drawPixel(x, y: Integer; AColor: TColor);
var
  cx, cy: Integer;
begin
  cx := LToDX(x);
  cy := LToDY(y);
  SetSourceColor(AColor);
  cairo_new_path(pcr);
  cairo_rectangle(pcr, cx, cy, 1, 1);
  cairo_fill(pcr);
end;

function TGtk3DeviceContext.pcr: Pcairo_t;
begin
  Result := FXorCairo;
  if Result = nil then
    Result := FCairo;
end;

function TGtk3DeviceContext.getPixel(x, y: Integer): TColor;
var
  APixbuf: PGdkPixbuf;
  AData: PByte;
  APixelValue: Longint;
  ASurfaceWidth, ASurfaceHeight, ARowStride: Integer;
  AOutSize: Tcairo_rectangle_int_t;
  ARegion: Pcairo_region_t;
  pixels,row: pointer;
  stride,r,c:integer;

  st:Tcairo_surface_type_t;
  cr:Pcairo_t;
  img_surf,view:Pcairo_surface_t;
begin
  Result := 0;
  APixelValue := 0;

  if CairoSurface = nil then
    exit;

  cairo_surface_flush(CairoSurface);

  st := cairo_surface_get_type(CairoSurface);
  if st in [CAIRO_SURFACE_TYPE_XLIB, CAIRO_SURFACE_TYPE_XCB] then
  begin
    (* Allocate an image surface of a suitable size *)
    view:=cairo_surface_create_for_rectangle(CairoSurface,fncOrigin.X + LToDX(x) - PixelOffset, fncOrigin.Y + LToDY(y) - PixelOffset,1 + PixelOffset, 1 + PixelOffset);
    img_surf := cairo_image_surface_create(CAIRO_FORMAT_ARGB32, 1, 1);
    cr := cairo_create(img_surf);
    cairo_set_source_surface(cr, view, 0, 0);
    cairo_set_operator(cr, CAIRO_OPERATOR_SOURCE);
    cairo_paint(cr);
    cairo_surface_flush (img_surf);
    // cairo_surface_write_to_png(img_surf, 'image.png');
    cairo_destroy(cr);
    pixels := cairo_image_surface_get_data(img_surf);
    APixelValue:=PLongInt(pixels)^;
    cairo_surface_destroy(img_surf);
    cairo_surface_destroy(view);
  end else
  if st=CAIRO_SURFACE_TYPE_IMAGE then
  begin
    pixels := cairo_image_surface_get_data(CairoSurface);
    r := fncOrigin.Y + LToDY(Y) - FBackOriginY;
    c := fncOrigin.X + LToDX(X) - FBackOriginX;
    if Assigned(pixels) and ((FBackTarget = nil) or
      ((r >= 0) and (r < cairo_image_surface_get_height(CairoSurface)) and
       (c >= 0) and (c < cairo_image_surface_get_width(CairoSurface)))) then
    begin
     stride := cairo_image_surface_get_stride(CairoSurface);
     row:=pixels+r*stride;
     inc(row,c*sizeof(longint));
     APixelValue:=PLongInt(row)^;
    end;
  end;
  Result := ((APixelValue and $FF0000) shr 16) or
              (APixelValue and $00FF00) or
              ((APixelValue and $0000FF) shl 16);
end;


procedure TGtk3DeviceContext.drawRect(x1, y1, w, h: Integer; const AFill, ABorder: Boolean);
var
  aOp: Tcairo_operator_t;
  DevX, DevY, DevW, DevH: Integer;
begin
  EnsureDefaultOperator;
  DevX := LToDX(x1);
  DevY := LToDY(y1);
  DevW := LToDX(x1 + w) - DevX;
  DevH := LToDY(y1 + h) - DevY;
  cairo_rectangle(pcr, DevX + PixelOffset, DevY + PixelOffset,
    DevW - 2*PixelOffset, DevH - 2*PixelOffset);
  if AFill then
  begin
    ApplyBrush;
    if ABorder then
      cairo_fill_preserve(pcr)
    else
      cairo_fill(pcr);
  end;
  if ABorder then
  begin
    ApplyPen;
    cairo_stroke(pcr);
  end;
end;

procedure TGtk3DeviceContext.drawRoundRect(x, y, w, h, rx, ry: Integer);
begin
  RoundRect(x, y, w, h, rx, ry);
end;

procedure TGtk3DeviceContext.ApplyFontQualityToLayout(ALayout: PPangoLayout);
var
  AFontOpts: Pcairo_font_options_t;
  APangoContext: PPangoContext;
  IsFontLayout: Boolean;
begin
  if not Assigned(ALayout) or not Assigned(FCurrentFont) then
    Exit;
  APangoContext := ALayout^.get_context;
  IsFontLayout := ALayout = FCurrentFont.Layout;
  if IsFontLayout and (FCurrentFont.FAppliedQuality = FCurrentFont.FLogFont.lfQuality) and
    (FCurrentFont.FAppliedSerial = pango_context_get_serial(APangoContext)) then
    Exit;
  AFontOpts := cairo_font_options_create;
  case FCurrentFont.FLogFont.lfQuality of
    DRAFT_QUALITY:
    begin
      cairo_font_options_set_antialias(AFontOpts, CAIRO_ANTIALIAS_FAST);
      cairo_font_options_set_hint_style(AFontOpts, CAIRO_HINT_STYLE_SLIGHT);
    end;
    PROOF_QUALITY:
    begin
      cairo_font_options_set_antialias(AFontOpts, CAIRO_ANTIALIAS_GRAY);
      cairo_font_options_set_hint_style(AFontOpts, CAIRO_HINT_STYLE_FULL);
    end;
    NONANTIALIASED_QUALITY:
    begin
      cairo_font_options_set_antialias(AFontOpts, CAIRO_ANTIALIAS_NONE);
      cairo_font_options_set_hint_style(AFontOpts, CAIRO_HINT_STYLE_FULL);
    end;
    ANTIALIASED_QUALITY:
    begin
      cairo_font_options_set_antialias(AFontOpts, CAIRO_ANTIALIAS_DEFAULT);
      cairo_font_options_set_hint_style(AFontOpts, CAIRO_HINT_STYLE_DEFAULT);
    end;
    CLEARTYPE_QUALITY, CLEARTYPE_NATURAL_QUALITY:
    begin
      cairo_font_options_set_antialias(AFontOpts, CAIRO_ANTIALIAS_SUBPIXEL);
      cairo_font_options_set_hint_style(AFontOpts, CAIRO_HINT_STYLE_SLIGHT);
    end;
  else
    cairo_font_options_set_antialias(AFontOpts, CAIRO_ANTIALIAS_DEFAULT);
    cairo_font_options_set_hint_style(AFontOpts, CAIRO_HINT_STYLE_DEFAULT);
  end;
  pango_cairo_context_set_font_options(APangoContext, AFontOpts);
  cairo_font_options_destroy(AFontOpts);
  ALayout^.context_changed;
  if IsFontLayout then
  begin
    FCurrentFont.FAppliedQuality := FCurrentFont.FLogFont.lfQuality;
    FCurrentFont.FAppliedSerial := pango_context_get_serial(APangoContext);
  end;
end;

procedure TGtk3DeviceContext.drawText(x, y: Integer; AText: PChar; ALen: Integer;
  const ABgFilled: Boolean);
var
  ornt: Integer;
  tw: gint;
  OldStr: PChar;
  SafeStr: String;
  OldDPI: gdouble;
  IsVectorSurface: Boolean;
  AFontOpts: Pcairo_font_options_t;
  APangoContext: PPangoContext;
  SavedXorMode: Boolean;
  SavedXorROP: Integer;
  XorAMap: Tcairo_operator_t;
  ScaledDesc: PPangoFontDescription;
  ScaledH: Integer;
  NeedFontScale: Boolean;
begin
  if GetCurrentFont = nil then
    exit;
  SavedXorMode := FXorMode;
  SavedXorROP := FXorROP;
  FlushPendingXor;
  EnsureDefaultOperator;

  IsVectorSurface := cairo_surface_get_type(cairo_get_target(pcr)) in
    [CAIRO_SURFACE_TYPE_PDF, CAIRO_SURFACE_TYPE_PS, CAIRO_SURFACE_TYPE_SVG,
     CAIRO_SURFACE_TYPE_SCRIPT];
  OldDPI := 0;
  APangoContext := FCurrentFont.Layout^.get_context;
  if IsVectorSurface then
  begin
    AFontOpts := cairo_font_options_create;
    cairo_font_options_set_hint_style(AFontOpts, CAIRO_HINT_STYLE_NONE);
    pango_cairo_context_set_font_options(APangoContext, AFontOpts);
    cairo_font_options_destroy(AFontOpts);
    OldDPI := pango_cairo_context_get_resolution(APangoContext);
    pango_cairo_context_set_resolution(APangoContext, 72.0);
    FCurrentFont.Layout^.context_changed;
  end
  else
    ApplyFontQualityToLayout(FCurrentFont.Layout);

  ornt := Self.FCurrentFont.FLogFont.lfOrientation;

  //Skip set_text when unchanged, g_utf8_validate guards Pango
  //only broken input allocates.
  OldStr := pango_layout_get_text(FCurrentFont.Layout);
  if (Integer(StrLen(OldStr)) <> ALen) or
     ((ALen > 0) and (CompareByte(AText^, OldStr^, ALen) <> 0)) then
  begin
    if g_utf8_validate(AText, ALen, nil) then
      FCurrentFont.Layout^.set_text(AText, ALen)
    else
    begin
      SafeStr := Copy(AText, 1, ALen);
      UTF8FixBroken(SafeStr);
      FCurrentFont.Layout^.set_text(PChar(SafeStr), Length(SafeStr));
    end;
  end;

  ScaledDesc := nil;
  NeedFontScale := FHasTransf and (FWindowExt.Y <> 0) and
    (FViewPortExt.Y <> FWindowExt.Y) and
    (FCurrentFont.FLogFont.lfHeight <> 0);
  if NeedFontScale then
  begin
    ScaledH := MulDiv(Abs(FCurrentFont.FLogFont.lfHeight), Abs(FViewPortExt.Y), Abs(FWindowExt.Y));
    if ScaledH < 1 then
      ScaledH := 1;
    ScaledDesc := pango_font_description_copy(FCurrentFont.FHandle);
    pango_font_description_set_absolute_size(ScaledDesc, ScaledH * PANGO_SCALE);
    pango_layout_set_font_description(FCurrentFont.Layout, ScaledDesc);
  end;

  if ornt <> 0 then
  begin
    cairo_save(pcr);
    cairo_translate(pcr, LToDX(x), LToDY(y));
    cairo_rotate(pcr, -Pi * (ornt / 10) / 180);
    if ABgFilled then
    begin
      FCurrentFont.Layout^.get_pixel_size(@tw, nil);
      SetSourceColor(TColor(FBgBrush.Color));
      cairo_rectangle(pcr, 0, 0, tw, FCurrentFont.FMetricsHeight + FCurrentFont.FInternalLeading);
      cairo_fill(pcr);
    end;
    SetSourceColor(TColor(CurrentTextColor));
    cairo_move_to(pcr, 0, 0);
    pango_cairo_show_layout(pcr, FCurrentFont.Layout);
    cairo_restore(pcr);
  end
  else
  begin
    if ABgFilled then
    begin
      FCurrentFont.Layout^.get_pixel_size(@tw, nil);
      SetSourceColor(TColor(FBgBrush.Color));
      cairo_rectangle(pcr, LToDX(x), LToDY(y), tw, FCurrentFont.FMetricsHeight + FCurrentFont.FInternalLeading);
      cairo_fill(pcr);
    end;
    cairo_move_to(pcr, LToDX(x), LToDY(y));
    SetSourceColor(TColor(CurrentTextColor));
    pango_cairo_show_layout(pcr, FCurrentFont.Layout);
  end;

  if NeedFontScale then
  begin
    pango_layout_set_font_description(FCurrentFont.Layout, FCurrentFont.FHandle);
    pango_font_description_free(ScaledDesc);
  end;

  if IsVectorSurface then
  begin
    pango_cairo_context_set_resolution(FCurrentFont.Layout^.get_context, OldDPI);
    FCurrentFont.Layout^.context_changed;
  end;

  FLastApplied := claFontColor;

  if SavedXorMode then
  begin
    FXorROP := SavedXorROP;
    if SavedXorROP = R2_NOTXORPEN then
      XorAMap := CAIRO_OPERATOR_DIFFERENCE
    else
      XorAMap := CAIRO_OPERATOR_XOR;
    FXorMode := True;
    SetXorMode(FXorSurface, XorAMap);
  end;
end;

procedure TGtk3DeviceContext.drawEllipse(x, y, w, h: Integer; AFill, ABorder: Boolean);
var
  scale_x, scale_y: Double;
  DevX, DevY, DevX2, DevY2: Integer;
begin
  EnsureDefaultOperator;

  DevX := LToDX(x);
  DevY := LToDY(y);
  DevX2 := LToDX(x + w);
  DevY2 := LToDY(y + h);
  scale_x := (DevX2 - DevX) / 2.0;
  scale_y := (DevY2 - DevY) / 2.0;

  if (scale_x = 0) or (scale_y = 0) then
  begin
    if ABorder and ((scale_x <> 0) or (scale_y <> 0)) then
    begin
      ApplyPen;
      cairo_new_path(pcr);
      if scale_x = 0 then
      begin
        cairo_move_to(pcr, DevX + PixelOffset, Min(DevY, DevY2));
        cairo_line_to(pcr, DevX + PixelOffset, Max(DevY, DevY2) + 1);
      end else
      begin
        cairo_move_to(pcr, Min(DevX, DevX2), DevY + PixelOffset);
        cairo_line_to(pcr, Max(DevX, DevX2) + 1, DevY + PixelOffset);
      end;
      cairo_stroke(pcr);
    end;
    exit;
  end;

  cairo_save(pcr);
  cairo_translate(pcr, DevX + scale_x + PixelOffset, DevY + scale_y + PixelOffset);
  cairo_scale(pcr, scale_x, scale_y);

  cairo_new_path(pcr);
  cairo_arc(pcr, 0, 0, 1, 0, 2 * Pi);
  cairo_close_path(pcr);

  if AFill then
  begin
    ApplyBrush;
    if ABorder then
      cairo_fill_preserve(pcr)
    else
      cairo_fill(pcr);
  end;

  if ABorder then
  begin
    cairo_scale(pcr, 1 / scale_x, 1 / scale_y);
    ApplyPen;
    cairo_stroke(pcr);
  end;
  cairo_restore(pcr);
end;

procedure SwapRedBlueChannels(PixBuf: PGdkPixbuf);
var
  Pixels: PByte;
  x, y, RowStride, Width, Height, Channels: Integer;
  Temp: Byte;
begin
  if PixBuf = nil then
  begin
    DebugLn('ERROR: SwapRedBlueChannels: Pixbuf is nil!');
    Exit;
  end;

  Width := gdk_pixbuf_get_width(PixBuf);
  Height := gdk_pixbuf_get_height(PixBuf);
  RowStride := gdk_pixbuf_get_rowstride(PixBuf);
  Channels := gdk_pixbuf_get_n_channels(PixBuf);

  if Channels < 3 then
  begin
    DebugLn('ERROR: SwapRedBlueChannels: Pixbuf does not have enough color channels (expected at least 3).');
    Exit;
  end;

  Pixels := gdk_pixbuf_get_pixels(PixBuf);

  for y := 0 to Height - 1 do
  begin
    for x := 0 to Width - 1 do
    begin
      Temp := Pixels[x * Channels];
      Pixels[x * Channels] := Pixels[x * Channels + 2];
      Pixels[x * Channels + 2] := Temp;
    end;
    Inc(Pixels, RowStride);
  end;
end;

procedure TGtk3DeviceContext.drawSurface(targetRect: PRect;
  Surface: Pcairo_surface_t; sourceRect: PRect; aPixBuf: PGdkPixBuf;
  mask: PGdkPixBuf; maskRect: PRect);
var
  M: Tcairo_matrix_t;
begin
  {$IFDEF VerboseGtk3DeviceContext}
  DebugLn('TGtk3DeviceContext.DrawSurface ');
  {$ENDIF}
  {Use cairo_save/restore so that the existing clip eg viewport clip set by
   DoBeforeLCLPaint and/or GTK's draw-signal clip is preserved after this
   call.Old code used cairo_reset_clip which destroyed the viewport
   clip, allowing subsequent text drawing to bleed outside the widget.
   TODO: test on wayland}
  cairo_save(pcr);

  EnsureDefaultOperator;

  if (LToDX(targetRect^.Right) - LToDX(targetRect^.Left) <= 0) or
     (LToDY(targetRect^.Bottom) - LToDY(targetRect^.Top) <= 0) or
     (sourceRect^.Right - sourceRect^.Left <= 0) or
     (sourceRect^.Bottom - sourceRect^.Top <= 0) then
  begin
    cairo_restore(pcr);
    exit;
  end;

  with targetRect^ do
    cairo_rectangle(pcr, LToDX(Left), LToDY(Top), LToDX(Right) - LToDX(Left), LToDY(Bottom) - LToDY(Top));

  if (aPixBuf <> nil) and (Surface = nil) then
    gdk_cairo_set_source_pixbuf(pcr, aPixBuf, 0, 0)
  else
    cairo_set_source_surface(pcr, Surface, 0, 0);

  cairo_matrix_init_identity(@M);
  cairo_matrix_translate(@M, SourceRect^.Left, SourceRect^.Top);
  cairo_matrix_scale(@M,
    (sourceRect^.Right - sourceRect^.Left) / (LToDX(targetRect^.Right) - LToDX(targetRect^.Left)),
    (sourceRect^.Bottom - sourceRect^.Top) / (LToDY(targetRect^.Bottom) - LToDY(targetRect^.Top))
  );
  cairo_matrix_translate(@M, -LToDX(targetRect^.Left), -LToDY(targetRect^.Top));
  cairo_pattern_set_matrix(cairo_get_source(pcr), @M);

  //Use NEAREST filter for 1:1 scale to prevent bilinear blur
  if ((sourceRect^.Right - sourceRect^.Left) = (targetRect^.Right - targetRect^.Left)) and
     ((sourceRect^.Bottom - sourceRect^.Top) = (targetRect^.Bottom - targetRect^.Top)) then
    cairo_pattern_set_filter(cairo_get_source(pcr), CAIRO_FILTER_NEAREST);

  cairo_clip(pcr);
  if FOpacity < $FF then
    cairo_paint_with_alpha(pcr, FOpacity / 255)
  else
    cairo_paint(pcr);

  cairo_restore(pcr);
end;

procedure TGtk3DeviceContext.drawImage(targetRect: PRect; image: PGdkPixBuf;
  sourceRect: PRect; mask: PGdkPixBuf; maskRect: PRect);
begin
  {$IFDEF VerboseGtk3DeviceContext}
  DebugLn('TGtk3DeviceContext.DrawImage ');
  {$ENDIF}

  EnsureDefaultOperator;

  gdk_cairo_set_source_pixbuf(pcr, Image, 0, 0);

  with targetRect^ do
    cairo_rectangle(pcr, LToDX(Left), LToDY(Top), LToDX(Right) - LToDX(Left), LToDY(Bottom) - LToDY(Top));

  cairo_pattern_set_filter(cairo_get_source(pcr), CAIRO_FILTER_NEAREST);
  cairo_paint(pcr);
end;

procedure TGtk3DeviceContext.drawImage1(targetRect: PRect; image: PGdkPixBuf;
  sourceRect: PRect; mask: PGdkPixBuf; maskRect: PRect);
var
  M: Tcairo_matrix_t;
  MaskSurface: Pcairo_surface_t;
  MaskPattern: Pcairo_pattern_t;
  DstW, DstH: Double;
  SrcW, SrcH: Double;

  function BuildMaskA8: Pcairo_surface_t;
  var
    MaskW, MaskH, MaskInStride, MaskOutStride, MaskCols: gint;
    MaskInPixels, MaskOutPixels: PByte;
    InRow, OutRow: PByte;
    X, Y, ByteIdx, BitIdx, BytesPerPix: Integer;
    Bit: Byte;
  begin
    Result := nil;
    if mask = nil then
      exit;

    MaskInStride := mask^.get_rowstride;
    MaskInPixels := PByte(mask^.get_pixels);
    MaskH := mask^.get_height;
    MaskCols := mask^.get_width;

    if (MaskCols > 1) and (MaskInStride div MaskCols >= 1) then
    begin
      BytesPerPix := MaskInStride div MaskCols;
      MaskW := MaskCols;
    end else
    begin
      BytesPerPix := 0;
      MaskW := MaskInStride * 8;
    end;

    if MaskW > Image^.get_width then
      MaskW := Image^.get_width;

    if MaskW <= 0 then
      exit;

    Result := cairo_image_surface_create(CAIRO_FORMAT_A8, MaskW, MaskH);

    if cairo_surface_status(Result) <> CAIRO_STATUS_SUCCESS then
    begin
      cairo_surface_destroy(Result);
      exit(nil);
    end;

    cairo_surface_flush(Result);
    MaskOutStride := cairo_image_surface_get_stride(Result);
    MaskOutPixels := PByte(cairo_image_surface_get_data(Result));

    for Y := 0 to MaskH - 1 do
    begin
      InRow := MaskInPixels + Y * MaskInStride;
      OutRow := MaskOutPixels + Y * MaskOutStride;
      if BytesPerPix > 0 then
      begin
        for X := 0 to MaskW - 1 do
          if InRow[X * BytesPerPix] >= 128 then
            OutRow[X] := $00
          else
            OutRow[X] := $FF;
      end else
      begin
        for X := 0 to MaskW - 1 do
        begin
          ByteIdx := X shr 3;
          BitIdx := 7 - (X and 7);
          Bit := (InRow[ByteIdx] shr BitIdx) and 1;
          if Bit = 0 then
            OutRow[X] := $FF
          else
            OutRow[X] := $00;
        end;
      end;
    end;

    cairo_surface_mark_dirty(Result);
  end;

begin
  {$IFDEF VerboseGtk3DeviceContext}
  DebugLn('TGtk3DeviceContext.DrawImage ');
  {$ENDIF}

  //preserve existing clip, see drawSurface comment
  cairo_save(pcr);

  EnsureDefaultOperator;
  gdk_cairo_set_source_pixbuf(pcr, Image, 0, 0);

  with targetRect^ do
    cairo_rectangle(pcr, LToDX(Left), LToDY(Top), LToDX(Right) - LToDX(Left), LToDY(Bottom) - LToDY(Top));

  DstW := LToDX(targetRect^.Right) - LToDX(targetRect^.Left);
  DstH := LToDY(targetRect^.Bottom) - LToDY(targetRect^.Top);
  SrcW := sourceRect^.Right - sourceRect^.Left;
  SrcH := sourceRect^.Bottom - sourceRect^.Top;

  cairo_matrix_init_identity(@M);
  cairo_matrix_translate(@M, SourceRect^.Left, SourceRect^.Top);
  cairo_matrix_scale(@M, SrcW / DstW, SrcH / DstH);
  cairo_matrix_translate(@M, -LToDX(targetRect^.Left), -LToDY(targetRect^.Top));

  cairo_pattern_set_matrix(cairo_get_source(pcr), @M);

  //Use NEAREST filter for 1:1 scale to prevent bilinear blur
  if (SrcW = DstW) and (SrcH = DstH) then
    cairo_pattern_set_filter(cairo_get_source(pcr), CAIRO_FILTER_NEAREST);

  cairo_clip(pcr);
  if Assigned(mask) then
  begin
    MaskSurface := BuildMaskA8;
    if MaskSurface <> nil then
    begin
      MaskPattern := cairo_pattern_create_for_surface(MaskSurface);
      cairo_pattern_set_matrix(MaskPattern, @M);
      cairo_mask(pcr, MaskPattern);
      cairo_pattern_destroy(MaskPattern);
      cairo_surface_destroy(MaskSurface);
    end else
      cairo_paint(pcr);
  end else
    cairo_paint(pcr);
  cairo_restore(pcr);
end;

procedure TGtk3DeviceContext.drawPixmap(p: PPoint; pm: PGdkPixbuf; sr: PRect);
var
  ASurface: Pcairo_surface_t;
  AData: PByte;
begin
  {$IFDEF VerboseGtk3DeviceContext}
  DebugLn('TGtk3DeviceContext.DrawPixmap ');
  {$ENDIF}

  if pm = nil then
    Exit;

  EnsureDefaultOperator;

  AData := PByte(gdk_pixbuf_get_pixels(pm));

  ASurface := cairo_image_surface_create_for_data(AData, CAIRO_FORMAT_ARGB32,
    gdk_pixbuf_get_width(pm), gdk_pixbuf_get_height(pm), gdk_pixbuf_get_rowstride(pm));

  if cairo_surface_status(ASurface) <> CAIRO_STATUS_SUCCESS then
  begin
    cairo_surface_destroy(ASurface);
    DebugLn('TGtk3DeviceContext.drawPixmap() error. cairo_surface_status() returned bad status.');
    Exit;
  end;

  cairo_set_source_surface(pcr, ASurface, LToDX(p^.X), LToDY(p^.Y));

  if FOpacity < $FF then
    cairo_paint_with_alpha(pcr, FOpacity / 255)
  else
    cairo_paint(pcr);
  cairo_surface_destroy(ASurface);
end;

procedure TGtk3DeviceContext.drawArcChordPie(x1,y1,x2,y2,aSx,aSy,aEx,aEy: Integer; const AShape: TGtk3ArcShape);
var
  dx1, dy1, dx2, dy2: Double;
  dsx, dsy, dex, dey: Double;
  dcx, dcy, drx, dry: Double;
  startAngle, endAngle: Double;
  dLeft, dTop, dRight, dBot: Double;
  xInverted, yInverted, useArcCW: Boolean;
begin
  EnsureDefaultOperator;
  dx1 := LToDX(x1);
  dy1 := LToDY(y1);
  dx2 := LToDX(x2);
  dy2 := LToDY(y2);
  dsx := LToDX(aSx);
  dsy := LToDY(aSy);
  dex := LToDX(aEx);
  dey := LToDY(aEy);
  if dx1 < dx2 then
  begin
    dLeft := dx1;
    dRight := dx2;
  end else
  begin
    dLeft := dx2;
    dRight := dx1;
  end;
  if dy1 < dy2 then
  begin
    dTop := dy1;
    dBot := dy2;
  end else
  begin
    dTop := dy2;
    dBot := dy1;
  end;

  drx := (dRight - dLeft) / 2.0;
  dry := (dBot - dTop) / 2.0;
  if (drx < 0.5) or (dry < 0.5) then
    exit;

  dcx := dLeft + drx;
  dcy := dTop + dry;

  xInverted := (FWindowExt.X <> 0) and (FViewPortExt.X <> 0) and ((FWindowExt.X < 0) <> (FViewPortExt.X < 0));
  yInverted := (FWindowExt.Y <> 0) and (FViewPortExt.Y <> 0) and ((FWindowExt.Y < 0) <> (FViewPortExt.Y < 0));

  //writeln('DC: drawArcChordPie: xinverted ',xinverted,' yinverted=',yinverted);
  useArcCW := xInverted xor yInverted;
  startAngle := ArcTan2((dsy - dcy) / dry, (dsx - dcx) / drx);
  endAngle := ArcTan2((dey - dcy) / dry, (dex - dcx) / drx);

  cairo_save(pcr);
  cairo_translate(pcr, dcx + PixelOffset, dcy + PixelOffset);
  cairo_scale(pcr, drx, dry);
  cairo_new_path(pcr);
  if useArcCW then
  begin
    if endAngle < startAngle then
      endAngle := endAngle + 2.0 * Pi;
    cairo_arc(pcr, 0, 0, 1, startAngle, endAngle);
  end else
  begin
    if endAngle > startAngle then
      endAngle := endAngle - 2.0 * Pi;
    cairo_arc_negative(pcr, 0, 0, 1, startAngle, endAngle);
  end;
  case AShape of
    asChord: cairo_close_path(pcr);
    asPie:
    begin
      cairo_line_to(pcr, 0, 0);
      cairo_close_path(pcr);
    end;
  end;

  cairo_scale(pcr, 1.0/drx, 1.0/dry);

  if AShape = asArc then
  begin
    ApplyPen;
    cairo_stroke(pcr);
  end else
    FillAndStroke;
  cairo_restore(pcr);
end;

procedure TGtk3DeviceContext.drawArcChordPieAngle(x1,y1,x2,y2,angle1_16,angle2_16: Integer; const AShape: TGtk3ArcShape);
var
  dx1, dy1, dx2, dy2: Double;
  dcx, dcy, drx, dry: Double;
  dLeft, dTop, dRight, dBot: Double;
  startAngle, endAngle, ts, te, signX, signY: Double;
  xInverted, yInverted, useArcCW: Boolean;
begin
  EnsureDefaultOperator;
  dx1 := LToDX(x1);
  dy1 := LToDY(y1);
  dx2 := LToDX(x2);
  dy2 := LToDY(y2);
  if dx1 < dx2 then
  begin
    dLeft := dx1;
    dRight := dx2;
  end else
  begin
    dLeft := dx2;
    dRight := dx1;
  end;
  if dy1 < dy2 then
  begin
    dTop := dy1;
    dBot := dy2;
  end else
  begin
    dTop := dy2;
    dBot := dy1;
  end;

  drx := (dRight - dLeft) / 2.0;
  dry := (dBot - dTop) / 2.0;
  if (drx < 0.5) or (dry < 0.5) then
    exit;
  dcx := dLeft + drx;
  dcy := dTop + dry;

  xInverted := (FWindowExt.X <> 0) and (FViewPortExt.X <> 0) and ((FWindowExt.X < 0) <> (FViewPortExt.X < 0));
  yInverted := (FWindowExt.Y <> 0) and (FViewPortExt.Y <> 0) and ((FWindowExt.Y < 0) <> (FViewPortExt.Y < 0));

  useArcCW := xInverted xor yInverted xor (angle2_16 < 0);
  if xInverted then
    signX := -1.0
  else
    signX := 1.0;
  if yInverted then
    signY := -1.0
  else
    signY := 1.0;
  ts := angle1_16 * Pi / (16.0 * 180.0);
  te := (angle1_16 + angle2_16) * Pi / (16.0 * 180.0);
  startAngle := ArcTan2(-Sin(ts) * signY, Cos(ts) * signX);
  endAngle := ArcTan2(-Sin(te) * signY, Cos(te) * signX);

  cairo_save(pcr);
  cairo_translate(pcr, dcx + PixelOffset, dcy + PixelOffset);
  cairo_scale(pcr, drx, dry);
  cairo_new_path(pcr);

  if useArcCW then
  begin
    if endAngle < startAngle then
      endAngle := endAngle + 2.0 * Pi;
    cairo_arc(pcr, 0, 0, 1, startAngle, endAngle);
  end else
  begin
    if endAngle > startAngle then
      endAngle := endAngle - 2.0 * Pi;
    cairo_arc_negative(pcr, 0, 0, 1, startAngle, endAngle);
  end;
  case AShape of
    asChord: cairo_close_path(pcr);
    asPie:
    begin
      cairo_line_to(pcr, 0, 0);
      cairo_close_path(pcr);
    end;
  end;
  cairo_scale(pcr, 1.0/drx, 1.0/dry);
  if AShape = asArc then
  begin
    ApplyPen;
    cairo_stroke(pcr);
  end else
    FillAndStroke;
  cairo_restore(pcr);
end;

procedure TGtk3DeviceContext.drawPolyLine(P: PPoint; NumPts: Integer);
var
  i: Integer;
begin
  EnsureDefaultOperator;
  ApplyPen;
  cairo_move_to(pcr, LToDX(P[0].X) + PixelOffset, LToDY(P[0].Y) + PixelOffset);
  for i := 1 to NumPts-1 do
    cairo_line_to(pcr, LToDX(P[i].X) + PixelOffset, LToDY(P[i].Y) + PixelOffset);
  cairo_stroke(pcr);
end;

procedure TGtk3DeviceContext.drawPolygon(P: PPoint; NumPts: Integer;
  FillRule: Integer; AFill, ABorder: Boolean);
var
  i: Integer;
begin
  EnsureDefaultOperator;

  cairo_new_path(pcr);

  cairo_move_to(pcr, LToDX(P[0].X) + PixelOffset, LToDY(P[0].Y) + PixelOffset);

  for i := 1 to NumPts - 1 do
    cairo_line_to(pcr, LToDX(P[i].X) + PixelOffset, LToDY(P[i].Y) + PixelOffset);

  cairo_close_path(pcr);

  if AFill then
  begin
    ApplyBrush;
    cairo_set_fill_rule(pcr, Tcairo_fill_rule_t(FillRule));
    if ABorder then
      cairo_fill_preserve(pcr)
    else
      cairo_fill(pcr);
  end;

  if ABorder then
  begin
    ApplyPen;
    cairo_stroke(pcr);
  end;
end;

procedure TGtk3DeviceContext.drawPolyBezier(P: PPoint; NumPoints: Integer; Filled, Continuous: Boolean);
var
  MaxIndex, i: Integer;
  bFill, bBorder: Boolean;
begin
  // 3 points per curve + a starting point for the first curve
  if NumPoints < 4 then
    Exit;

  bFill := CurrentBrush.Style <> BS_NULL;
  bBorder := CurrentPen.Style <> psClear;

  MaxIndex := NumPoints - 3 - Ord(not Continuous);

  EnsureDefaultOperator;

  // Start drawing
  i := 0;
  while i <= MaxIndex do
  begin
    if i = 0 then
    begin
      cairo_move_to(pcr, LToDX(P[i].X) + PixelOffset, LToDY(P[i].Y) + PixelOffset);
      Inc(i);
    end
    else if not Continuous then
    begin
      cairo_line_to(pcr, LToDX(P[i].X) + PixelOffset, LToDY(P[i].Y) + PixelOffset);
      Inc(i);
    end;

    cairo_curve_to(pcr, LToDX(P[i].X) + PixelOffset, LToDY(P[i].Y) + PixelOffset,
      LToDX(P[i + 1].X) + PixelOffset, LToDY(P[i + 1].Y) + PixelOffset, LToDX(P[i + 2].X) + PixelOffset, LToDY(P[i + 2].Y) + PixelOffset);
    Inc(i, 3);
  end;

  if Filled then
  begin
    cairo_close_path(pcr);
    if bFill then
    begin
      ApplyBrush;
      cairo_fill_preserve(pcr);
    end;
  end;

  if bBorder then
  begin
    ApplyPen;
    cairo_stroke(pcr);
  end
  else
    cairo_new_path(pcr); {clear path if no border is drawn}
end;

procedure TGtk3DeviceContext.eraseRect(ARect: PRect);
begin
  // cairo_surface_
end;

procedure TGtk3DeviceContext.fillRect(ARect: PRect; ABrush: HBRUSH);
begin
  with ARect^ do
    fillRect(Left, Top, Right - Left, Bottom - Top, ABrush);
end;

procedure TGtk3DeviceContext.fillRect(x, y, w, h: Integer; ABrush: HBRUSH);
const
  cMonoPatternAlpha = 1.0;
var
  ATempBrush: TGtk3Brush;
  DevX, DevY, DevW, DevH: Integer;
  PatMatrix: Tcairo_matrix_t;
  MonoR, MonoG, MonoB: Double;
begin
  {$ifdef VerboseGtk3DeviceContext}
  //DebugLn('TGtk3DeviceContext.fillRect ',Format('x %d y %d w %d h %d',[x, y, w, h]));
  {$endif}

  EnsureDefaultOperator;

  //Real fix for issue #42082 flush thick-pen accumulated sub-paths with pen colour
  if (fCurrentPen.Width > 1) and (cairo_has_current_point(pcr) <> 0) then
  begin
    ApplyPen;
    cairo_stroke(pcr);
  end
  else
    cairo_new_path(pcr);
  if ABrush <> 0 then
  begin
    ATempBrush := FCurrentBrush;
    CurrentBrush := TGtk3Brush(ABrush);
  end
  else
    ATempBrush := FCurrentBrush;

  DevX := LToDX(x);
  DevY := LToDY(y);
  DevW := LToDX(x + w) - DevX;
  DevH := LToDY(y + h) - DevY;

  if (CurrentBrush.Style = BS_PATTERN) and CurrentBrush.MonoPattern
     and Assigned(CurrentBrush.brush_pattern) then
  begin
    cairo_matrix_init_identity(@PatMatrix);
    cairo_pattern_set_matrix(CurrentBrush.brush_pattern, @PatMatrix);
    cairo_save(pcr);
    ColorToCairoRGB(TColor(FCurrentTextColor), MonoR, MonoG, MonoB);
    cairo_set_source_rgba(pcr, MonoR, MonoG, MonoB, cMonoPatternAlpha);
    cairo_rectangle(pcr, DevX, DevY, DevW, DevH);
    cairo_clip(pcr);
    cairo_mask(pcr, CurrentBrush.brush_pattern);
    cairo_restore(pcr);
    CurrentBrush := ATempBrush;
    Exit;
  end;

  applyBrush;

  if (w = 1) or (h = 1) then // #42049
  begin
    cairo_rectangle(pcr, DevX + PixelOffset, DevY + PixelOffset, DevW, DevH);
    cairo_fill(pcr);
  end
  else // original solution, ref.to #36374
  begin
    cairo_rectangle(pcr, DevX + PixelOffset, DevY + PixelOffset, DevW - 1, DevH - 1);
    if (CurrentBrush.Style <> BS_NULL) then
    begin
      cairo_fill_preserve(pcr); // Preserve path for border
      // Must paint border, filling is not enough
      SetSourceColor(FCurrentBrush.Color);
      cairo_set_line_width(pcr, 1);
      cairo_set_dash(pcr, nil, 0, 0);
      cairo_stroke(pcr);
    end;
  end;
  CurrentBrush := ATempBrush;
end;

procedure TGtk3DeviceContext.fillRect(x, y, w, h: Integer);
begin
  fillRect(x, y, w, h , 0);
end;

procedure TGtk3DeviceContext.FillAndStroke;
begin
  if Assigned(FCurrentBrush) and (FCurrentBrush.Style <> BS_NULL) then
  begin
    ApplyBrush;
    if Assigned(FCurrentPen) and (FCurrentPen.Style = psClear) then
      cairo_fill(pcr)
    else
      cairo_fill_preserve(pcr);
  end;
  if Assigned(FCurrentPen) and (FCurrentPen.Style <> psClear) then
  begin
    ApplyPen;
    cairo_stroke(pcr);
  end;
end;

procedure TGtk3DeviceContext.EllipseArcPath(CX, CY, RX, RY: Double; Angle1, Angle2: Double; Clockwise, Continuous: Boolean);
begin
  if (RX = 0) or (RY = 0) then // Avoid zero scale issues
    Exit;

  EnsureDefaultOperator;

  cairo_translate(pcr, CX, CY);
  cairo_scale(pcr, RX, RY);

  if not Continuous then
    cairo_move_to(pcr, cos(Angle1), sin(Angle1));

  if Clockwise then
    cairo_arc(pcr, 0, 0, 1, Angle1, Angle2)
  else
    cairo_arc_negative(pcr, 0, 0, 1, Angle1, Angle2);

  cairo_scale(pcr, 1 / RX, 1 / RY);
  cairo_translate(pcr, -CX, -CY);
end;

function TGtk3DeviceContext.RoundRect(X1, Y1, X2, Y2: Integer; RX, RY: Integer): Boolean;
var
  DX1, DY1, DX2, DY2, drx, dry: Double;
begin
  Result := False;
  DX1 := LToDX(X1) + PixelOffset;
  DY1 := LToDY(Y1) + PixelOffset;
  DX2 := LToDX(X2) + PixelOffset;
  DY2 := LToDY(Y2) + PixelOffset;
  drx := (LToDX(X1 + RX) - LToDX(X1)) / 2.0;
  dry := (LToDY(Y1 + RY) - LToDY(Y1)) / 2.0;

  cairo_new_path(pcr);
  cairo_move_to(pcr, DX1+dRX, DY1);
  cairo_line_to(pcr, DX2-dRX-PixelOffset, DY1);
  EllipseArcPath(DX2-dRX-PixelOffset, DY1+dRY, dRX, dRY, -PI/2, 0, True, True);

  cairo_line_to(pcr, DX2-PixelOffset, DY2-dRY-PixelOffset);
  EllipseArcPath(DX2-dRX-PixelOffset, DY2-dRY-PixelOffset, dRX, dRY, 0, PI/2, True, True);
  cairo_line_to(pcr, DX1+dRX, DY2-PixelOffset);
  EllipseArcPath(DX1+dRX, DY2-dRY-PixelOffset, dRX, dRY, PI/2, PI, True, True);
  cairo_line_to(pcr, DX1, DY1+dRX);
  EllipseArcPath(DX1+dRX, DY1+dRY, dRX, dRY, PI, PI*1.5, True, True);
  cairo_close_path(pcr);

  FillAndStroke;
  Result := True;
end;

function TGtk3DeviceContext.drawFrameControl(arect:TRect;uType,uState:cardinal):boolean;
var
  Context: PGtkStyleContext;
  path:PGtkwIdgetPath;
  w:PgtkWidget;
  State: TGtkStateFlags;
  aOldAntiAlias: Tcairo_antialias_t;
  dL, dT, dR, dB, dW, dH, t: Integer;
begin

  Result := False;
  w:=nil;

  case uType of
    DFC_BUTTON,DFC_CAPTION:
    begin
      if (uState and $1F) in [DFCS_BUTTONCHECK, DFCS_BUTTON3STATE] then
        w := GetStyleWidget(lgsCheckbox)
      else
      if (uState and DFCS_BUTTONRADIO) <> 0 then
        w := GetStyleWidget(lgsRadiobutton)
      else
        w := GetStyleWidget(lgsButton);
    end;
    DFC_MENU:
      w:=GetStyleWidget(lgsMenu);
  else
    w:=GetStyleWidget(lgsDefault);
  end;

  if not Assigned(w) then exit;

  EnsureDefaultOperator;
  Context:=w^.get_style_context;
  Context^.save;

  State := GTK_STATE_FLAG_NORMAL;
  if (uState and DFCS_PUSHED) <> 0 then
    Include(State, GTK_STATE_FLAG_ACTIVE);
  if (uState and DFCS_INACTIVE) <> 0 then
    Include(State, GTK_STATE_FLAG_INSENSITIVE);
  if (uState and DFCS_HOT) <> 0 then
    Include(State, GTK_STATE_FLAG_PRELIGHT);
  if (uState and DFCS_CHECKED) <> 0 then
  begin
    Include(State, GTK_STATE_FLAG_CHECKED);
    Include(State, GTK_STATE_FLAG_ACTIVE);
  end;
  gtk_style_context_set_state(Context, State);

  path := w^.get_path;

  dL := LToDX(aRect.Left);
  dT := LToDY(aRect.Top);
  dR := LToDX(aRect.Right);
  dB := LToDY(aRect.Bottom);

  if dL > dR then
  begin
    t := dL;
    dL := dR;
    dR := t;
  end;
  if dT > dB then
  begin
    t := dT;
    dT := dB;
    dB := t;
  end;
  dW := dR - dL;
  dH := dB - dT;

  if (uState and $1F) in [DFCS_BUTTONCHECK, DFCS_BUTTON3STATE] then
  begin
    aOldAntiAlias := cairo_get_antialias(pcr);
    cairo_set_antialias(pcr, CAIRO_ANTIALIAS_BEST);
    gtk_render_background(Context, pcr, dL, dT, dW, dH);
    gtk_render_frame(Context, pcr, dL, dT, dW, dH);
    gtk_render_check(Context, pcr, dL, dT, dW, dH);
    cairo_set_antialias(pcr, aOldAntiAlias);
  end else
  if (uState and DFCS_BUTTONRADIO) <> 0 then
  begin
    aOldAntiAlias := cairo_get_antialias(pcr);
    cairo_set_antialias(pcr, CAIRO_ANTIALIAS_BEST);
    gtk_render_background(Context, pcr, dL, dT, dW, dH);
    gtk_render_frame(Context, pcr, dL, dT, dW, dH);
    gtk_render_option(Context, pcr, dL, dT, dW, dH);
    cairo_set_antialias(pcr, aOldAntiAlias);
  end else
  begin
    gtk_render_background(Context, pcr, dL, dT, dW, dH);
    gtk_render_frame(Context, pcr, dL, dT, dW, dH);
  end;
  Context^.restore;

  Result := True;
end;

function TGtk3DeviceContext.drawFocusRect(const aRect: TRect): boolean;
var
  X1, Y1, X2, Y2, i, t: Integer;
begin
  Result := False;
  if not Assigned(pcr) then
    Exit;
  X1 := LToDX(aRect.Left);
  Y1 := LToDY(aRect.Top);
  X2 := LToDX(aRect.Right);
  Y2 := LToDY(aRect.Bottom);

  if X1 > X2 then
  begin
    t := X1;
    X1 := X2;
    X2 := t;
  end;

  if Y1 > Y2 then
  begin
    t := Y1;
    Y1 := Y2;
    Y2 := t;
  end;

  if (X2 <= X1) or (Y2 <= Y1) then
    Exit;
  cairo_save(pcr);
  cairo_set_antialias(pcr, CAIRO_ANTIALIAS_NONE);
  cairo_set_operator(pcr, CAIRO_OPERATOR_DIFFERENCE);
  cairo_set_source_rgb(pcr, 1, 1, 1);
  cairo_new_path(pcr);
  i := X1;
  while i < X2 do
  begin
    cairo_rectangle(pcr, i, Y1, 1, 1);
    cairo_rectangle(pcr, i, Y2 - 1, 1, 1);
    Inc(i, 2);
  end;
  i := Y1 + 2;
  while i < Y2 - 1 do
  begin
    cairo_rectangle(pcr, X1, i, 1, 1);
    cairo_rectangle(pcr, X2 - 1, i, 1, 1);
    Inc(i, 2);
  end;
  cairo_fill(pcr);
  cairo_restore(pcr);
  Result := True;
end;

function TGtk3DeviceContext.getBpp: integer;
var
  AVisual: PGdkVisual;
begin
  if (Parent <> nil) and (Parent^.get_has_window) then
  begin
    AVisual := gdk_window_get_visual(Parent^.get_window);
    Result := gdk_visual_get_bits_per_rgb(AVisual);
  end else
  if (ParentPixmap <> nil) and (Parent = nil) then
  begin
    Result := ParentPixmap^.get_bits_per_sample;
  end else
  begin
    AVisual := gdk_window_get_visual(gdk_get_default_root_window);
    Result := gdk_visual_get_bits_per_rgb(AVisual);
  end;
end;

function TGtk3DeviceContext.getDepth: integer;
var
  AVisual: PGdkVisual;
begin
  Result := 0;
  if (Parent <> nil) and Gtk3IsGdkWindow(Parent^.get_window) then
  begin
    AVisual := gdk_window_get_visual(Parent^.get_window);
    if Gtk3IsGdkVisual(AVisual) then
    begin
      Result := gdk_visual_get_depth(AVisual);
      exit;
    end;
  end;
  AVisual := gdk_window_get_visual(gdk_get_default_root_window);
  if Gtk3IsGdkVisual(AVisual) then
    Result := gdk_visual_get_depth(AVisual);
end;

function TGtk3DeviceContext.getDeviceSize: TPoint;
begin
  Result := Point(0 , 0);
  if Parent <> nil then
  begin
    Result.y := Parent^.get_allocated_height;
    Result.x := Parent^.get_allocated_width;
  end else
  if ParentPixmap <> nil then
  begin
    Result.y := ParentPixmap^.height;
    Result.x := ParentPixmap^.width;
  end else
  if Gtk3IsGdkWindow(Window) then
  begin
    Result.X := Window^.get_width;
    Result.y := Window^.get_height;
  end;
end;

function TGtk3DeviceContext.LineTo(X, Y: Integer): Boolean;
var
  X0, Y0,dx,dy:integer;
begin
  if not Assigned(pcr) then
    exit(False);
  X := LToDX(X);
  Y := LToDY(Y);
  EnsureDefaultOperator;
  ApplyPen;

  if FXorMode then
  begin
    cairo_new_path(pcr);
    if fCurrentPen.Width <= 1 then
    begin
      cairo_move_to(pcr, FLastPenX + PixelOffset, FLastPenY + PixelOffset);
      cairo_line_to(pcr, X + PixelOffset, Y + PixelOffset);
      cairo_stroke(pcr);
      FLastPenX := X;
      FLastPenY := Y;
    end else
    begin
      cairo_move_to(pcr, FLastPenX, FLastPenY);
      cairo_line_to(pcr, X + PixelOffset, Y + PixelOffset);
      cairo_stroke(pcr);
      FLastPenX := X + PixelOffset;
      FLastPenY := Y + PixelOffset;
    end;
    Result := True;
    Exit;
  end;

  if fCurrentPen.Width<=1 then // optimizations
  begin
   { if (cairo_has_current_point(pcr)<>0) then
      cairo_get_current_point(pcr, @FLastPenX, @FLastPenY);}
    X0:=round(FLastPenX);
    Y0:=round(FLastPenY);
    dx:=X-X0;
    dy:=Y-Y0;

    if (dx=0) and (dy=0) then exit;

    if (dx=0) then
    begin
      if dy>0 then
      begin
        cairo_move_to(pcr,X+PixelOffset,Y0);
        cairo_line_to(pcr,X+PixelOffset,Y);
      end else
      begin
        cairo_move_to(pcr,X+PixelOffset,Y0+1);
        cairo_line_to(pcr,X+PixelOffset,Y+1);
      end;
    end else
    if (dy=0) then
    begin
      if dx>0 then
      begin
        cairo_move_to(pcr,X0,Y+PixelOffset);
        cairo_line_to(pcr,X,Y+PixelOffset);
      end else
      begin
        cairo_move_to(pcr,X0+1,Y+PixelOffset);
        cairo_line_to(pcr,X+1,Y+PixelOffset);
      end;
    end else
    if abs(dx)=abs(dy) then
    begin
      // here is required more Cairo magic
      if (dx>0) and (dy>0) then
      begin
        cairo_move_to(pcr,FLastPenX-PixelOffset,FLastPenY-PixelOffset);
        cairo_line_to(pcr,X, Y);
      end else
      if (dx>0) and (dy<0) then
      begin
        cairo_move_to(pcr,FLastPenX+PixelOffset,FLastPenY+PixelOffset);
        cairo_line_to(pcr,X+PixelOffset, Y+PixelOffset);
      end else
      if (dx<0) and (dy>0) then
      begin
        cairo_move_to(pcr,FLastPenX+1+PixelOffset,FLastPenY-PixelOffset);
        cairo_line_to(pcr,X+1, Y);
      end else {dx<0 and dy<0}
      begin
        cairo_move_to(pcr,FLastPenX+PixelOffset,FLastPenY+PixelOffset);
        cairo_line_to(pcr,X+PixelOffset, Y+PixelOffset);
      end;
    end else
    begin
      cairo_move_to(pcr, FLastPenX, FLastPenY);
      cairo_line_to(pcr,X+PixelOffset, Y+PixelOffset);
    end;

  end else
  begin
    cairo_move_to(pcr, FLastPenX, FLastPenY);
    cairo_line_to(pcr,X+PixelOffset, Y+PixelOffset);
  end;

  if cairo_has_current_point(pcr)<>0 then
    cairo_get_current_point(pcr, @fLastPenX, @fLastPenY);
  cairo_stroke(pcr);
  if (not FXorMode) and (fCurrentPen.Width > 1) then
    cairo_move_to(pcr, fLastPenX, fLastPenY);
  Result := True;
end;

function TGtk3DeviceContext.MoveTo(const X, Y: Integer; OldPoint: PPoint): Boolean;
var
  dx: Double;
  dy: Double;
  CairoX: Integer;
  CairoY: Integer;
begin
  if not Assigned(pcr) then
    exit(False);

  //Return old pen position in logical LCL space.
  if OldPoint <> nil then
  begin
    if cairo_has_current_point(pcr)<>0 then
    begin
      cairo_get_current_point(pcr, @dx, @dy);
      OldPoint^.X := DToLX(Round(dx));
      OldPoint^.Y := DToLY(Round(dy));
    end else
    begin
      OldPoint^.X := DToLX(Round(fLastPenX));
      OldPoint^.Y := DToLY(Round(fLastPenY));
    end;
  end;
  CairoX := LToDX(X);
  CairoY := LToDY(Y);
  dx := CairoX;
  dy := CairoY;
  if CurrentPen.Width > 1 then
  begin
    dx := CairoX + PixelOffset;
    dy := CairoY + PixelOffset;
  end;
  cairo_move_to(pcr, dx, dy);
  FLastPenX := dx;
  FLastPenY := dy;
  //TODO: check if we need here cairo_get_current_point or we can assign it like above
  if cairo_has_current_point(pcr)<>0 then
    cairo_get_current_point(pcr, @fLastPenX, @fLastPenY);
  Result := True;
end;

function TGtk3DeviceContext.SetClipRegion(ARgn: TGtk3Region): Integer;
begin
  Result := NullRegion;
  if Assigned(pcr) then
  begin
    cairo_reset_clip(pcr);
    gdk_cairo_region(pcr, ARgn.FHandle);
    cairo_clip(pcr);
    if FClipRegion <> nil then
      cairo_region_destroy(FClipRegion);
    FClipRegion := cairo_region_copy(ARgn.FHandle);
    if (FClipRegion = nil) or cairo_region_is_empty(FClipRegion) then
      Result := NullRegion
    else
    if cairo_region_num_rectangles(FClipRegion) > 1 then
      Result := ComplexRegion
    else
      Result := SimpleRegion;
  end;
end;

procedure TGtk3DeviceContext.SetSourceColor(AColor: TColor);
var
  R, G, B: double;
begin
  ColorToCairoRGB(AColor, R, G, B);
  if (FOpacity < $FF) and not FXorMode then
    cairo_set_source_rgba(pcr, R, G, B, FOpacity / 255)
  else
    cairo_set_source_rgb(pcr, R, G, B);
end;

procedure TGtk3DeviceContext.SetImage(AImage: TGtk3Image);
var
  APixBuf: PGdkPixbuf;
  ATempCr: Pcairo_t;
begin
  FCurrentImage := AImage;
  if FXorMode then
  begin
    if FXorCairo <> nil then
    begin
      cairo_destroy(FXorCairo);
      FXorCairo := nil;
    end;
    if FXorSurface <> nil then
    begin
      cairo_surface_destroy(FXorSurface);
      FXorSurface := nil;
    end;
    FXorMode := False;
  end;
  cairo_destroy(FCairo);
  FCairo := nil;
  APixBuf := AImage.Handle;
  if not Gtk3IsGdkPixbuf(APixBuf) then
  begin
    DebugLn('ERROR: TGtk3DeviceContext.SetImage image handle isn''t PGdkPixbuf.');
    exit;
  end;

  if FOwnsSurface and (CairoSurface <> nil) then
    cairo_surface_destroy(CairoSurface);

  CairoSurface := cairo_image_surface_create(CAIRO_FORMAT_ARGB32,
                    APixBuf^.get_width, APixBuf^.get_height);
  ATempCr := cairo_create(CairoSurface);
  gdk_cairo_set_source_pixbuf(ATempCr, APixBuf, 0, 0);
  cairo_pattern_set_filter(cairo_get_source(ATempCr), CAIRO_FILTER_NEAREST);
  cairo_paint(ATempCr);
  cairo_destroy(ATempCr);

  FCairo := cairo_create(CairoSurface);
  FOwnsSurface := true;
end;

function TGtk3DeviceContext.ResetClip: Integer;
begin
  Result := NullRegion;
  if Assigned(pcr) then
  begin
    cairo_reset_clip(pcr);
    if FClipRegion <> nil then
    begin
      cairo_region_destroy(FClipRegion);
      FClipRegion := nil;
    end;
  end;
end;

procedure TGtk3DeviceContext.TranslateCairoToDevice;
var
  Pt: TPoint;
begin
  Pt := Offset;
  Translate(Pt);
end;

procedure TGtk3DeviceContext.Translate(APoint: TPoint);
begin
  cairo_translate(pcr, APoint.X, APoint.Y);
end;

procedure TGtk3DeviceContext.set_antialiasing(aamode: boolean);
const
   caa:array[boolean] of Tcairo_antialias_t = (CAIRO_ANTIALIAS_NONE,CAIRO_ANTIALIAS_DEFAULT);
begin
  cairo_set_antialias(pcr, caa[aamode]);
end;

procedure TGtk3DeviceContext.SetOpacity(AValue: Byte);
begin
  FOpacity := AValue;
end;

procedure TGtk3DeviceContext.Save;
var
  SavedState: PGtk3DCSavedState;
begin
  cairo_save(FCairo);
  //Push current FClipRegion so Restore can bring it back
  if FClipRegion <> nil then
    FClipStack.Add(cairo_region_copy(FClipRegion))
  else
    FClipStack.Add(nil);
  //Push WindowOrg so Restore brings it back, SetWindowOrgEx no longer uses cairo_translate
  FClipStack.Add({%H-}Pointer(PtrInt(WindowOrg.X)));
  FClipStack.Add({%H-}Pointer(PtrInt(WindowOrg.Y)));
  New(SavedState);
  SavedState^.PenColor := FCurrentPen.FColor;
  SavedState^.PenWidth := FCurrentPen.FWidth;
  SavedState^.PenStyle := FCurrentPen.FStyle;
  SavedState^.PenMode := FCurrentPen.FPenMode;
  SavedState^.PenCosmetic := FCurrentPen.FCosmetic;
  SavedState^.PenEndCap := FCurrentPen.FEndCap;
  SavedState^.PenJoinStyle := FCurrentPen.FJoinStyle;
  SavedState^.PenIsExtPen := FCurrentPen.FIsExtPen;
  SavedState^.PenLogPen := FCurrentPen.LogPen;
  SavedState^.PenExtPenStyle := FCurrentPen.ExtPenStyle;
  SavedState^.PenExtPenBrush := FCurrentPen.ExtPenBrush;
  SetLength(SavedState^.PenDashes, Length(FCurrentPen.Dashes));
  if Length(FCurrentPen.Dashes) > 0 then
    Move(FCurrentPen.Dashes[0], SavedState^.PenDashes[0],
      Length(FCurrentPen.Dashes) * SizeOf(DWord));
  SavedState^.BrushColor := FCurrentBrush.FColor;
  SavedState^.BrushStyle := FCurrentBrush.FStyle;
  SavedState^.BrushLogBrush := FCurrentBrush.LogBrush;
  SavedState^.FontObj := FCurrentFont;
  SavedState^.BkColor := FBkColor;
  SavedState^.BkMode := FBkMode;
  SavedState^.LastApplied := FLastApplied;
  SavedState^.TextColor := FCurrentTextColor;
  SavedState^.XorMode := FXorMode;
  SavedState^.XorROP := FXorROP;
  SavedState^.MapMode := FMapMode;
  SavedState^.WindowExt := FWindowExt;
  SavedState^.ViewPortExt := FViewPortExt;
  SavedState^.ViewPortOrg := FViewPortOrg;
  SavedState^.HasTransf := FHasTransf;
  SavedState^.Opacity := FOpacity;
  FSavedStateStack.Add(SavedState);
  inc(FDCSaveCounter);
end;

procedure TGtk3DeviceContext.Restore;
var
  Saved: Pcairo_region_t;
  SavedState: PGtk3DCSavedState;
begin
  dec(FDCSaveCounter);
  cairo_restore(FCairo);
  if FDCSaveCounter < 0 then
    DebugLn('WARNING: TGtk3DeviceContext: Cairo restore called without save.');
  //Pop saved WindowOrg, pushed in Save
  if FClipStack.Count >= 2 then
  begin
    WindowOrg.Y := PtrInt({%H-}FClipStack.Last);
    FClipStack.Delete(FClipStack.Count - 1);
    WindowOrg.X := PtrInt({%H-}FClipStack.Last);
    FClipStack.Delete(FClipStack.Count - 1);
  end;
  //Pop saved FClipRegion
  if FClipStack.Count > 0 then
  begin
    Saved := Pcairo_region_t(FClipStack.Last);
    FClipStack.Delete(FClipStack.Count - 1);
    if FClipRegion <> nil then
      cairo_region_destroy(FClipRegion);
    FClipRegion := Saved; //may be nil = no explicit clip
  end;
  if FSavedStateStack.Count > 0 then
  begin
    SavedState := PGtk3DCSavedState(FSavedStateStack.Last);
    FSavedStateStack.Delete(FSavedStateStack.Count - 1);
    FScratchPen.FColor := SavedState^.PenColor;
    FScratchPen.FWidth := SavedState^.PenWidth;
    FScratchPen.FStyle := SavedState^.PenStyle;
    FScratchPen.FPenMode := SavedState^.PenMode;
    FScratchPen.FCosmetic := SavedState^.PenCosmetic;
    FScratchPen.FEndCap := SavedState^.PenEndCap;
    FScratchPen.FJoinStyle := SavedState^.PenJoinStyle;
    FScratchPen.FIsExtPen := SavedState^.PenIsExtPen;
    FScratchPen.LogPen := SavedState^.PenLogPen;
    FScratchPen.ExtPenStyle := SavedState^.PenExtPenStyle;
    FScratchPen.ExtPenBrush := SavedState^.PenExtPenBrush;
    SetLength(FScratchPen.Dashes, Length(SavedState^.PenDashes));
    if Length(SavedState^.PenDashes) > 0 then
      Move(SavedState^.PenDashes[0], FScratchPen.Dashes[0],
        Length(SavedState^.PenDashes) * SizeOf(DWord));
    FCurrentPen := FScratchPen;
    FScratchBrush.FColor := SavedState^.BrushColor;
    FScratchBrush.FStyle := SavedState^.BrushStyle;
    FScratchBrush.LogBrush := SavedState^.BrushLogBrush;
    FCurrentBrush := FScratchBrush;
    if Assigned(SavedState^.FontObj) then
      SavedState^.FontObj.Select(Self)
    else
    begin
      if Assigned(FCurrentFont) and (FCurrentFont.fContext = Self) then
        FCurrentFont.fContext := nil;
      FCurrentFont := nil;
    end;
    SetBkColor(SavedState^.BkColor);
    FBkMode := SavedState^.BkMode;
    FCurrentTextColor := SavedState^.TextColor;
    FLastApplied := SavedState^.LastApplied;
    if FXorMode and (not SavedState^.XorMode) then
      FlushPendingXor;
    if (not FXorMode) and SavedState^.XorMode then
    begin
      FXorROP := SavedState^.XorROP;
      FXorMode := True;
      if SavedState^.XorROP = R2_NOTXORPEN then
        SetXorMode(FXorSurface, CAIRO_OPERATOR_DIFFERENCE)
      else
        SetXorMode(FXorSurface, CAIRO_OPERATOR_XOR);
    end;
    FMapMode := SavedState^.MapMode;
    FWindowExt := SavedState^.WindowExt;
    FViewPortExt := SavedState^.ViewPortExt;
    FViewPortOrg := SavedState^.ViewPortOrg;
    FHasTransf := SavedState^.HasTransf;
    SetOpacity(SavedState^.Opacity);
    case FLastApplied of
      claPen: ApplyPen;
      claBrush: ApplyBrush;
      claFontColor: SetSourceColor(TColor(FCurrentTextColor));
    end;
    Dispose(SavedState);
  end;
end;

procedure TGtk3DeviceContext.SetCanvasScaleFactor(const AValue: double);
var
  matrix: Tcairo_matrix_t;
begin
  if FCanvasScaleFactor <> AValue then
  begin
    FCanvasScaleFactor := AValue;
    cairo_get_matrix(pcr, @matrix);
    cairo_matrix_scale(@matrix, FCanvasScaleFactor, FCanvasScaleFactor);
    cairo_set_matrix(pcr, @matrix);
  end;
end;

//various routines for text

// LCL denotes accelerator keys by '&', while Gtk denotes them with '_'.
// LCL allows to show literal '&' by escaping (doubling) it.
// Gtk allows to show literal '_' by escaping (doubling) it.
// As the situation for LCL and Gtk is symmetric, conversion is made by generic function.
function TransformAmpersandsAndUnderscores(const S: string; const FromChar, ToChar: char): string;
var
  i: Integer;
begin
  Result := '';
  i := 1;
  while i <= Length(S) do
  begin
    if S[i] = ToChar then
      Result := Result + ToChar + ToChar
    else
      if S[i] = FromChar then
        if i < Length(S) then
        begin
          if S[i + 1] = FromChar then
          begin
            Result := Result + FromChar;
            inc(i);
          end
          else
            Result := Result + ToChar;
        end
        else
          Result := Result + FromChar
      else
        Result := Result + S[i];
    inc(i);
  end;
end;

function ReplaceAmpersandsWithUnderscores(const S: string): string; inline;
begin
  Result := TransformAmpersandsAndUnderscores(S, '&', '_');
end;

function ReplaceUnderscoresWithAmpersands(const S: string): string; inline;
begin
  Result := TransformAmpersandsAndUnderscores(S, '_', '&');
end;

{-------------------------------------------------------------------------------
  function GetTextExtentIgnoringAmpersands(TheFont: PGDKFont;
    Str : PChar; StrLength: integer;
    MaxWidth: Longint; lbearing, rbearing, width, ascent, descent : Pgint);

  Gets text extent of a string, ignoring escaped Ampersands.
  That means, ampersands are not counted.
  Negative MaxWidth means no limit.
-------------------------------------------------------------------------------}
procedure GetTextExtentIgnoringAmpersands(TheFont: TGtk3Font;
  Str : PChar; StrLength: integer;
  lbearing, rbearing, width, ascent, descent : Pgint);
var
  NewStr : PChar;
  AMetrics: PPangoFontMetrics;
  {ACharWidth,}ATextWidth,ATextHeight: gint;
  SafeStr: String;
begin
  if lbearing<>nil then
    lbearing^:=0;
  if rbearing<>nil then
    rbearing^:=0;
  // check if Str contains an ampersand before removing them all.
  if StrLScan(Str, '&', StrLength) <> nil then
    NewStr := RemoveAmpersands(Str, StrLength)
  else
    NewStr := Str;
  if g_utf8_validate(NewStr, StrLength, nil) then
    TheFont.Layout^.set_text(NewStr, StrLength)
  else
  begin
    SafeStr := NewStr;
    UTF8FixBroken(SafeStr);
    TheFont.Layout^.set_text(PChar(SafeStr), Length(SafeStr));
  end;
  // TheFont.Layout^.get_extents(@AInkRect, @ALogicalRect);

  AMetrics := pango_context_get_metrics(TheFont.Layout^.get_context, TheFont.Handle, TheFont.Layout^.get_context^.get_language);
  // if not Gtk3IsPangoFontMetrics(PGObject(AMetrics)) then
  //  exit;
  if AMetrics = nil then
  begin
    Debugln('WARNING: GetTextExtentIgnoringAmpersands AMetrics=nil');
    if NewStr <> Str then
      StrDispose(NewStr);
    exit;
  end;

  if ascent <> nil then
    ascent^ := AMetrics^.get_ascent;
  if descent <> nil then
    descent^ := AMetrics^.get_descent;
  if width <> nil then
  begin
    {ACharWidth := AMetrics^.get_approximate_char_width;
    width^ := (utf8length(Str, StrLength) * ACharWidth) div PANGO_SCALE;}
    TheFont.Layout^.get_pixel_size(@ATextWidth, @ATextHeight);
    width^:=ATextWidth;
  end;
  // PANGO_PIXELS(char_width)

  // lBearing^ := 0;
  // rBearing^ := 0;
  // gdk_text_extents(TheFont, NewStr, StrLength,
  //                 lbearing, rBearing, width, ascent, descent);
  if NewStr <> Str then
    StrDispose(NewStr);
  AMetrics^.unref;
end;

{------------------------------------------------------------------------------
  procedure Gtk3WordWrap(DC: HDC; AText: PChar; MaxWidthInPixel: integer;
    var Lines: PPChar; var LineCount: integer); virtual;

  Breaks AText into several lines and creates a list of PChar. The last entry
  will be nil.
  Lines break at new line chars and at spaces if a line is longer than
  MaxWidthInPixel or in a word.
  Lines will be one memory block so that you can free the list and all lines
  with FreeMem(Lines).
------------------------------------------------------------------------------}
procedure Gtk3WordWrap(DC: HDC; AText: PChar;
  MaxWidthInPixel: integer; out Lines: PPChar; out LineCount: integer);
var
  UseFont: TGtk3Font;

  function GetLineWidthInPixel(LineStart, LineLen: integer): integer;
  var
    width: LongInt;
  begin
    GetTextExtentIgnoringAmpersands(UseFont, @AText[LineStart], LineLen,
                                    nil, nil, @width, nil, nil);
    Result := Width;
  end;

  function FindLineEnd(LineStart: integer): integer;
  var
    CharLen,
    LineStop,
    LineWidth, WordWidth, WordEnd, CharWidth: integer;
  begin
    // first search line break or text break
    Result:=LineStart;
    while not (AText[Result] in [#0,#10,#13]) do inc(Result);
    if Result<=LineStart+1 then exit;
    lineStop:=Result;

    // get current line width in pixel
    LineWidth:=GetLineWidthInPixel(LineStart,Result-LineStart);
    if LineWidth>MaxWidthInPixel then
    begin
      // line too long
      // -> add words till line size reached
      LineWidth:=0;
      WordEnd:=LineStart;
      WordWidth:=0;
      repeat
        Result:=WordEnd;
        inc(LineWidth,WordWidth);
        // find word start
        while AText[WordEnd] in [' ',#9] do inc(WordEnd);
        // find word end
        while not (AText[WordEnd] in [#0,' ',#9,#10,#13]) do inc(WordEnd);
        // calculate word width
        WordWidth:=GetLineWidthInPixel(Result,WordEnd-Result);
      until LineWidth+WordWidth>MaxWidthInPixel;
      if LineWidth=0 then
      begin
        // the first word is longer than the maximum width
        // -> add chars till line size reached
        Result:=LineStart;
        LineWidth:=0;
        repeat
          charLen:=UTF8CodepointSize(@AText[result]);
          CharWidth:=GetLineWidthInPixel(Result,charLen);
          inc(LineWidth,CharWidth);
          if LineWidth>MaxWidthInPixel then break;
          if result>=lineStop then break;
          inc(Result,charLen);
        until false;
        // at least one char
        if Result=LineStart then begin
          charLen:=UTF8CodepointSize(@AText[result]);
          inc(Result,charLen);
        end;
      end;
    end;
  end;

  function IsEmptyText: boolean;
  begin
    if (AText=nil) or (AText[0]=#0) then
    begin
      // no text
      GetMem(Lines,SizeOf(PChar));
      Lines[0]:=nil;
      LineCount:=0;
      Result:=true;
    end else
      Result:=false;
  end;

  procedure InitFont;
  begin
    UseFont := TGtk3DeviceContext(DC).CurrentFont;
  end;

var
  LinesList: TIntegerList;
  LineStart, LineEnd, LineLen: integer;
  ArraySize, TotalSize: integer;
  i: integer;
  CurLineEntry: PPChar;
  CurLineStart: PChar;
begin
  if IsEmptyText then
  begin
    Lines:=nil;
    LineCount:=0;
    exit;
  end;
  InitFont;
  LinesList:=TIntegerList.Create;
  LineStart:=0;

  // find all line starts and line ends
  repeat
    LinesList.Add(LineStart);
    // find line end
    LineEnd:=FindLineEnd(LineStart);
    LinesList.Add(LineEnd);
    // find next line start
    LineStart:=LineEnd;
    if AText[LineStart] in [#10,#13] then
    begin
      // skip new line chars
      inc(LineStart);
      if (AText[LineStart] in [#10,#13])
      and (AText[LineStart]<>AText[LineStart-1]) then
        inc(LineStart);
    end else
    if AText[LineStart] in [' ',#9] then
    begin
      // skip space
      while AText[LineStart] in [' ',#9] do
        inc(LineStart);
    end;
  until AText[LineStart]=#0;

  // create mem block for 'Lines': array of PChar + all lines
  LineCount:=LinesList.Count shr 1;
  ArraySize:=(LineCount+1)*SizeOf(PChar);
  TotalSize:=ArraySize;
  i:=0;
  while i<LinesList.Count do
  begin
    // add  LineEnd - LineStart + 1 for the #0
    LineLen:=LinesList[i+1]-LinesList[i]+1;
    inc(TotalSize,LineLen);
    inc(i,2);
  end;
  GetMem(Lines,TotalSize);
  FillChar(Lines^,TotalSize,0);

  // create Lines
  CurLineEntry:=Lines;
  CurLineStart:=PChar(CurLineEntry)+ArraySize;
  i:=0;
  while i<LinesList.Count do
  begin
    // set the pointer to the start of the current line
    CurLineEntry[i shr 1]:=CurLineStart;
    // copy the line
    LineStart:=LinesList[i];
    LineEnd:=LinesList[i+1];
    LineLen:=LineEnd-LineStart;
    if LineLen>0 then
      Move(AText[LineStart],CurLineStart^,LineLen);
    inc(CurLineStart,LineLen);
    // add #0 as line end
    CurLineStart^:=#0;
    inc(CurLineStart);
    // next line
    inc(i,2);
  end;
  if {%H-}PtrUInt(CurLineStart)-{%H-}PtrUInt(Lines)<>TotalSize then
    RaiseGDBException('Gtk3WordWrap Consistency Error:'
      +' Lines+TotalSize<>CurLineStart');
  CurLineEntry[i shr 1]:=nil;

  LinesList.Free;
end;

initialization
  FGDIHandles := TMap.Create(TMapIdType(ituPtrSize), SizeOf(TObject));
  FDCHandles := TMap.Create(TMapIdType(ituPtrSize), SizeOf(TObject));

finalization
  FreeAndNil(FGDIHandles);
  FreeAndNil(FDCHandles);

end.
