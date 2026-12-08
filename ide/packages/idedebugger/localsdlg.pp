{ $Id$ }
{               ----------------------------------------------  
                 localsdlg.pp  -  Overview of local variables 
                ---------------------------------------------- 
 
 @created(Thu Mar 14st WET 2002)
 @lastmod($Date$)
 @author(Marc Weustink <marc@@dommelstein.net>)                       

 This unit contains the Locals debugger dialog.
 
 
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
}
unit LocalsDlg;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, StrUtils,
  // LCL
  Forms, ClipBrd, ComCtrls, ActnList, Menus, Controls, Graphics,
  laz.VirtualTrees,
  // LazUtils
  LazLoggerBase, LazStringUtils, LazUTF8,
  // IdeIntf
  IDEWindowIntf, IDEImagesIntf, IdeDebuggerWatchValueIntf, SrcEditorIntf, EditorOptionsIntf,
  EditorSyntaxHighlighterDef,
  // DebuggerIntf
  DbgIntfDebuggerBase, LazEditTextAttributes,
  // LazDebuggerIntf
  LazDebuggerIntf, LazDebuggerIntfBaseTypes,
  // IDE Debugger
  IdeDebuggerStringConstants, BaseDebugManager, Debugger, DebuggerDlg, IdeDebuggerWatchResPrinter,
  IdeDebuggerUtils, DebuggerTreeView, IdeDebuggerWatchResult, IdeDebuggerBase,
  DbgTreeViewWatchData, EnvDebuggerOptions, IdeDebuggerValueFormatter, IdeDebuggerDisplayFormats,
  IdeDebuggerOpts, ProjectDebugLink, CodeHelp,
  {$ifdef Windows}ActiveX{$else}laz.FakeActiveX{$endif};

type

    TDbgTreeViewLocalsValueMgr = class;

  { TLocalsDlg }

  TLocalsDlg = class(TDebuggerDlg, IIdeDbgDragDropWatchSource)
    actInspect: TAction;
    actEvaluate: TAction;
    actCopyName: TAction;
    actCopyValue: TAction;
    actCopyRAWValue: TAction;
    actCopyAddr: TAction;
    actCopyEntry: TAction;
    actCopyAll: TAction;
    actMemView: TAction;
    actWatch: TAction;
    ActionList1: TActionList;
    MenuItem5: TMenuItem;
    ToolBar1: TToolBar;
    ToolButtonPower: TToolButton;
    ToolButton2: TToolButton;
    btnShowDataAddr: TToolButton;
    vtLocals: TDbgTreeView;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    menuCopyName: TMenuItem;
    menuCopyValue: TMenuItem;
    menuCopyRawValue: TMenuItem;
    menuCopyAddr: TMenuItem;
    menuCopyEntry: TMenuItem;
    menuCopyAll: TMenuItem;
    PopupMenu1: TPopupMenu;
    procedure actCopyNameExecute(Sender: TObject);
    procedure actCopyValueExecute(Sender: TObject);
    procedure actCopyRAWValueExecute(Sender: TObject);
    procedure actCopyAddrExecute(Sender: TObject);
    procedure actCopyEntryExecute(Sender: TObject);
    procedure actCopyAllExecute(Sender: TObject);
    procedure actCopyAllUpdate(Sender: TObject);
    procedure actEvaluateExecute(Sender: TObject);
    procedure actInspectExecute(Sender: TObject);
    procedure actInspectUpdate(Sender: TObject);
    procedure actMemViewExecute(Sender: TObject);
    procedure actWatchExecute(Sender: TObject);
    procedure btnShowDataAddrClick(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure ToolButtonPowerClick(Sender: TObject);
    procedure vtLocalsChange(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure vtLocalsDragDrop(Sender: TBaseVirtualTree; Source: TObject;
      DataObject: IDataObject; Formats: TFormatArray; Shift: TShiftState;
      const Pt: TPoint; var Effect: LongWord; Mode: TDropMode);
    procedure vtLocalsDragOver(Sender: TBaseVirtualTree; Source: TObject;
      Shift: TShiftState; State: TDragState; const Pt: TPoint; Mode: TDropMode;
      var Effect: LongWord; var Accept: Boolean);
    procedure vtLocalsFocusChanged(Sender: TBaseVirtualTree;
      Node: PVirtualNode; Column: TColumnIndex);
    procedure vtLocalsNodeDblClick(Sender: TBaseVirtualTree;
      const HitInfo: THitInfo);
  private const
    MAX_GRID_VALUE_LEN = 4096;
    COL_NAME_CACHE = 3; // invisible
  private
    FPowerImgIdx, FPowerImgIdxGrey: Integer;
    FWatchPrinter: TWatchResultPrinter;
    FLocalsTreeMgr: TDbgTreeViewLocalsValueMgr;
    FSelectedForDrag: TNodeArray;


    FUpdateFlags: set of (ufNeedUpdating);
    procedure DoBeforeFreeNode(Sender: TBaseVirtualTree; ANode: PVirtualNode);
    procedure DoEditorOptsChanged(Sender: TObject);
    procedure DoGetHintForCell(Sender: TDbgTreeView; const AHitInfo: THitInfo;
      var AShowHint: boolean; var AHintText: String);
    function GetHintTime: integer;
    function GetSelected: TLocalsValue; // The focused Selected Node
    procedure CopyRAWValueEvaluateCallback(Sender: TObject; ASuccess: Boolean;
      ResultText: String; ResultDBGType: TDBGType);
    procedure CopyValueEvaluateCallback(Sender: TObject; ASuccess: Boolean;
      ResultText: String; ResultDBGType: TDBGType);

    procedure ClearTree(OnlyClearNodeData: boolean = False);
    procedure LocalsAnyChanged(Sender: TObject);
    procedure LocalsChanged(Sender: TObject);
    procedure SetHintTime(AValue: integer);
    procedure SubLocalChanged(Sender: TObject);
    function  GetThreadId: Integer;
    function  GetSelectedThreads(Snap: TSnapshot): TIdeThreads;
    function GetStackframe: Integer;
    function  GetSelectedSnapshot: TSnapshot;

    function DragWatchCount(ASender: TObject): integer;
    procedure DragWatchInit(ASender: TObject; AnIndex: integer; AWatch: TIdeWatch);
    procedure DragWatchDone(ASender: TObject);
  protected
    procedure DoBeginUpdate; override;
    procedure DoEndUpdate; override;
    function  ColSizeGetter(AColId: Integer; var ASize: Integer): Boolean;
    procedure ColSizeSetter(AColId: Integer; ASize: Integer);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure DebugConfigChanged; override;
    property WatchPrinter: TWatchResultPrinter read FWatchPrinter;
    property LocalsMonitor;
    property ThreadsMonitor;
    property CallStackMonitor;
    property SnapshotManager;
    property HintTime: integer read GetHintTime write SetHintTime;
  end;

  { TDbgTreeViewLocalsValueMgr }

  TDbgTreeViewLocalsValueMgr = class(TDbgTreeViewWatchDataMgr)
  private
    FLocalsDlg: TLocalsDlg;
    FAttributeMergeRes: TLazEditTextAttributeMergeResult;
    FCachedNodesThreadId: integer;
  protected
    function WatchAbleResultFromNode(AVNode: PVirtualNode): IWatchAbleResultIntf; override;
    function WatchAbleResultFromObject(AWatchAble: TObject): IWatchAbleResultIntf; override;
    function GetTrackingIdFor(AWatchAble: TObject): string; override;

    function GetFieldAsText(Nd: PVirtualNode; AWatchAble: TObject;
      AWatchAbleResult: IWatchAbleResultIntf; AField: TTreeViewDataToTextField;
      AnOpts: TTreeViewDataToTextOptions): String; override;
    procedure UpdateColumnsText(AWatchAble: TObject; AWatchAbleResult: IWatchAbleResultIntf; AVNode: PVirtualNode); override;
    procedure ConfigureNewSubItem(AWatchAble: TObject); override;
    //procedure UpdateSubItems(AWatchAble: TObject; AWatchAbleResult: IWatchAbleResultIntf;
    //  AVNode: PVirtualNode; out ChildCount: LongWord); override;
    //procedure UpdateSubItemsLocked(AWatchAble: TObject; AWatchAbleResult: IWatchAbleResultIntf;
    //  AVNode: PVirtualNode; out ChildCount: LongWord); override;
  public
    constructor Create(ATreeView: TDbgTreeView);
    destructor Destroy; override;
  end;

function ValueToRAW(const AValue: string): string;

implementation

{$R *.lfm}

var
  DBG_DATA_MONITORS: PLazLoggerLogGroup;
  LocalsDlgWindowCreator: TIDEWindowCreator;

const
  COL_LOCALS_NAME   = 1;
  COL_LOCALS_VALUE  = 2;
  COL_ADDR_VALUE    = 3;
  COL_WIDTHS: Array[0..2] of integer = (100, 250, 80);

function LocalsDlgColSizeGetter(AForm: TCustomForm; AColId: Integer; var ASize: Integer): Boolean;
begin
  Result := AForm is TLocalsDlg;
  if Result then
    Result := TLocalsDlg(AForm).ColSizeGetter(AColId, ASize);
end;

procedure LocalsDlgColSizeSetter(AForm: TCustomForm; AColId: Integer; ASize: Integer);
begin
  if AForm is TLocalsDlg then
    TLocalsDlg(AForm).ColSizeSetter(AColId, ASize);
end;

function ValueToRAW(const AValue: string): string;
var
  I: Integer; //current char in AValue
  M: Integer; //max char in AValue
  L: Integer; //current char in Result

  procedure ProcessCharConsts;
  var
    xNum: string;
    xCharOrd: Integer;
  begin
    while (I <= M) and (AValue[I] = '#') do
    begin
      Inc(I);
      xNum := '';
      if (I <= M) and (AValue[I]='$') then
      begin // hex
        xNum := xNum + AValue[I];
        Inc(I);
        while (I <= M) and (AValue[I] in ['0'..'9', 'A'..'F', 'a'..'f']) do
        begin
          xNum := xNum + AValue[I]; // not really fast, but OK for this purpose
          Inc(I);
        end;
      end else
      begin // dec
        while (I <= M) and (AValue[I] in ['0'..'9']) do
        begin
          xNum := xNum + AValue[I]; // not really fast, but OK for this purpose
          Inc(I);
        end;
      end;
      if TryStrToInt(xNum, xCharOrd) then
      begin
        Result[L] := Char(xCharOrd);
        Inc(L);
      end;
    end;
  end;

  procedure ProcessQuote;
  begin
    Inc(I);
    if AValue[I] = '''' then // "''" => "'"
    begin
      Result[L] := AValue[I];
      Inc(L);
    end else
    if AValue[I] = '#' then // "'#13#10'" => [CRLF]
      ProcessCharConsts;
  end;

  procedure ProcessString;
  begin
    I := 2;
    L := 1;
    M := Length(AValue);
    if AValue[M] = '''' then
      Dec(M);
    SetLength(Result, Length(AValue)-2);
    while I <= M do
    begin
      if AValue[I] = '''' then
      begin
        ProcessQuote;
      end else
      begin
        Result[L] := AValue[I];
        Inc(L);
      end;
      Inc(I);
    end;
    SetLength(Result, L-1);
  end;

  procedure ProcessOther;
  begin
    I := Pos('(', AValue);
    if I > 0 then
    begin
      // Invalid enum value: "true (85)" => "85"
      L := PosEx(')', AValue, I+1);
      Result := Copy(AValue, I+1, L-I-1);
    end else
    begin
      //no formatting
      Result := AValue;
    end;
  end;

begin
  // try to guess and format value back to raw data, e.g.
  //   "'value'" => "value"
  //   "true (85)" => "85"
  Result := '';
  if AValue='' then
    Exit;

  if AValue[1] = '''' then
    //string "'val''ue'" => "val'ue"
    ProcessString
  else
    ProcessOther;
end;

function ExtractValue(const AValue: string; AType: string): string;
var
  StringStart: SizeInt;
begin
  Result := AValue;
  if (AType='') and (AValue<>'') and CharInSet(AValue[1], ['a'..'z', 'A'..'Z']) then
  begin                                            // no type - guess from AValue
    StringStart := Pos('(', AValue);
    if StringStart>0 then
      AType := Copy(AValue, 1, StringStart-1);
  end;
  if (PosI('char',AType)>0) or (PosI('string',AType)>0) then // extract string value
  begin
    StringStart := Pos('''', Result);
    if StringStart>0 then
      Delete(Result, 1, StringStart-1);
  end;

  Result := StringReplace(Result, LineEnding, ' ', [rfReplaceAll]);
end;

{ TLocalsDlg }

constructor TLocalsDlg.Create(AOwner: TComponent);
var
  i: Integer;
begin
  inherited Create(AOwner);
  LocalsNotification.OnChange     := @LocalsChanged;
  ThreadsNotification.OnCurrent   := @LocalsChanged;
  CallstackNotification.OnCurrent := @LocalsChanged;
  SnapshotNotification.OnCurrent  := @LocalsChanged;
  SnapshotNotification.OnChange   := @LocalsAnyChanged;
  FWatchPrinter := TWatchResultPrinter.Create;
  FWatchPrinter.FormatFlags := [rpfClearMultiLine];
  FLocalsTreeMgr := TDbgTreeViewLocalsValueMgr.Create(vtLocals);
  FLocalsTreeMgr.FLocalsDlg := Self;
  FLocalsTreeMgr.DisplayFormatResolver := FWatchPrinter.DisplayFormatResolver;

  ToolBar1.Images := IDEImages.Images_16;
  vtLocals.LazImages := IDEImages.Images_16;
  ActionList1.Images := IDEImages.Images_16;
  PopupMenu1.Images := IDEImages.Images_16;

  Caption:= lisLocals;
  vtLocals.Header.Columns[0].Text:= lisName;
  vtLocals.Header.Columns[1].Text:= lisValue;
  vtLocals.Header.Columns[2].Text := dlgValueDataAddr;
  actWatch.Caption := lisWatch;
  actWatch.ImageIndex := IDEImages.LoadImage('debugger_watches');
  actInspect.Caption := lisInspect;
  actInspect.ImageIndex := IDEImages.LoadImage('debugger_inspect');
  actMemView.Caption := lisMenuViewMemViewer;
  actMemView.ImageIndex := IDEImages.LoadImage('debugger_mem_viewer');
  actEvaluate.Caption     := lisEvaluateModify;
  actEvaluate.ImageIndex := IDEImages.LoadImage('debugger_evaluate');
  actCopyName.Caption     := lisLocalsDlgCopyName;
  actCopyValue.Caption    := lisLocalsDlgCopyValue;
  actCopyRAWValue.Caption := lisLocalsDlgCopyRAWValue;
  actCopyAddr.Caption     := lisLocalsDlgCopyAddr;
  actCopyEntry.Caption    := lisLocalsDlgCopyEntry;
  actCopyAll.Caption      := lisLocalsDlgCopyAll;

  FPowerImgIdx := IDEImages.LoadImage('debugger_power');
  FPowerImgIdxGrey := IDEImages.LoadImage('debugger_power_grey');
  ToolButtonPower.ImageIndex := FPowerImgIdx;
  ToolButtonPower.Caption := lisDbgWinPower;
  ToolButtonPower.Hint := lisDbgWinPowerHint;
  btnShowDataAddr.ImageIndex := IDEImages.LoadImage('ce_implementation');
  btnShowDataAddr.Caption := lisDbgShowDataAddr;
  btnShowDataAddr.Hint := lisDbgShowDataAddrHint;

  for i := low(COL_WIDTHS) to high(COL_WIDTHS) do
    vtLocals.Header.Columns[i].Width := COL_WIDTHS[i];

  vtLocals.EllipsisColor := WatchesColorsHL.AttrEllipsis.Foreground;
  vtLocals.OnBeforeFreeNode := @DoBeforeFreeNode;
  vtLocals.OnHintForCell := @DoGetHintForCell;
  SourceEditorManagerIntf.RegisterChangeEvent(semEditorOptsChanged, @DoEditorOptsChanged);

  DebugConfigChanged;
end;

destructor TLocalsDlg.Destroy;
begin
  if SourceEditorManagerIntf <> nil then
    SourceEditorManagerIntf.UnRegisterChangeEvent(semEditorOptsChanged, @DoEditorOptsChanged);
  ClearTree;
  inherited Destroy;
  FWatchPrinter.free;
  FLocalsTreeMgr.Free;
end;

procedure TLocalsDlg.DebugConfigChanged;
begin
  inherited DebugConfigChanged;
  FWatchPrinter.DisplayFormatResolver.FallBackFormats.Clear;
  if DbgProjectLink.UseDisplayFormatConfigsFromIDE then
    DebuggerOptions.DisplayFormatConfigs.AddToTargetedList(FWatchPrinter.DisplayFormatResolver.FallBackFormats, dtfLocals);
  if DbgProjectLink.UseDisplayFormatConfigsFromProject then
    DbgProjectLink.DisplayFormatConfigs.AddToTargetedList(FWatchPrinter.DisplayFormatResolver.FallBackFormats, dtfLocals);
  LocalsChanged(nil);
end;

procedure TLocalsDlg.actInspectUpdate(Sender: TObject);
begin
  (Sender as TAction).Enabled := Assigned(GetSelected);
end;

procedure TLocalsDlg.actMemViewExecute(Sender: TObject);
begin
  if GetSelected <> nil then
    DebugBoss.MemView(GetSelected.Name);
end;

procedure TLocalsDlg.actWatchExecute(Sender: TObject);
var
  S: String;
  Watch: TCurrentWatch;
  LVal: TLocalsValue;
begin
  LVal := GetSelected;
  if LVal = nil then
    exit;

  S := LVal.Name;
  if s = '' then
    exit;
  if DebugBoss.Watches.CurrentWatches.Find(S) = nil then
  begin
    DebugBoss.Watches.CurrentWatches.BeginUpdate;
    try
      Watch := DebugBoss.Watches.CurrentWatches.Add(S);
      Watch.Enabled := True;
      if EnvironmentDebugOpts.DebuggerAutoSetInstanceFromClass then
        Watch.EvaluateFlags := Watch.EvaluateFlags + [defClassAutoCast];
    finally
      DebugBoss.Watches.CurrentWatches.EndUpdate;
    end;
  end;
  DebugBoss.ViewDebugDialog(ddtWatches);
end;

procedure TLocalsDlg.btnShowDataAddrClick(Sender: TObject);
begin
  if btnShowDataAddr.Down then
    vtLocals.Header.Columns[2].Options := vtLocals.Header.Columns[2].Options + [coVisible]
  else
    vtLocals.Header.Columns[2].Options := vtLocals.Header.Columns[2].Options - [coVisible];
end;

procedure TLocalsDlg.FormShow(Sender: TObject);
begin
  LocalsChanged(nil);
end;

procedure TLocalsDlg.ToolButtonPowerClick(Sender: TObject);
begin
  if ToolButtonPower.Down
  then begin
    ToolButtonPower.ImageIndex := FPowerImgIdx;
    LocalsChanged(nil);
  end
  else begin
    ToolButtonPower.ImageIndex := FPowerImgIdxGrey;
  end;
end;

procedure TLocalsDlg.vtLocalsChange(Sender: TBaseVirtualTree; Node: PVirtualNode
  );
begin

end;

procedure TLocalsDlg.vtLocalsDragDrop(Sender: TBaseVirtualTree;
  Source: TObject; DataObject: IDataObject; Formats: TFormatArray;
  Shift: TShiftState; const Pt: TPoint; var Effect: LongWord; Mode: TDropMode);
begin

end;

procedure TLocalsDlg.vtLocalsDragOver(Sender: TBaseVirtualTree;
  Source: TObject; Shift: TShiftState; State: TDragState; const Pt: TPoint;
  Mode: TDropMode; var Effect: LongWord; var Accept: Boolean);
begin

end;

procedure TLocalsDlg.vtLocalsFocusChanged(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex);
begin

end;

procedure TLocalsDlg.vtLocalsNodeDblClick(Sender: TBaseVirtualTree;
  const HitInfo: THitInfo);
begin

end;

function TLocalsDlg.GetSelected: TLocalsValue;
begin
  Result := TLocalsValue(vtLocals.FocusedItem(True));
end;

procedure TLocalsDlg.DoEditorOptsChanged(Sender: TObject);
begin
  IDEEditorOptions.GetHighlighterObjSettings(WatchesColorsHL);
  vtLocals.EllipsisColor := WatchesColorsHL.AttrEllipsis.Foreground;
  LocalsChanged(nil);
end;

procedure TLocalsDlg.DoGetHintForCell(Sender: TDbgTreeView; const AHitInfo: THitInfo;
  var AShowHint: boolean; var AHintText: String);
var
  AWatchAble: TIdeLocalsValue;
  AWatchAbleResult: IWatchAbleResultIntf;
  s: String;
begin
  AShowHint := AHitInfo.HitNode <> nil;
  if not AShowHint then
    exit;

  AWatchAble := TIdeLocalsValue(vtLocals.NodeItem[AHitInfo.HitNode]);
  AWatchAbleResult := FLocalsTreeMgr.WatchAbleResultFromObject(AWatchAble);
  if (AWatchAble = nil) or (AWatchAbleResult = nil) then begin
    AHintText := CodeHelpBoss.TextToHTML(vtLocals.NodeText[AHitInfo.HitNode, 0]);
    exit;
  end;

  if AWatchAble.DisplayName <> '' then
    AHintText := '<b>' + CodeHelpBoss.TextToHTML(AWatchAble.DisplayName) + '</b>&nbsp;(&nbsp;' + CodeHelpBoss.TextToHTML(AWatchAble.Name) + '&nbsp;)<br/>'
  else
    AHintText := '<b>' + CodeHelpBoss.TextToHTML(AWatchAble.Name) + '</b><br/>';

  s := FLocalsTreeMgr.GetFieldAsText(AHitInfo.HitNode, AWatchAble, AWatchAbleResult, vdfDataAddress, []);
  if s <> '' then
    AHintText := AHintText + '<i>Address:&nbsp;' + s + '</i><br/>';

  AHintText := AHintText + CodeHelpBoss.TextToHTML(FLocalsTreeMgr.GetFieldAsText(AHitInfo.HitNode, AWatchAble, AWatchAbleResult, vdfValue, [vdoAllowMultiLine]));
end;

function TLocalsDlg.GetHintTime: integer;
begin
  Result := vtLocals.HintTime;
end;

procedure TLocalsDlg.DoBeforeFreeNode(Sender: TBaseVirtualTree; ANode: PVirtualNode);
var
  c: IWatchAbleResultIntf;
begin
  c := IWatchAbleResultIntf(vtLocals.NodeItem2[ANode]);
  if c <> nil then begin
    c.ReleaseReference;
    vtLocals.NodeItem2[ANode] := nil;
  end;
end;

procedure TLocalsDlg.actInspectExecute(Sender: TObject);
begin
  if GetSelected <> nil then
    DebugBoss.Inspect(GetSelected.Name);
end;

procedure TLocalsDlg.actEvaluateExecute(Sender: TObject);
begin
  if GetSelected <> nil then
  DebugBoss.EvaluateModify(GetSelected.Name);
end;

procedure TLocalsDlg.actCopyNameExecute(Sender: TObject);
begin
  Clipboard.Open;
  Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsSelectionOrFocus, [vdfName], []);
  Clipboard.Close;
end;

procedure TLocalsDlg.actCopyValueExecute(Sender: TObject);
var
  LVal: TLocalsValue;
  ResVal: TWatchResultData;
begin
  LVal := GetSelected;
  if LVal = nil then
    exit;

  ResVal := LVal.ResultData;
  if ResVal = nil then
    exit;

  if (ResVal.ValueKind <> rdkPrePrinted) then begin
    Clipboard.Open;
    Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsSelectionOrFocus, [vdfValue], []);
    Clipboard.Close;
    exit;
  end;

  if not DebugBoss.Evaluate(LVal.Name, @CopyValueEvaluateCallback, []) then
  begin
    Clipboard.Open;
    Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsSelectionOrFocus, [vdfValue], []);
    Clipboard.Close;
  end
end;

procedure TLocalsDlg.actCopyRAWValueExecute(Sender: TObject);
var
  LVal: TLocalsValue;
  ResVal: TWatchResultData;
begin
  LVal := GetSelected;
  if LVal = nil then
    exit;

  ResVal := LVal.ResultData;
  if ResVal = nil then
    exit;

  if (ResVal.ValueKind <> rdkPrePrinted) then begin
    Clipboard.Open;
    Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsSelectionOrFocus, [vdfValue], [vdoUnQuoted]);
    Clipboard.Close;
    exit;
  end;

  if not DebugBoss.Evaluate(LVal.Name, @CopyRAWValueEvaluateCallback, []) then
  begin
    Clipboard.Open;
    Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsSelectionOrFocus, [vdfValue], [vdoUnQuoted]);
    Clipboard.Close;
  end;
end;

procedure TLocalsDlg.actCopyAddrExecute(Sender: TObject);
begin
  Clipboard.Open;
  Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsSelectionOrFocus, [vdfDataAddress], []);
  Clipboard.Close;
end;

procedure TLocalsDlg.actCopyEntryExecute(Sender: TObject);
begin
  Clipboard.Open;
  Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsSelectionOrFocus, [vdfName, vdfDataAddress, vdfValue], []);
  Clipboard.Close;
end;

procedure TLocalsDlg.actCopyAllExecute(Sender: TObject);
begin
  Clipboard.Open;
  Clipboard.AsText := FLocalsTreeMgr.GetAsText(vdsAll, [vdfName, vdfDataAddress, vdfValue], []);
  Clipboard.Close;
end;

procedure TLocalsDlg.actCopyAllUpdate(Sender: TObject);
begin
  (Sender as TAction).Enabled := vtLocals.ChildCount[nil] > 0;
end;

procedure TLocalsDlg.LocalsChanged(Sender: TObject);
var
  n: Integer;
  Locals: TIDELocals;
  Snap: TSnapshot;
  LVal: TIdeLocalsValue;
  VNode, VN2: PVirtualNode;
begin
  if (not ToolButtonPower.Down) or (not Visible) then exit;

  if (DebugBoss = nil) or (ThreadsMonitor = nil) or (CallStackMonitor = nil) or (LocalsMonitor=nil) then begin
    ClearTree;
    exit;
  end;

  if IsUpdating then begin
    DebugLn(DBG_DATA_MONITORS, ['DebugDataWindow: TLocalsDlg.LocalsChanged  in IsUpdating']);
    Include(FUpdateFlags, ufNeedUpdating);
    exit;
  end;
  Exclude(FUpdateFlags, ufNeedUpdating);
  DebugLn(DBG_DATA_MONITORS, ['DebugDataMonitor: TLocalsDlg.LocalsChanged']);

  if GetStackframe < 0 then begin // TODO need dedicated validity property
    ClearTree;
    exit;
  end;

  Snap := GetSelectedSnapshot;

  if (Snap = nil) then begin
    if (DebugBoss.State in [dsInit, dsIdle, dsStop]) then begin
      ClearTree;
      exit;
    end;

    if not (DebugBoss.State in [dsPause, dsInternalPause]) then begin
      ClearTree(True);
      exit;
    end;
  end;

  if (Snap <> nil)
  then begin
    Locals := LocalsMonitor.Snapshots[Snap][GetThreadId, GetStackframe];
    Caption:= lisLocals + ' ('+ Snap.LocationAsText +')';
  end
  else begin
    Locals := LocalsMonitor.CurrentLocalsList[GetThreadId, GetStackframe];
    Caption:= lisLocals;
  end;

  if (Locals = nil) then begin
    ClearTree;
    Exit;
  end;

  if (Locals is TCurrentLocals) and (TCurrentLocals(Locals).Validity in [ddsUnknown, ddsRequested, ddsEvaluating])
  then begin
    Locals.Count; // trigger
    ClearTree(True);
    Exit;
  end;

  BeginUpdate;
  try
    ClearTree(True);
    VN2 := nil;
    for n := 0 to Locals.Count - 1 do begin
      LVal := TIdeLocalsValue(Locals.Entries[n]);
      VNode := vtLocals.FindNodeForText(LVal.DisplayName, 0, True);
      if (VNode <> nil) and (VNode^.PrevSibling <> VN2) then
        vtLocals.LazMoveTo(VNode, VN2, amInsertAfter);
      VNode := FLocalsTreeMgr.AddWatchData(LVal, LVal, VNode);
      VN2 := VNode;
    end;

    // remove top-level nodes for locals-items that do no longer exist
    VNode := vtLocals.GetFirstNoInit;
    while VNode <> nil do begin
      VN2 := VNode;
      VNode := vtLocals.GetNextSiblingNoInit(VNode);
      if (vtLocals.NodeItem[VN2] = nil) then begin
        vtLocals.DeleteNode(VN2);
      end;
    end;
  finally
    EndUpdate;
    vtLocals.Invalidate;
  end;
end;

procedure TLocalsDlg.SetHintTime(AValue: integer);
begin
  vtLocals.HintTime := AValue;
end;

procedure TLocalsDlg.SubLocalChanged(Sender: TObject);
var
  VNode: PVirtualNode;
begin
  VNode := vtLocals.FindNodeForItem(Sender);
  if VNode <> nil then
    FLocalsTreeMgr.UpdateWatchData(TSubLocalsValue(Sender), VNode);
end;

function TLocalsDlg.GetThreadId: Integer;
var
  Threads: TIdeThreads;
begin
  Result := -1;
  if (ThreadsMonitor = nil) then exit;
  Threads := GetSelectedThreads(GetSelectedSnapshot);
  if Threads <> nil
  then Result := Threads.CurrentThreadId
  else Result := 1;
end;

function TLocalsDlg.GetSelectedThreads(Snap: TSnapshot): TIdeThreads;
begin
  if ThreadsMonitor = nil then exit(nil);
  if Snap = nil
  then Result := ThreadsMonitor.CurrentThreads
  else Result := ThreadsMonitor.Snapshots[Snap];
end;

function TLocalsDlg.GetStackframe: Integer;
var
  Snap: TSnapshot;
  Threads: TIdeThreads;
  tid: LongInt;
  Stack: TIdeCallStack;
begin
  if (CallStackMonitor = nil) or (ThreadsMonitor = nil)
  then begin
    Result := 0;
    exit;
  end;

  Snap := GetSelectedSnapshot;
  Threads := GetSelectedThreads(Snap);
  if Threads <> nil
  then tid := Threads.CurrentThreadId
  else tid := 1;

  if (Snap <> nil)
  then Stack := CallStackMonitor.Snapshots[Snap].EntriesForThreads[tid]
  else Stack := CallStackMonitor.CurrentCallStackList.EntriesForThreads[tid];

  if Stack <> nil
  then Result := Stack.CurrentIndex
  else Result := 0;
end;

function TLocalsDlg.GetSelectedSnapshot: TSnapshot;
begin
  Result := nil;
  if (SnapshotManager <> nil) and (SnapshotManager.SelectedEntry <> nil)
  then Result := SnapshotManager.SelectedEntry;
end;

function TLocalsDlg.DragWatchCount(ASender: TObject): integer;
begin
  if ASender <> vtLocals then exit(0);
  FSelectedForDrag := vtLocals.GetSortedSelection(True);
  Result := Length(FSelectedForDrag);
end;

procedure TLocalsDlg.DragWatchInit(ASender: TObject; AnIndex: integer; AWatch: TIdeWatch);
var
  SrcLocal: TIdeLocalsValue;
begin
  SrcLocal := TIdeLocalsValue(vtLocals.NodeItem[FSelectedForDrag[AnIndex]]);
  if SrcLocal <> nil then
    AWatch.Expression := SrcLocal.Name
  else
    AWatch.Expression := vtLocals.NodeText[FSelectedForDrag[AnIndex], COL_NAME_CACHE];
end;

procedure TLocalsDlg.DragWatchDone(ASender: TObject);
begin
  FSelectedForDrag := nil;
end;

procedure TLocalsDlg.DoBeginUpdate;
begin
  inherited DoBeginUpdate;
  vtLocals.BeginUpdate;
end;

procedure TLocalsDlg.DoEndUpdate;
begin
  inherited DoEndUpdate;
  if ufNeedUpdating in FUpdateFlags then LocalsChanged(nil);
  vtLocals.EndUpdate;
  vtLocalsChange(nil, nil);
end;

function TLocalsDlg.ColSizeGetter(AColId: Integer; var ASize: Integer): Boolean;
begin
  if (AColId - 1 >= 0) and (AColId - 1 < vtLocals.Header.Columns.Count) then begin
    ASize := vtLocals.Header.Columns[AColId - 1].Width;
    Result := (ASize <> COL_WIDTHS[AColId - 1]);
  end
  else
    Result := False;
end;

procedure TLocalsDlg.ColSizeSetter(AColId: Integer; ASize: Integer);
begin
  case AColId of
    COL_LOCALS_NAME:   vtLocals.Header.Columns[0].Width := ASize;
    COL_LOCALS_VALUE:  vtLocals.Header.Columns[1].Width := ASize;
    COL_ADDR_VALUE:    vtLocals.Header.Columns[2].Width := ASize;
  end;
end;

procedure TLocalsDlg.CopyRAWValueEvaluateCallback(Sender: TObject;
  ASuccess: Boolean; ResultText: String; ResultDBGType: TDBGType);
var
  LVal: TLocalsValue;
begin
  Clipboard.Open;
  if ASuccess then
    Clipboard.AsText := ValueToRAW(ExtractValue(ResultText, ResultDBGType.TypeName))
  else
  begin
    LVal := GetSelected;
    if (LVal <> nil) and (LVal.ResultData <> nil) then begin
      Clipboard.Open;
      Clipboard.AsText := ValueToRAW(FWatchPrinter.PrintWatchValue(LVal.ResultData, DefaultWatchDisplayFormat, LVal.Name));
      Clipboard.Close;
    end;
  end;
  Clipboard.Close;
  FreeAndNil(ResultDBGType);
end;

procedure TLocalsDlg.CopyValueEvaluateCallback(Sender: TObject;
  ASuccess: Boolean; ResultText: String; ResultDBGType: TDBGType);
var
  LVal: TLocalsValue;
begin
  Clipboard.Open;
  if ASuccess then
    Clipboard.AsText := ExtractValue(ResultText, ResultDBGType.TypeName)
  else begin
    LVal := GetSelected;
    if (LVal <> nil) and (LVal.ResultData <> nil) then begin
      Clipboard.Open;
      Clipboard.AsText := FWatchPrinter.PrintWatchValue(LVal.ResultData, DefaultWatchDisplayFormat, LVal.Name);
      Clipboard.Close;
    end;
  end;
  Clipboard.Close;
  FreeAndNil(ResultDBGType);
end;

procedure TLocalsDlg.ClearTree(OnlyClearNodeData: boolean);
var
  VNode: PVirtualNode;
begin
  for VNode in vtLocals.NoInitNodes do begin
    vtLocals.NodeItem[VNode] := nil;
    if OnlyClearNodeData then
      FLocalsTreeMgr.UpdateColumnsText(nil, nil, VNode);
  end;

  if not OnlyClearNodeData then
    vtLocals.Clear;
end;

procedure TLocalsDlg.LocalsAnyChanged(Sender: TObject);
begin
  if SnapshotManager.Snapshots.Count = 0 then
    FLocalsTreeMgr.ClearOutdatedTrackingIdData;
end;

{ TDbgTreeViewLocalsValueMgr }

function TDbgTreeViewLocalsValueMgr.WatchAbleResultFromNode(AVNode: PVirtualNode
  ): IWatchAbleResultIntf;
begin
  Result := TIdeLocalsValue(TreeView.NodeItem[AVNode]);
end;

function TDbgTreeViewLocalsValueMgr.WatchAbleResultFromObject(
  AWatchAble: TObject): IWatchAbleResultIntf;
begin
  Result := TIdeLocalsValue(AWatchAble);
end;

function TDbgTreeViewLocalsValueMgr.GetTrackingIdFor(AWatchAble: TObject): string;
begin
  Result := TIdeLocalsValue(AWatchAble).Name;
end;

function TDbgTreeViewLocalsValueMgr.GetFieldAsText(Nd: PVirtualNode;
  AWatchAble: TObject; AWatchAbleResult: IWatchAbleResultIntf;
  AField: TTreeViewDataToTextField; AnOpts: TTreeViewDataToTextOptions): String;
var
  ResData: TWatchResultData;
  DispFormat: TWatchDisplayFormat;
  s: String;
begin
  if AWatchAbleResult = nil then
    exit(inherited);

  Result := '';
  case AField of
    vdfName:
      if AWatchAble <> nil then
        Result := TIdeLocalsValue(AWatchAble).Name
      else
        exit(inherited);
    vdfValue: begin
        if AWatchAble = nil then
          exit(inherited);
        if AWatchAbleResult = nil then begin
          Result := '<'+DbgValueNotEvaluated+'>';
          exit;
        end;
        if not AWatchAbleResult.Enabled then begin
          Result := '<disabled>';
          exit;
        end;
        if vdoUnQuoted in AnOpts then begin
          ResData := AWatchAbleResult.ResultData;
          while ResData <> nil do begin
            case ResData.ValueKind of
              rdkVariant: ResData := ResData.DerefData;
              rdkConvertRes: ResData := ResData.ConvertedRes;
              rdkPointerVal: if (ResData.DerefData <> nil) and (ResData.DerefData.ValueKind in [rdkString, rdkWideString, rdkChar]) then
                ResData := ResData.DerefData;
              //rdkPCharOrString:
              else break;
            end;
          end;
          if (ResData <> nil) and (ResData.ValueKind in [rdkString, rdkWideString, rdkChar]) then begin
            Result := ResData.AsString;
            exit;
          end;
        end;

        DispFormat := DefaultWatchDisplayFormat; // TODO TIdeLocalsValue(AWatchAble).DisplayFormat
        if vdoAllowMultiLine in AnOpts then
          FLocalsDlg.FWatchPrinter.FormatFlags := [rpfIndent, rpfMultiLine];
        try
          ResData :=  AWatchAbleResult.ResultData;
          if (ResData <> nil) and
             not( (ResData.ValueKind = rdkPrePrinted) and (AWatchAbleResult.TypeInfo <> nil) )
          then begin
            Result := FLocalsDlg.FWatchPrinter.PrintWatchValue(ResData, DispFormat, TIdeLocalsValue(AWatchAble).Name);
          end
          else begin
            s := AnsiUpperCase(TIdeLocalsValue(AWatchAble).Name);
            if (AWatchAbleResult.TypeInfo = nil) or
               not GlobalValueFormatterSelectorList.FormatValue(AWatchAbleResult.TypeInfo,
               AWatchAbleResult.Value, DispFormat, Result, s, s)
            then begin
              Result := AWatchAbleResult.Value;
            end;
          end;
        finally
          FLocalsDlg.FWatchPrinter.FormatFlags := [rpfClearMultiLine];
        end;
      end;
    vdfDataAddress: begin
      ResData :=  AWatchAbleResult.ResultData;
      if (ResData <> nil) and ResData.HasDataAddress then begin
        DispFormat := DefaultWatchDisplayFormat;
        Result := FLocalsDlg.FWatchPrinter.PrintWatchValueDataAddress(ResData, DispFormat);
      end;
    end;
  end;
end;

procedure TDbgTreeViewLocalsValueMgr.UpdateColumnsText(AWatchAble: TObject;
  AWatchAbleResult: IWatchAbleResultIntf; AVNode: PVirtualNode);
var
  WatchValueStr, s, LName: String;
  ResData: TWatchResultData;
  DispFormat: TWatchDisplayFormat;
  CachedResIntf: IWatchAbleResultIntf;
  CacheColor: TIdeCustomHighlighterAttributesModifier;
  IsCached, CanCache: Boolean;

  function AdjustColor(AColor: TColor): TColor;
  begin
    Result := AColor;
    if not IsCached then
      exit;
    FAttributeMergeRes.Clear;
    FAttributeMergeRes.Foreground := AColor;
    FAttributeMergeRes.Merge(CacheColor);
    FAttributeMergeRes.FinishMerge;
    Result := FAttributeMergeRes.Foreground;
  end;

  procedure ClearAllCached;
  var
    N: PVirtualNode;
    C: IWatchAbleResultIntf;
  begin
    CachedResIntf := nil; // will be cleared
    for N in TreeView.NoInitNodes do begin
      C := IWatchAbleResultIntf(TreeView.NodeItem2[AVNode]);
      if C <> nil then begin
        TreeView.NodeItem2[AVNode] := nil;
        C.ReleaseReference;
      end;
    end;
  end;

begin
  LName := '';
  if AWatchAble <> nil then
    LName := TIdeLocalsValue(AWatchAble).Name;

  IsCached := False;
  CacheColor := WatchesColorsHL.AttrShadowLastValue;
  CanCache := (CacheColor.Foreground <> clNone);
  CachedResIntf := IWatchAbleResultIntf(TreeView.NodeItem2[AVNode]);
  if CanCache and (FLocalsDlg.GetSelectedSnapshot = nil) then begin
    if (CachedResIntf <> nil) and
       ( (DebugBoss.State in [dsRun, dsError, dsStop]) or
         ( (DebugBoss.State in [dsPause, dsInternalPause]) and
           (AWatchAbleResult = nil) and (FLocalsDlg.GetStackframe = 0)
         )
       )
    then begin
      AWatchAbleResult := CachedResIntf;
      LName := TreeView.NodeText[AVNode, TLocalsDlg.COL_NAME_CACHE];
      CachedResIntf := nil;
      IsCached := True;
    end
    else
    if (AWatchAble <> nil) and (AWatchAbleResult <> nil) and
       (DebugBoss.State in [dsPause, dsInternalPause]) and
       (FLocalsDlg.GetStackFrame = 0) and
       (AWatchAbleResult.Enabled)
    then begin
      if (AWatchAbleResult.Validity in [ddsValid, ddsError]) then begin
        AWatchAbleResult.AddReference;
        TreeView.NodeItem2[AVNode] := AWatchAbleResult;
        if FCachedNodesThreadId <> AWatchAbleResult.GetThreadId then
          ClearAllCached;
        FCachedNodesThreadId := AWatchAbleResult.GetThreadId;
        TreeView.NodeText[AVNode, TLocalsDlg.COL_NAME_CACHE] := LName;
        if CachedResIntf <> nil then
          CachedResIntf.ReleaseReference;
        CachedResIntf := nil;
      end
      else
      if (CachedResIntf <> nil) and (AWatchAbleResult.Validity in [ddsEvaluating, ddsRequested]) and
         (AWatchAbleResult.GetThreadId = FCachedNodesThreadId)
      then begin
        AWatchAbleResult := CachedResIntf;
        LName := TreeView.NodeText[AVNode, TLocalsDlg.COL_NAME_CACHE];
        CachedResIntf := nil;
        IsCached := True;
      end;
    end;
  end;
  if CachedResIntf <> nil then begin
    CachedResIntf.ReleaseReference;
    TreeView.NodeItem2[AVNode] := nil;
  end;

  if AWatchAbleResult = nil then begin
    TreeView.NodeText[AVNode, 1] := '<'+DbgValueNotEvaluated+'>';
    TreeView.SetNodeTextColor(AVNode, 1, WatchesColorsHL.AttrUnknown.Foreground);
    exit;
  end;

  ResData :=  AWatchAbleResult.ResultData;
  DispFormat := DefaultWatchDisplayFormat; // TODO TIdeLocalsValue(AWatchAble).DisplayFormat
  if (ResData <> nil) and
     not( (ResData.ValueKind = rdkPrePrinted) and (AWatchAbleResult.TypeInfo <> nil) )
  then begin
    FLocalsDlg.FWatchPrinter.FormatFlags := [rpfClearMultiLine];
    WatchValueStr := FLocalsDlg.FWatchPrinter.PrintWatchValue(ResData, DispFormat, LName);
    WatchValueStr := LimitTextLength(WatchValueStr, FLocalsDlg.MAX_GRID_VALUE_LEN);
  end
  else begin
    s := AnsiUpperCase(LName);
    if (AWatchAbleResult.TypeInfo = nil) or
       not GlobalValueFormatterSelectorList.FormatValue(AWatchAbleResult.TypeInfo,
       AWatchAbleResult.Value, DispFormat, WatchValueStr, s, s)
    then begin
      WatchValueStr := ClearMultiline(AWatchAbleResult.Value, FLocalsDlg.MAX_GRID_VALUE_LEN);
    end;
  end;
  if AWatchAble <> nil then
    TreeView.NodeText[AVNode, 0] := TIdeLocalsValue(AWatchAble).DisplayName;
  TreeView.NodeText[AVNode, 1] := WatchValueStr;
  case AWatchAbleResult.Validity of
    ddsUnknown, ddsInvalid:
      TreeView.SetNodeTextColor(AVNode, 1, WatchesColorsHL.AttrUnknown.Foreground);
    ddsRequested, ddsEvaluating:
      TreeView.SetNodeTextColor(AVNode, 1, WatchesColorsHL.AttrEvaluating.Foreground);
    ddsError:
      TreeView.SetNodeTextColor(AVNode, 1, WatchesColorsHL.AttrError.Foreground);
    else
      TreeView.SetNodeTextColor(AVNode, 1, AdjustColor(TreeView.Font.Color));
  end;

  if (ResData <> nil) and (ResData.HasDataAddress) then
    TreeView.NodeText[AVNode, 2] := FLocalsDlg.FWatchPrinter.PrintWatchValueDataAddress(ResData, DispFormat);
end;

procedure TDbgTreeViewLocalsValueMgr.ConfigureNewSubItem(AWatchAble: TObject);
begin
  TSubLocalsValue(AWatchAble).OnChange := @FLocalsDlg.SubLocalChanged;
end;

constructor TDbgTreeViewLocalsValueMgr.Create(ATreeView: TDbgTreeView);
begin
  FAttributeMergeRes := TLazEditTextAttributeMergeResult.Create;
  inherited Create(ATreeView);
end;

destructor TDbgTreeViewLocalsValueMgr.Destroy;
begin
  inherited Destroy;
  FAttributeMergeRes.Free;
end;

initialization

  LocalsDlgWindowCreator := IDEWindowCreators.Add(DebugDialogNames[ddtLocals]);
  LocalsDlgWindowCreator.OnCreateFormProc := @CreateDebugDialog;
  LocalsDlgWindowCreator.OnSetDividerSize := @LocalsDlgColSizeSetter;
  LocalsDlgWindowCreator.OnGetDividerSize := @LocalsDlgColSizeGetter;
  LocalsDlgWindowCreator.DividerTemplate.Add('LocalsName',  COL_LOCALS_NAME,  @drsColWidthName);
  LocalsDlgWindowCreator.DividerTemplate.Add('LocalsValue', COL_LOCALS_VALUE, @drsColWidthValue);
  LocalsDlgWindowCreator.DividerTemplate.Add('LocalsAddr', COL_ADDR_VALUE, @drsColWidthAddr);
  LocalsDlgWindowCreator.CreateSimpleLayout;

  DBG_DATA_MONITORS := DebugLogger.FindOrRegisterLogGroup('DBG_DATA_MONITORS' {$IFDEF DBG_DATA_MONITORS} , True {$ENDIF} );

end.

