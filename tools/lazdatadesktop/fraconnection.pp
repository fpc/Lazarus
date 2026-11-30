unit fraconnection;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, DB,
  Forms, Graphics, Controls, ComCtrls, ExtCtrls, RTTIGrids,
  fpdatadict, fraquery, dmImages, SQLSourceEdit;

{$IF DECLARED(TDDObjectDef)}
{$DEFINE DDFULLMODEL}
{$ENDIF}

type

  { TConnTreeNode }

  TConnTreeNode = class(TTreeNode)
  private
    FObjectType: TObjectType;
    FFilled: Boolean;
  public
    // Kind of database object the node shows
    property ObjectType : TObjectType read FObjectType write FObjectType;
    // True once the children of a group node were read from the database
    property Filled : Boolean read FFilled write FFilled;
  end;

  { TConnectionFrame }

  TConnectionFrame = class(TFrame)
    FTV: TTreeView;
    FSplit: TSplitter;
    FPC: TPageControl;
    FTSQuery: TTabSheet;
    FTSDisplay: TTabSheet;
    FDisplay: TPanel;
    procedure DoSelectNode(Sender: TObject);
    procedure DoTabChange(Sender: TObject);
  private
    FDescription: String;
    FEngine: TFPDDEngine;
    FQueryPanel : TQueryFrame;
    FDD : TFPDataDictionary;
    FSQLEngine : TFPDDSQLEngine;
    FBrowseObject : TObject;
    FGrid : TTIPropertyGrid;
    FSQLView : TSQLSourceEdit;
    procedure AddPair(LV: TListView; Const AName, AValue: String);
    procedure ClearDisplay;
    procedure DoCreateNodeClass(Sender: TCustomTreeView; var NodeClass: TTreeNodeClass);
    procedure DoExpanding(Sender: TObject; Node: TTreeNode; var AllowExpansion: Boolean);
    function GetCurrentObjectType: TObjectType;
    function NewNode(TV: TTreeView; ParentNode: TTreeNode; ACaption: String;
      AImageIndex: Integer; AObjectType : TObjectType = otUnknown): TTreeNode;
    procedure SelectConnection;
    procedure SelectField(TableName, FieldName: String);
    procedure SelectFields(TableName: String);
    procedure SelectIndexes(TableName: String);
    procedure SelectTable(TableName: String);
    procedure SelectTables;
    procedure SetDescription(const AValue: String);
    procedure SetEngine(const AValue: TFPDDEngine);
    procedure ShowDatabase;
    procedure ShowFields(ATableName: String; ATV: TTreeView; ParentNode: TTreeNode);
    procedure ShowFields(ATableName: String; ALV: TListView);
    procedure ShowIndexes(ATableName: String; ATV: TTreeView; ParentNode: TTreeNode);
    procedure ShowIndexes(ATableName: String; ALV: TListView);
    procedure ShowTableData(ATableName: String);
    procedure ShowTables(ATV : TTreeView;ParentNode: TTreeNode; AddSubNodes : Boolean = False);
    procedure DoOpenScript(Sender: TObject; const aScript: String);
{$IFDEF DDFULLMODEL}
    procedure DoGridModified(Sender: TObject);
    procedure FillGroup(aNode: TConnTreeNode);
    procedure GetObjectNames(aGroup: TObjectType; aList: TStrings);
    function ImportBrowseObject(aItemType: TObjectType; const aName: String): TObject;
    procedure SelectGroup(aNode: TConnTreeNode);
    procedure SelectBrowseObject(aNode: TConnTreeNode);
    procedure ShowObjectGroups(aParent: TTreeNode);
    procedure ShowCreateSQL;
{$ENDIF}
  Public
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy; override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    Procedure Connect(Connectstring : String);
    Procedure DisConnect;
    Function CanCreateCode : Boolean;
    Function CanCreateSQL : Boolean;
    Procedure CreateCode;
    Procedure CreateSQL;
    // Put aSQL in the query editor and show the query tab
    Procedure ShowQuery(const aSQL : String);
    Property Engine : TFPDDEngine Read FEngine Write SetEngine;
    Property ObjectType : TObjectType Read GetCurrentObjectType;
    Property Description : String Read FDescription Write SetDescription;
  end;

  { TConnectionEditor }

  TConnectionEditor = Class(TTabSheet)
  private
    FFrame: TConnectionFrame;
  Public
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy; override;
    Property Frame : TConnectionFrame Read FFrame;
  end;


implementation

{$r *.lfm}

uses typinfo, fradata, lazdatadeskstr, frmgeneratesql, sqltypes, LazDDSQL, frmDDLScript;

{$IFDEF DDFULLMODEL}
Const
  BrowseGroups : Array[0..8] of TObjectType = (
    otSchemaDefs, otDomainDefs, otUserTypeDefs, otSequenceDefs, otExceptionDefs,
    otViewDefs, otProcedureDefs, otTriggerDefs, otRoleDefs);
  BrowseGroupTypes = [otSchemaDefs, otDomainDefs, otUserTypeDefs, otSequenceDefs, otExceptionDefs,
    otViewDefs, otProcedureDefs, otTriggerDefs, otRoleDefs];

// True if aType is the item type of a browse group
Function IsBrowseItem(aType : TObjectType) : Boolean;

begin
  Result:=(aType>Low(TObjectType)) and (Pred(aType) in BrowseGroupTypes);
end;


// Engine capability needed to list the objects of a group
Function GroupCapability(aGroup : TObjectType) : TFPDDEngineCapability;

begin
  Case aGroup of
    otSchemaDefs    : Result:=ecSchemas;
    otDomainDefs    : Result:=ecDomains;
    otUserTypeDefs  : Result:=ecUserTypes;
    otSequenceDefs  : Result:=ecSequences;
    otExceptionDefs : Result:=ecExceptions;
    otViewDefs      : Result:=ecViews;
    otProcedureDefs : Result:=ecProcedures;
    otTriggerDefs   : Result:=ecTriggers;
    otRoleDefs      : Result:=ecRoles;
  else
    Result:=ecImport;
  end;
end;


// Caption of a group node
Function GroupCaption(aGroup : TObjectType) : String;

begin
  Case aGroup of
    otSchemaDefs    : Result:=SNodeSchemas;
    otDomainDefs    : Result:=SNodeDomains;
    otUserTypeDefs  : Result:=SNodeUserTypes;
    otSequenceDefs  : Result:=SNodeSequences;
    otExceptionDefs : Result:=SNodeExceptions;
    otViewDefs      : Result:=SNodeViews;
    otProcedureDefs : Result:=SNodeProcedures;
    otTriggerDefs   : Result:=SNodeTriggers;
    otRoleDefs      : Result:=SNodeRoles;
  else
    Result:='';
  end;
end;


// Image index of a group node or of an item node
Function BrowseImage(aType : TObjectType) : Integer;

begin
  Case aType of
    otSchemaDefs    : Result:=iiSchemas;
    otSchemaDef     : Result:=iiSchema;
    otDomainDefs    : Result:=iiDomains;
    otDomainDef     : Result:=iiDomain;
    otUserTypeDefs  : Result:=iiUserTypes;
    otUserTypeDef   : Result:=iiUserType;
    otSequenceDefs  : Result:=iiSequences;
    otSequenceDef   : Result:=iiSequence;
    otExceptionDefs : Result:=iiExceptions;
    otExceptionDef  : Result:=iiException;
    otViewDefs      : Result:=iiViews;
    otViewDef       : Result:=iiView;
    otProcedureDefs : Result:=iiProcedures;
    otProcedureDef  : Result:=iiProcedure;
    otTriggerDefs   : Result:=iiTriggers;
    otTriggerDef    : Result:=iiTrigger;
    otRoleDefs      : Result:=iiRoles;
    otRoleDef       : Result:=iiRole;
  else
    Result:=-1;
  end;
end;
{$ENDIF}

  { TConnectionEditor }

constructor TConnectionEditor.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FFrame:=TConnectionFrame.CReate(Self);
  FFrame.Parent:=Self;
  FFrame.Align:=alClient;
end;

destructor TConnectionEditor.Destroy;
begin
  FreeAndNil(FFrame);
  inherited Destroy;
end;

{ TConnectionFrame }

procedure TConnectionFrame.SetEngine(const AValue: TFPDDEngine);
begin
  if FEngine=AValue then exit;
  If (FEngine<>Nil) then
    FEngine.Disconnect;
  FreeAndNil(FSQLEngine);
  FEngine:=AValue;
  FQuerypanel.Engine:=AValue;
  If (FEngine<>Nil) then
    begin
    FEngine.FreeNotification(Self);
    FTSQuery.TabVisible:=(ecRunquery in Fengine.EngineCapabilities);
    end
  else
    FTSQuery.TabVisible:=False;
end;

constructor TConnectionFrame.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FTSDisplay.Caption:=SSelectedObject;
  FTSQuery.Caption:=SQuery;
  // Query panel
  FQueryPanel:= TQueryFrame.Create(Self);
  FQueryPanel.Name:='FQueryPanel';
  FQueryPanel.Parent:=FTSQuery;
  FQueryPanel.Align:=alClient;
  FTV.Images := ImgDatamodule.AppImages;
  FTV.OnCreateNodeClass:=@DoCreateNodeClass;
  FTV.OnExpanding:=@DoExpanding;
end;

destructor TConnectionFrame.Destroy;
begin
  If Assigned(FEngine) then
    FEngine.Disconnect;
  ClearDisplay;
  FreeAndNil(FSQLEngine);
  inherited Destroy;
end;

procedure TConnectionFrame.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  If (Operation=opRemove) and (AComponent=FEngine) then
    FEngine:=Nil;
end;

procedure TConnectionFrame.Connect(Connectstring : String);
begin
  If FEngine.Connect(ConnectString) then
    ShowDatabase;
end;

procedure TConnectionFrame.DisConnect;
begin
  If Assigned(FEngine) then
    FEngine.Disconnect;
end;

function TConnectionFrame.CanCreateCode: Boolean;

Var
  C : TControl;

begin
  C:=Nil;
  Result:=False;
  If FPC.ActivePage=FTSQuery then
    begin
    Result:=Assigned(FQueryPanel.Dataset) and FQueryPanel.Dataset.Active;
    end
  else  If FPC.ActivePage=FTSDisplay then
    begin
    if FDisplay.ControlCount>0 then
      C:=FDisplay.Controls[0];
    If Not (C is TDataFrame) then
      C:=Nil;
    Result:=Assigned(C);
    end;
end;

function TConnectionFrame.CanCreateSQL: Boolean;
begin
  Result:=(ObjectType in [otTable,otFields,otField,otTableData,otIndexDefs]) or IsDDLObject(FBrowseObject);
end;


procedure TConnectionFrame.ShowQuery(const aSQL: String);

begin
  if not FTSQuery.TabVisible then
    Exit;
  FPC.ActivePage:=FTSQuery;
  FQueryPanel.ActivatePanel;
  FQueryPanel.SetSQL(aSQL);
end;


procedure TConnectionFrame.DoOpenScript(Sender: TObject; const aScript: String);

begin
  ShowQuery(aScript);
end;

procedure TConnectionFrame.CreateSQL;

Var
  N,PN,PPN : TTreeNode;
  TN : String;
  TS : TDDTableDefs;
  L : TStringList;
begin
  N:=FTV.Selected;
  If N=Nil then
    exit;
  if IsDDLObject(FBrowseObject) then
    begin
    TDDLScriptForm.ShowObjectScript(TPersistent(FBrowseObject),EngineDialect(FEngine),@DoOpenScript);
    exit;
    end;
  PN:=N.Parent;
  PPN:=Nil;
  If Assigned(PN) then
    PPN:=PN.Parent;
  Case ObjectType of
    otTable : TN:=N.Text;
    otFields,
    otTableData,
    otIndexDefs : TN:=PN.Text;
    otField : TN:=PPN.Text;
  else
    exit;
  end;
  TS:=TDDTableDefs.Create(TDDTableDef);
  try
    L:=TStringList.Create;
    try
      L.Add(TN);
      FEngine.ImportTables(TS,L,True);
    finally
      L.Free;
    end;
    TGenerateSQLForm.GenerateSQLDialog(TS,TN,False,EngineDialect(FEngine));
  finally
    TS.Free;
  end;
end;

procedure TConnectionFrame.CreateCode;

Var
  C : TControl;

begin
  C:=Nil;
  If FPC.ActivePage=FTSQuery then
    begin
    FQueryPanel.CreateCode;
    end
  else If FPC.ActivePage=FTSDisplay then
    begin
    if FDisplay.ControlCount>0 then
      C:=FDisplay.Controls[0];
    If (C is TDataFrame) then
      TDataFrame(C).CreateCode;
    end;
end;

function TConnectionFrame.NewNode(TV : TTreeView;ParentNode: TTreeNode;
  ACaption: String; AImageIndex : Integer; AObjectType : TObjectType = otUnknown): TTreeNode;
begin
  Result:=TV.Items.AddChild(ParentNode,ACaption);
  If AImageIndex>=0 then
    begin
    Result.ImageIndex:=AImageIndex;
    Result.SelectedIndex:=Result.ImageIndex;
    end;
  if Result is TConnTreeNode then
    TConnTreeNode(Result).ObjectType:=AObjectType;
end;


procedure TConnectionFrame.DoCreateNodeClass(Sender: TCustomTreeView; var NodeClass: TTreeNodeClass);

begin
  NodeClass:=TConnTreeNode;
end;


procedure TConnectionFrame.DoExpanding(Sender: TObject; Node: TTreeNode; var AllowExpansion: Boolean);

begin
{$IFDEF DDFULLMODEL}
  if (Node is TConnTreeNode) and (TConnTreeNode(Node).ObjectType in BrowseGroupTypes) then
    FillGroup(TConnTreeNode(Node));
{$ENDIF}
  AllowExpansion:=True;
end;


procedure TConnectionFrame.ShowDatabase;

Var
  S : String;
  FConnNode : TTreeNode;
  TablesNode : TTreeNode;

begin
  FTV.Items.BeginUpdate;
  try
    FTV.Items.Clear;
    If Assigned(FEngine) then
      begin
      S:=FDescription;
      If (S='') then
        S:=SNodeDatabase;
      FConnNode:=NewNode(FTV,Nil,S,iiConnection,otConnection);
      TablesNode:=NewNode(FTV,FConnNode,SNodeTables,iiTables,otTables);
      ShowTables(FTV,TablesNode,True);
{$IFDEF DDFULLMODEL}
      ShowObjectGroups(FConnNode);
{$ENDIF}
      FConnNode.Expand(False);
      TablesNode.Expand(False);
      FTV.Selected:=FConnNode;
      end;
  Finally
    FTV.Items.EndUpdate;
  end;
end;

function CompareSqlIdentifier(Item1, Item2: TCollectionItem): Integer;
var
   o1, o2: TSqlObjectIdenfier;
begin
     o1:=Item1 as TSqlObjectIdenfier;
     o2:=Item2 as TSqlObjectIdenfier;
     Result:=CompareStr(o1.SchemaName, o2.SchemaName);

     if Result=0
     then
       Result:=CompareStr(o1.ObjectName, o2.ObjectName);
end;

procedure TConnectionFrame.ShowTables(ATV : TTreeView;ParentNode : TTreeNode; AddSubNodes : Boolean = False);

Var
  L : TSqlObjectIdentifierList;
  I : Integer;
  N : TTreeNode;
  S : String;

begin
  L:=TSqlObjectIdentifierList.Create(TSqlObjectIdenfier);
  Try
    FEngine.GetObjectList(stTables, L);
    L.Sort(@CompareSqlIdentifier);
    For I:=0 to L.Count-1 do
      begin
      S:=L[i].ObjectName;
      If L[i].SchemaName<>'' then
        S:=L[i].SchemaName + '.' + S;
      N:=NewNode(ATV,ParentNode,S,iiTable,otTable);
      If AddSubNodes then
        begin
        NewNode(ATV,N,SNodeFields,iiFields,otFields);
        If (ecTableIndexes in FEngine.EngineCapabilities) then
          NewNode(ATV,N,SNodeIndexes,iiIndexes,otIndexDefs);
        If (ecViewTable in FEngine.EngineCapabilities) then
          NewNode(ATV,N,SNodeTabledata,iiTableData,otTableData);
        end;
      end;
  Finally
    L.Free;
  end;
end;

procedure TConnectionFrame.DoSelectNode(Sender: TObject);

Var
  N,PN,PPN : TTreeNode;

begin
  N:=FTV.Selected;
  If N=Nil then
    exit;
  PN:=N.Parent;
  PPN:=Nil;
  If Assigned(PN) then
    PPN:=PN.Parent;
  Case ObjectType of
    otUnknown    : ;
    otConnection : SelectConnection;
    otTables     : SelectTables;
    otTable      : SelectTable(N.Text);
    otFields     : If Assigned(PN) then
                     SelectFields(PN.Text);
    otField      : If Assigned(PPN) then
                     SelectField(PPN.Text,N.Text);
    otTableData  : If Assigned(PN) then
                     ShowTableData(PN.Text);
    otIndexDefs  : If Assigned(PN) then
                     SelectIndexes(PN.Text);
  else
    begin
{$IFDEF DDFULLMODEL}
    if ObjectType in BrowseGroupTypes then
      SelectGroup(TConnTreeNode(N))
    else if IsBrowseItem(ObjectType) then
      SelectBrowseObject(TConnTreeNode(N));
{$ENDIF}
    end;
  end;
end;

procedure TConnectionFrame.DoTabChange(Sender: TObject);
begin
  If FPC.ActivePage=FTSQuery then
    FQueryPanel.ActivatePanel;
end;

procedure TConnectionFrame.ShowTableData(ATableName : String);

Var
  P : TDataFrame;

begin
  ClearDisplay;
  P:=TDataFrame.Create(Self);
  P.DisplayMemoText := true; // TODO: implement a global option?
  P.TableName:=ATableName;
  P.Parent:=FDisplay;
  P.Align:=alClient;
  P.Dataset:=FEngine.ViewTable(ATableName,Self);
  P.Dataset.Open;
end;


procedure TConnectionFrame.AddPair(LV : TListView; Const AName, AValue : String);

Var
  LI : TListItem;

begin
  LI:=LV.Items.Add;
  LI.Caption:=AName;
  LI.SubItems.Add(AValue);
end;

procedure TConnectionFrame.SelectConnection;


Var
  LV : TListView;
  LC : TListColumn;
  L : TStringList;
  N,V : String;
  I : Integer;


begin
  ClearDisplay;
  LV:=TListView.Create(Self);
  LV.ViewStyle:=vsReport;
  LV.ShowColumnHeaders:=True;
  LC:=LV.Columns.Add;
  LC.Caption:=SParameter;
  LC.Width:=100;
  LC:=LV.Columns.Add;
  LC.Caption:=SValue;
  LC.Width:=300;
  LV.Parent:=FDisplay;
  LV.Align:=alClient;
  LV.BeginUpdate;
  try
    AddPair(LV,SDescription,FDescription);
    AddPair(LV,SEngineType,FEngine.Description);
    L:=TStringList.Create;
    Try
      L.CommaText:=FEngine.ConnectString;
      For I:=0 to L.Count-1 do
        begin
        L.GetNameValue(I,N,V);
        If (CompareText(N,'Password')<>0) then
          AddPair(LV,N,V);
        end;
    Finally
      L.Free;
    end;
  finally
    LV.EndUpdate;
  end;
end;

procedure TConnectionFrame.ClearDisplay;

begin
  With FDisplay do
    While (ControlCount>0) do
      Controls[ControlCount-1].Free;
  FGrid:=Nil;
  FSQLView:=Nil;
  FBrowseObject:=Nil;
  FreeAndNil(FDD);
end;

procedure TConnectionFrame.SelectTables;

Var
  TV : TTreeView;

begin
  ClearDisplay;
  TV:=TTreeView.Create(Self);
  TV.Parent:=FDisplay;
  TV.Align:=alClient;
  TV.HideSelection := false;
  TV.Images := ImgDataModule.AppImages;
  ShowTables(TV,Nil);
end;

procedure TConnectionFrame.SetDescription(const AValue: String);
begin
  if FDescription=AValue then exit;
  FDescription:=AValue;
  Caption:=AValue;
end;

procedure TConnectionFrame.SelectTable(TableName : String);

Var
  TV : TTreeView;
  TN : TTreeNode;
  N : TTreeNode;

begin
  ClearDisplay;
  TV:=TTreeView.Create(Self);
  TV.Parent:=FDisplay;
  TV.Align:=alClient;
  TV.Images := ImgDatamodule.AppImages;
  TV.HideSelection := false;
  TN:=NewNode(TV,Nil,TableName,iiTable);
  N:=NewNode(TV,TN,SNodeFields,iiFields);
  ShowFields(TableName,TV,N);
  N:=NewNode(TV,TN,SNodeIndexes,iiIndexes);
  ShowIndexes(TableName,TV,N);
  TN.Expand(True);
end;

procedure TConnectionFrame.SelectIndexes(TableName : String);

Var
  LV : TListView;
  LC : TListColumn;

begin
  ClearDisplay;
  LV:=TListView.Create(Self);
  LV.ViewStyle:=vsReport;
  LV.ShowColumnHeaders:=True;
  LC:=LV.Columns.Add;
  LC.Caption:=SColName;
  LC.Width:=200;
  LC:=LV.Columns.Add;
  LC.Caption:=SColFields;
  LC.Width:=80;
  LC:=LV.Columns.Add;
  LC.Caption:=SColOptions;
  LC.Width:=160;
  LV.Parent:=FDisplay;
  LV.Align:=alClient;
  LV.BeginUpdate;
  Try
    ShowIndexes(TableName,LV);
  Finally
    LV.EndUpdate;
  end;
end;

procedure TConnectionFrame.ShowIndexes(ATableName : String; ATV : TTreeView;ParentNode : TTreeNode);

Var
  L : TStringList;
  ID : TDDIndexDefs;
  D : TDDIndexDef;
  NI : TTreeNode;
  I : Integer;

begin
  L:=TStringList.Create;
  Try
    ID:=TDDIndexDefs.Create(ATableName);
    try
      FEngine.GetTableIndexDefs(ATableName,ID);
      For I:=0 to ID.Count-1 do
        L.AddObject(ID[I].IndexName,ID[I]);
      L.Sort;
      For I:=0 to L.Count-1 do
        begin
        D:=L.Objects[I] as TDDIndexDef;
        NI:=NewNode(ATV,ParentNode,D.IndexName,iiIndex);
        NewNode(ATV,NI,SNodeIndexFields+D.Fields,iiIndexFields);
        NewNode(ATV,NI,SNodeIndexOptions+IndexOptionsToString(D.Options),iiIndexOptions)
        end;
    finally
      ID.Free;
    end;
  Finally
    L.Free;
  end;
end;

procedure TConnectionFrame.ShowIndexes(ATableName : String; ALV : TListView);

Var
  L : TStringList;
  ID : TDDIndexDefs;
  D : TDDIndexDef;
  LI : TListItem;
  I : Integer;

begin
  L:=TStringList.Create;
  Try
    ID:=TDDIndexDefs.Create(ATableName);
    try
      FEngine.GetTableIndexDefs(ATableName,ID);
      For I:=0 to ID.Count-1 do
        L.AddObject(ID[I].IndexName,ID[I]);
      L.Sort;
      For I:=0 to L.Count-1 do
        begin
        D:=L.Objects[I] as TDDIndexDef;
        LI:=ALV.Items.Add;
        LI.Caption:=D.IndexName;
        LI.SubItems.Add(D.Fields);
        LI.SubItems.Add(IndexOptionsToString(D.Options));
        end;
    finally
      ID.Free;
    end;
  Finally
    L.Free;
  end;
end;

procedure TConnectionFrame.ShowFields(ATableName : String; ATV : TTreeView;ParentNode : TTreeNode);

Var
  L : TStringList;
  I : Integer;
  TD : TDDTableDef;
begin
  L:=TStringList.Create;
  Try
    TD:=TDDTableDef.Create(Nil);
    Try
      TD.TableName:=ATableName;
      FEngine.ImportFields(TD);
      For I:=0 to TD.Fields.Count-1 do
        L.Add(TD.Fields[I].FieldName);
    Finally
      TD.Free;
    end;
    L.Sorted:=True;
    For I:=0 to L.Count-1 do
      NewNode(ATV,ParentNode,L[I],iiField);
  Finally
    L.Free;
  end;
end;

procedure TConnectionFrame.ShowFields(ATableName : String; ALV : TListView);

Var
  L : TStringList;
  I : Integer;
  TD : TDDTableDef;
  FD : TDDFieldDef;
  LI : TListItem;

begin
  L:=TStringList.Create;
  Try
    TD:=TDDTableDef.Create(Nil);
    Try
      TD.TableName:=ATableName;
      FEngine.ImportFields(TD);
      For I:=0 to TD.Fields.Count-1 do
        L.AddObject(TD.Fields[I].FieldName,TD.Fields[I]);
      L.Sorted:=True;
      For I:=0 to L.Count-1 do
        begin
        LI:=ALV.Items.Add;
        FD:=L.Objects[I] as TDDFieldDef;
        LI.Caption:=FD.FieldName;
        LI.SubItems.Add(GetEnumName(TypeInfo(TFieldType),Ord(FD.FieldType)));
        LI.SubItems.Add(IntToStr(FD.Size));
        LI.SubItems.Add(BoolToStr(FD.Required,SYes,SNo));
        LI.SubItems.Add(BoolToStr(FD.ReadOnly,SYes,SNo));
        end;
    Finally
      TD.Free;
    end;
  Finally
    L.Free;
  end;
end;

procedure TConnectionFrame.SelectFields(TableName : String);

Var
  LV : TListView;
  LC : TListColumn;

begin
  ClearDisplay;
  LV:=TListView.Create(Self);
  LV.ViewStyle:=vsReport;
  LV.ShowColumnHeaders:=True;
  LC:=LV.Columns.Add;
  LC.Caption:=SColName;
  LC.Width:=200;
  LC:=LV.Columns.Add;
  LC.Caption:=SColType;
  LC.Width:=80;
  LC:=LV.Columns.Add;
  LC.Caption:=SColSize;
  LC.Width:=90;
  LC:=LV.Columns.Add;
  LC.Caption:=SColRequired;
  LC.Width:=90;
  LC:=LV.Columns.Add;
  LC.Caption:=SColReadonly;
  LC.Width:=90;
  LV.Parent:=FDisplay;
  LV.Align:=alClient;
  LV.BeginUpdate;
  Try
    ShowFields(TableName,LV);
  Finally
    LV.EndUpdate;
  end;
end;

procedure TConnectionFrame.SelectField(TableName,FieldName : String);

begin
end;

function TConnectionFrame.GetCurrentObjectType: TObjectType;

begin
  Result:=otUnknown;
  if FTV.Selected is TConnTreeNode then
    Result:=TConnTreeNode(FTV.Selected).ObjectType;
end;

{$IFDEF DDFULLMODEL}
procedure TConnectionFrame.ShowObjectGroups(aParent: TTreeNode);

Var
  lCaps : TFPDDEngineCapabilities;
  lGroup : TObjectType;
  N : TTreeNode;

begin
  lCaps:=FEngine.EngineCapabilities;
  For lGroup in BrowseGroups do
    if GroupCapability(lGroup) in lCaps then
      begin
      N:=NewNode(FTV,aParent,GroupCaption(lGroup),BrowseImage(lGroup),lGroup);
      N.HasChildren:=True;
      end;
end;


procedure TConnectionFrame.GetObjectNames(aGroup: TObjectType; aList: TStrings);

begin
  Case aGroup of
    otSchemaDefs    : FEngine.GetSchemaList(aList);
    otDomainDefs    : FEngine.GetDomainList(aList);
    otUserTypeDefs  : FEngine.GetUserTypeList(aList);
    otSequenceDefs  : FEngine.GetSequenceList(aList);
    otExceptionDefs : FEngine.GetExceptionList(aList);
    otViewDefs      : FEngine.GetViewList(aList);
    otProcedureDefs : FEngine.GetProcedureList(aList);
    otTriggerDefs   : FEngine.GetTriggerList(aList);
    otRoleDefs      : FEngine.GetRoleList(aList);
  else
    ;
  end;
end;


procedure TConnectionFrame.FillGroup(aNode: TConnTreeNode);

Var
  L : TStringList;
  I : Integer;
  lItem : TObjectType;

begin
  if aNode.Filled then
    exit;
  aNode.Filled:=True;
  lItem:=Succ(aNode.ObjectType);
  L:=TStringList.Create;
  FTV.Items.BeginUpdate;
  try
    L.Sorted:=True;
    L.Duplicates:=dupAccept;
    GetObjectNames(aNode.ObjectType,L);
    aNode.DeleteChildren;
    For I:=0 to L.Count-1 do
      NewNode(FTV,aNode,L[I],BrowseImage(lItem),lItem);
    aNode.HasChildren:=L.Count>0;
  finally
    FTV.Items.EndUpdate;
    L.Free;
  end;
end;


function TConnectionFrame.ImportBrowseObject(aItemType: TObjectType; const aName: String): TObject;

Var
  L : TStringList;
  lColl : TCollection;

begin
  Result:=Nil;
  FreeAndNil(FDD);
  FDD:=TFPDataDictionary.Create;
  L:=TStringList.Create;
  try
    L.Add(aName);
    Case aItemType of
      otSchemaDef    : FEngine.ImportSchemas(FDD.Schemas,L,False);
      otDomainDef    : FEngine.ImportDomains(FDD.Domains,L,False);
      otUserTypeDef  : FEngine.ImportUserTypes(FDD.UserTypes,L,False);
      otSequenceDef  : FEngine.ImportSequences(FDD.Sequences,L,False);
      otExceptionDef : FEngine.ImportExceptions(FDD.Exceptions,L,False);
      otViewDef      : FEngine.ImportViews(FDD.Views,L,False);
      otProcedureDef : FEngine.ImportProcedures(FDD.Procedures,L,False);
      otTriggerDef   : FEngine.ImportTriggers(FDD.Triggers,L,False);
      otRoleDef      : FEngine.ImportRoles(FDD.Roles,L,False);
    else
      ;
    end;
  finally
    L.Free;
  end;
  Case aItemType of
    otSchemaDef    : lColl:=FDD.Schemas;
    otDomainDef    : lColl:=FDD.Domains;
    otUserTypeDef  : lColl:=FDD.UserTypes;
    otSequenceDef  : lColl:=FDD.Sequences;
    otExceptionDef : lColl:=FDD.Exceptions;
    otViewDef      : lColl:=FDD.Views;
    otProcedureDef : lColl:=FDD.Procedures;
    otTriggerDef   : lColl:=FDD.Triggers;
    otRoleDef      : lColl:=FDD.Roles;
  else
    lColl:=Nil;
  end;
  if Assigned(lColl) and (lColl.Count>0) then
    Result:=lColl.Items[0];
end;


procedure TConnectionFrame.SelectGroup(aNode: TConnTreeNode);

Var
  LV : TListView;
  LC : TListColumn;
  I : Integer;

begin
  ClearDisplay;
  FillGroup(aNode);
  LV:=TListView.Create(Self);
  LV.ViewStyle:=vsReport;
  LV.ShowColumnHeaders:=True;
  LV.SmallImages:=ImgDatamodule.AppImages;
  LC:=LV.Columns.Add;
  LC.Caption:=SColName;
  LC.Width:=300;
  LV.Parent:=FDisplay;
  LV.Align:=alClient;
  LV.BeginUpdate;
  try
    For I:=0 to aNode.Count-1 do
      With LV.Items.Add do
        begin
        Caption:=aNode.Items[I].Text;
        ImageIndex:=aNode.Items[I].ImageIndex;
        end;
  finally
    LV.EndUpdate;
  end;
end;


procedure TConnectionFrame.SelectBrowseObject(aNode: TConnTreeNode);

Var
  lSplit : TSplitter;

begin
  ClearDisplay;
  FBrowseObject:=ImportBrowseObject(aNode.ObjectType,aNode.Text);
  if not (FBrowseObject is TPersistent) then
    exit;
  FSQLView:=TSQLSourceEdit.Create(Self);
  FSQLView.Parent:=FDisplay;
  FSQLView.Align:=alClient;
  FGrid:=TTIPropertyGrid.Create(Self);
  FGrid.Parent:=FDisplay;
  FGrid.Align:=alTop;
  FGrid.Height:=FDisplay.ClientHeight div 2;
  FGrid.TIObject:=TPersistent(FBrowseObject);
  FGrid.OnModified:=@DoGridModified;
  lSplit:=TSplitter.Create(Self);
  lSplit.Parent:=FDisplay;
  lSplit.Align:=alTop;
  lSplit.Top:=FGrid.Top+FGrid.Height;
  ShowCreateSQL;
end;


procedure TConnectionFrame.ShowCreateSQL;

begin
  if not (Assigned(FSQLView) and Assigned(FBrowseObject)) then
    exit;
  if FSQLEngine=Nil then
    FSQLEngine:=FEngine.CreateSQLEngine;
  FSQLView.ShowText(SCreateStatement,ObjectCreateSQL(FSQLEngine,FBrowseObject));
end;


procedure TConnectionFrame.DoGridModified(Sender: TObject);

begin
  ShowCreateSQL;
end;
{$ENDIF}

end.

