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
}
unit dicteditor;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpdatadict,
  Controls, ComCtrls, ExtCtrls, Graphics, Menus, Dialogs, RTTIGrids,
  LazUTF8, SQLSourceEdit;

{$IF DECLARED(TDDObjectDef)}
{$DEFINE DDFULLMODEL}
{$ENDIF}

Type
  TEditObjectType = (eotUnknown,eotDictionary,
                 eotTables,eotTable,
                 eotFields,eotField,
                 eotIndexes,eotIndex,
                 eotSequences,eotSequence,
                 eotForeignKeys,eotForeignKey,
                 eotDomains,eotDomain,
                 eotCheckConstraints,eotCheckConstraint,
                 eotUniqueConstraints,eotUniqueConstraint,
                 eotTableTriggers,
                 eotSchemas,eotSchema,
                 eotViews,eotView,
                 eotColumns,eotColumn,
                 eotProcedures,eotProcedure,
                 eotParams,eotParam,
                 eotTriggers,eotTrigger,
                 eotExceptions,eotException,
                 eotRoles,eotRole,
                 eotGrants,eotGrant,
                 eotUserTypes,eotUserType);
  TEditObjectTypes = Set of TEditObjectType;

Const
  BaseObjectTypes = [eotTable,eotDomain,eotSequence,
                     eotField,eotIndex,eotForeignKey];
{$IFDEF DDFULLMODEL}
  FullModelObjectTypes = [eotCheckConstraint,eotUniqueConstraint,eotSchema,eotView,
                          eotColumn,eotProcedure,eotParam,eotTrigger,eotException,
                          eotRole,eotGrant,eotUserType];
{$ELSE}
  FullModelObjectTypes = [];
{$ENDIF}
  // Object types that can be edited and created in this build
  SingleObjectTypes : TEditObjectTypes = BaseObjectTypes + FullModelObjectTypes;

Type

  { TDDTreeNode }

  TDDTreeNode = Class(TTreeNode)
  Private
    FObjectType : TEditObjectType;
  Public
    // Kind of object or object list this node shows
    Property ObjectType : TEditObjectType Read FObjectType Write FObjectType;
  end;

  { TDataDictEditor }

  TDataDictEditor = Class(TTabSheet)
  private
    FDD: TFPDataDictionary;
    FModified: Boolean;
    FTV : TTreeView;
    FEdit : TPanel;
    FSplit : TSplitter;
    FGrid : TTIPropertyGrid;
    FSource : TSQLSourceEdit;
    FAllowDoubleClick : TEditObjectType;
    FDDNode : TTreeNode;
    FMenu : TPopupMenu;
    FMINewContext,
    FMINew,
    FMIDeleteObject: TMenuItem;
    Function AddNewItemPopup(aParent : TMenuItem; aObjectType: TEditObjectType) : TMenuItem;
    procedure CreateGUI;
    function CreateTreeView(aParent : TWinControl) : TTreeView;
    procedure DoCreateNodeClass(Sender: TCustomTreeView; var NodeClass: TTreeNodeClass);
    procedure DoDoubleClick(Sender: TObject);
    procedure DoNewObject(Sender: TObject);
    procedure DoDeleteObject(Sender: TObject);
    procedure DoSourceModified(Sender: TObject);
    function GetCurrentObject: TPersistent;
    Function NewNode (TV : TTreeView;ParentNode : TTreeNode; ACaption : String; AObjectType : TEditObjectType) : TTreeNode;
    Procedure SetCaption;
    Procedure DoSelectNode(Sender : TObject);
    Procedure DoPropertyModified(Sender : TObject);
    Procedure ClearEditor;
    procedure SetModified(const AValue: Boolean);
    procedure UpdateSelectedNode;
    Function GetObjectType(Node : TTreeNode): TEditObjectType;
    Function CreatePropertyGrid(P : TPersistent) : TTIPropertyGrid;
    Function FindNodeWithData(TV : TTreeView; P : Pointer) : TTreeNode;
    function GetCurrentObjectType: TEditObjectType;
    function GetCurrentField: TDDFieldDef;
    function GetCurrentIndex: TDDIndexDef;
    function GetCurrentTable: TDDTableDef;
    function GetCurrentSequence: TDDSequenceDef;
    function GetCurrentForeignKey : TDDForeignKeyDef;
    function GetCurrentDomain : TDDDomainDef;
    function GetObjectCollection(AObjectType: TEditObjectType; AOwner: TObject): TCollection;
    function GetObjectOwner(AObjectType: TEditObjectType): TObject;
    function AddObject(AObjectType: TEditObjectType; AOwner: TObject; const AObjectName: String): TObject;
    procedure DoPopup(Sender: TObject);
    procedure SelectObjectList(AObjectType: TEditObjectType; AOwner : TObject);
    Procedure SelectSingleObject(AObject : TPersistent);
    procedure GetObjectsList(AObjectType: TEditObjectType; AOwner: TObject; List: TStrings);
    procedure ShowSubLists(TV: TTreeView; ParentNode: TTreeNode; AObject: TObject);
    procedure ShowGroup(TV: TTreeView; ParentNode: TTreeNode; AGroupType: TEditObjectType; AOwner: TObject);
    procedure ShowObjectList(TV: TTreeView; ParentNode: TTreeNode; AObjectType: TEditObjectType; AOwner: TObject; AShowSubLists : Boolean);
    procedure SelectObject(AObject: TObject);
  Protected
    procedure CreateHandle; override;
  Public
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy; override;
    // Rebuild the tree from the data dictionary
    Procedure ShowDictionary;
    // Load the data dictionary from file and show it
    Procedure LoadFromFile(AFileName : String);
    // Save the data dictionary to file
    Procedure SaveToFile(AFileName : String);
    // Run the code generator for the current table
    Procedure CreateCode;
    // Innermost selected object of the given type, Nil if there is none
    function ObjectOfType(AType: TEditObjectType): TObject;
    // Check whether an object of the given type can be created in the current context
    function CanCreateObject(AObjectType: TEditObjectType): Boolean;
    // Create an object of the given type in the current context and select it
    function NewObject(AObjectName: String; AObjectType: TEditObjectType): TObject;
    // Ask a name and create an object of the given type in the current context
    function QueryNewObject(AObjectType: TEditObjectType): TObject;
    // Create a dictionary-level object and select it
    function NewGlobalObject(AObjectName: String; AObjectType: TEditObjectType): TObject;
    // Create a table-level object and select it
    function NewTableObject(AObjectName: String; TD: TDDTableDef;AObjectType: TEditObjectType): TObject;
    // Create a field in a table
    Procedure NewField(AFieldName : String; TD : TDDTableDef);
    // Create an index in a table
    Procedure NewIndex(AIndexName : String; TD : TDDTableDef);
    // Create a foreign key in a table
    Procedure NewForeignKey(AKeyName : String; TD : TDDTableDef);
    // Delete an object, its triggers when it is a table
    Procedure DeleteObject(AObject : TObject);
    // Delete a sequence
    Procedure DeleteSequence(SD : TDDSequenceDef);
    // Delete a domain
    Procedure DeleteDomain(DD : TDDDomainDef);
    // Delete a foreign key
    Procedure DeleteForeignKey(KD : TDDForeignKeyDef);
    // Delete a table
    Procedure DeleteTable(TD : TDDTableDef);
    // Delete a field
    Procedure DeleteField(FD : TDDFieldDef);
    // Delete an index
    Procedure DeleteIndex(ID : TDDIndexDef);
    // Delete the selected object
    Procedure DeleteCurrentObject;
    // The edited data dictionary
    Property DataDictionary : TFPDataDictionary Read FDD;
    // True when the dictionary has unsaved changes
    Property Modified : Boolean Read FModified Write SetModified;
    // Selected object, Nil when an object list is selected
    Property CurrentObject : TPersistent Read GetCurrentObject;
    // Type of the selected node
    Property ObjectType : TEditObjectType Read GetCurrentObjectType;
    // Table of the selected node
    Property CurrentTable : TDDTableDef Read GetCurrentTable;
    // Selected field
    Property CurrentField : TDDFieldDef Read GetCurrentField;
    // Selected index
    Property CurrentIndex : TDDIndexDef Read GetCurrentIndex;
    // Selected sequence
    Property CurrentSequence : TDDSequenceDef Read GetCurrentSequence;
    // Selected domain
    Property CurrentDomain : TDDDomainDef Read GetCurrentDomain;
    // Selected foreign key
    Property CurrentForeignKey : TDDForeignKeyDef Read GetCurrentForeignKey;
  end;

// Name of an object type, singular for objects and plural for object lists
Function EditObjectTypeName(AObjectType : TEditObjectType) : String;
// Caption of the menu item that creates an object of the given type
Function NewObjectTypeName(AObjectType : TEditObjectType) : String;
// Image index of the given object type in ImgDatamodule.AppImages
Function EditObjectTypeImage(AObjectType : TEditObjectType) : Integer;
// Name of the data dictionary object shown in the tree
Function ObjectDisplayName(AObject : TObject) : String;

implementation

uses DB, MemDS, fpcodegenerator, TypInfo, dmImages, lazdatadeskstr;

Type
  TEditObjectScope = (osNone,osDictionary,osTable,osProcedure,osColumns);
  TEditObjectTypeInfo = record
    // List type for an object type, object type for a list type
    Related : TEditObjectType;
    // Owner of the objects
    Scope : TEditObjectScope;
    ImageIndex : Integer;
  end;

Const
  ObjectTypeInfo : Array[TEditObjectType] of TEditObjectTypeInfo = (
    (Related: eotUnknown;          Scope: osNone;       ImageIndex: -1),                 // eotUnknown
    (Related: eotUnknown;          Scope: osNone;       ImageIndex: iiDataDict),         // eotDictionary
    (Related: eotTable;            Scope: osDictionary; ImageIndex: iiTables),           // eotTables
    (Related: eotTables;           Scope: osDictionary; ImageIndex: iiTable),            // eotTable
    (Related: eotField;            Scope: osTable;      ImageIndex: iiFields),           // eotFields
    (Related: eotFields;           Scope: osTable;      ImageIndex: iiField),            // eotField
    (Related: eotIndex;            Scope: osTable;      ImageIndex: iiIndexes),          // eotIndexes
    (Related: eotIndexes;          Scope: osTable;      ImageIndex: iiIndex),            // eotIndex
    (Related: eotSequence;         Scope: osDictionary; ImageIndex: iiSequences),        // eotSequences
    (Related: eotSequences;        Scope: osDictionary; ImageIndex: iiSequence),         // eotSequence
    (Related: eotForeignKey;       Scope: osTable;      ImageIndex: iiForeignKeys),      // eotForeignKeys
    (Related: eotForeignKeys;      Scope: osTable;      ImageIndex: iiForeignKey),       // eotForeignKey
    (Related: eotDomain;           Scope: osDictionary; ImageIndex: iiDomains),          // eotDomains
    (Related: eotDomains;          Scope: osDictionary; ImageIndex: iiDomain),           // eotDomain
    (Related: eotCheckConstraint;  Scope: osTable;      ImageIndex: iiCheckConstraints), // eotCheckConstraints
    (Related: eotCheckConstraints; Scope: osTable;      ImageIndex: iiCheckConstraint),  // eotCheckConstraint
    (Related: eotUniqueConstraint; Scope: osTable;      ImageIndex: iiUniqueConstraints),// eotUniqueConstraints
    (Related: eotUniqueConstraints;Scope: osTable;      ImageIndex: iiUniqueConstraint), // eotUniqueConstraint
    (Related: eotTrigger;          Scope: osTable;      ImageIndex: iiTriggers),         // eotTableTriggers
    (Related: eotSchema;           Scope: osDictionary; ImageIndex: iiSchemas),          // eotSchemas
    (Related: eotSchemas;          Scope: osDictionary; ImageIndex: iiSchema),           // eotSchema
    (Related: eotView;             Scope: osDictionary; ImageIndex: iiViews),            // eotViews
    (Related: eotViews;            Scope: osDictionary; ImageIndex: iiView),             // eotView
    (Related: eotColumn;           Scope: osColumns;    ImageIndex: iiFields),           // eotColumns
    (Related: eotColumns;          Scope: osColumns;    ImageIndex: iiField),            // eotColumn
    (Related: eotProcedure;        Scope: osDictionary; ImageIndex: iiProcedures),       // eotProcedures
    (Related: eotProcedures;       Scope: osDictionary; ImageIndex: iiProcedure),        // eotProcedure
    (Related: eotParam;            Scope: osProcedure;  ImageIndex: iiProcedureParams),  // eotParams
    (Related: eotParams;           Scope: osProcedure;  ImageIndex: iiProcedureParam),   // eotParam
    (Related: eotTrigger;          Scope: osDictionary; ImageIndex: iiTriggers),         // eotTriggers
    (Related: eotTriggers;         Scope: osDictionary; ImageIndex: iiTrigger),          // eotTrigger
    (Related: eotException;        Scope: osDictionary; ImageIndex: iiExceptions),       // eotExceptions
    (Related: eotExceptions;       Scope: osDictionary; ImageIndex: iiException),        // eotException
    (Related: eotRole;             Scope: osDictionary; ImageIndex: iiRoles),            // eotRoles
    (Related: eotRoles;            Scope: osDictionary; ImageIndex: iiRole),             // eotRole
    (Related: eotGrant;            Scope: osDictionary; ImageIndex: iiGrants),           // eotGrants
    (Related: eotGrants;           Scope: osDictionary; ImageIndex: iiGrant),            // eotGrant
    (Related: eotUserType;         Scope: osDictionary; ImageIndex: iiUserTypes),        // eotUserTypes
    (Related: eotUserTypes;        Scope: osDictionary; ImageIndex: iiUserType)          // eotUserType
  );

  // Object lists below the dictionary node, in creation order of the objects
  DictionaryGroups : Array[0..10] of TEditObjectType = (
    eotSchemas,eotDomains,eotUserTypes,eotSequences,eotExceptions,eotTables,
    eotViews,eotProcedures,eotTriggers,eotRoles,eotGrants);
  // Object lists below a table node
  TableGroups : Array[0..5] of TEditObjectType = (
    eotFields,eotIndexes,eotForeignKeys,eotCheckConstraints,eotUniqueConstraints,eotTableTriggers);


// Check whether the object list type is available in this build
Function GroupAvailable(AGroupType : TEditObjectType) : Boolean;

begin
  Result:=ObjectTypeInfo[AGroupType].Related in SingleObjectTypes;
end;


Function EditObjectTypeName(AObjectType : TEditObjectType) : String;

begin
  Case AObjectType of
    eotDictionary        : Result:=SNodeDataDictionary;
    eotTables            : Result:=SNodeTables;
    eotTable             : Result:=STable;
    eotFields            : Result:=SNodeFields;
    eotField             : Result:=SField;
    eotIndexes           : Result:=SNodeIndexes;
    eotIndex             : Result:=SIndex;
    eotSequences         : Result:=SNodeSequences;
    eotSequence          : Result:=SSequence;
    eotForeignKeys       : Result:=SNodeForeignkeys;
    eotForeignKey        : Result:=SForeignKey;
    eotDomains           : Result:=SNodeDomains;
    eotDomain            : Result:=SDomain;
    eotCheckConstraints  : Result:=SNodeCheckConstraints;
    eotCheckConstraint   : Result:=SCheckConstraint;
    eotUniqueConstraints : Result:=SNodeUniqueConstraints;
    eotUniqueConstraint  : Result:=SUniqueConstraint;
    eotTableTriggers,
    eotTriggers          : Result:=SNodeTriggers;
    eotTrigger           : Result:=STrigger;
    eotSchemas           : Result:=SNodeSchemas;
    eotSchema            : Result:=SSchema;
    eotViews             : Result:=SNodeViews;
    eotView              : Result:=SView;
    eotColumns           : Result:=SNodeColumns;
    eotColumn            : Result:=SColumn;
    eotProcedures        : Result:=SNodeProcedures;
    eotProcedure         : Result:=SProcedure;
    eotParams            : Result:=SNodeParams;
    eotParam             : Result:=SParam;
    eotExceptions        : Result:=SNodeExceptions;
    eotException         : Result:=SException;
    eotRoles             : Result:=SNodeRoles;
    eotRole              : Result:=SRole;
    eotGrants            : Result:=SNodeGrants;
    eotGrant             : Result:=SGrant;
    eotUserTypes         : Result:=SNodeUserTypes;
    eotUserType          : Result:=SUserType;
  else
    Raise EDataDict.CreateFmt(SErrUnknownType,[Ord(AObjectType)]);
  end;
end;


Function NewObjectTypeName(AObjectType : TEditObjectType) : String;

begin
  Case AObjectType of
    eotTable            : Result:=SNewTableDE;
    eotField            : Result:=SNewFieldDE;
    eotIndex            : Result:=SNewIndexDE;
    eotSequence         : Result:=SNewSequenceDE;
    eotForeignKey       : Result:=SNewForeignKeyDE;
    eotDomain           : Result:=SNewDomainDE;
    eotCheckConstraint  : Result:=SNewCheckConstraintDE;
    eotUniqueConstraint : Result:=SNewUniqueConstraintDE;
    eotSchema           : Result:=SNewSchemaDE;
    eotView             : Result:=SNewViewDE;
    eotColumn           : Result:=SNewColumnDE;
    eotProcedure        : Result:=SNewProcedureDE;
    eotParam            : Result:=SNewParamDE;
    eotTrigger          : Result:=SNewTriggerDE;
    eotException        : Result:=SNewExceptionDE;
    eotRole             : Result:=SNewRoleDE;
    eotGrant            : Result:=SNewGrantDE;
    eotUserType         : Result:=SNewUserTypeDE;
  else
    Raise EDataDict.CreateFmt(SErrUnknownType,[Ord(AObjectType)]);
  end;
end;


Function EditObjectTypeImage(AObjectType : TEditObjectType) : Integer;

begin
  Result:=ObjectTypeInfo[AObjectType].ImageIndex;
end;


Function ObjectDisplayName(AObject : TObject) : String;

begin
  if AObject is TFPDataDictionary then
    begin
    Result:=TFPDataDictionary(AObject).Name;
    if Result='' then
      Result:=SNodeDataDictionary;
    end
  else if AObject is TDDTableDef then
    Result:=TDDTableDef(AObject).TableName
  else if AObject is TDDFieldDef then
    Result:=TDDFieldDef(AObject).FieldName
  else if AObject is TDDIndexDef then
    Result:=TDDIndexDef(AObject).IndexName
  else if AObject is TDDForeignKeyDef then
    Result:=TDDForeignKeyDef(AObject).KeyName
  else if AObject is TDDSequenceDef then
    Result:=TDDSequenceDef(AObject).SequenceName
  else if AObject is TDDDomainDef then
    Result:=TDDDomainDef(AObject).DomainName
{$IFDEF DDFULLMODEL}
  else if AObject is TDDGrantDef then
    Result:=Format(SGrantCaption,[TDDGrantDef(AObject).ObjectName,TDDGrantDef(AObject).Grantee])
  else if AObject is TDDObjectDef then
    Result:=TDDObjectDef(AObject).ObjectName
{$ENDIF}
  else
    Result:='';
end;


// Name of the published property with the SQL text of an object, empty if it has none
Function SQLSourcePropertyName(AObject : TObject) : String;

begin
  Result:='';
{$IFDEF DDFULLMODEL}
  if AObject is TDDViewDef then
    Result:='Source'
  else if (AObject is TDDProcedureDef) or (AObject is TDDTriggerDef) then
    Result:='Body'
  else if AObject is TDDCheckConstraintDef then
    Result:='Expression';
{$ENDIF}
end;


// Create a memory dataset with the fields of a table
Function CreateDatasetFromTabledef(TD : TDDTableDef;AOwner : TComponent = Nil) : TDataset;

Var
  MDS : TMemDataset;
  I : Integer;
  FDD : TDDFieldDef;

begin
  MDS:=TMemDataset.Create(AOwner);
  try
    For I:=0 to TD.Fields.Count-1 do
      begin
      FDD:=TD.Fields[i];
      MDS.FieldDefs.Add(FDD.FieldName,FDD.FieldType);
      end;
    MDS.CreateTable;
    MDS.Open;
  except
    MDS.Free;
    Raise;
  end;
  Result:=MDS;
end;


{ TDataDictEditor }

function TDataDictEditor.NewNode(TV : TTreeView;ParentNode: TTreeNode; ACaption: String; AObjectType : TEditObjectType
  ): TTreeNode;

begin
  Result:=TV.Items.AddChild(ParentNode,ACaption);
  (Result as TDDTreeNode).ObjectType:=AObjectType;
  Result.ImageIndex:=EditObjectTypeImage(AObjectType);
  Result.SelectedIndex:=Result.ImageIndex;
end;


function TDataDictEditor.GetCurrentObjectType: TEditObjectType;

begin
  Result:=GetObjectType(FTV.Selected);
end;


function TDataDictEditor.ObjectOfType(AType : TEditObjectType) : TObject;

Var
  N : TTreeNode;

begin
  Result:=Nil;
  N:=FTV.Selected;
  While (N<>Nil) and (GetObjectType(N)<>AType) do
    N:=N.Parent;
  if (N<>Nil) then
    Result:=TObject(N.Data);
end;


function TDataDictEditor.GetCurrentObject: TPersistent;

Var
  N : TTreeNode;

begin
  Result:=Nil;
  N:=FTV.Selected;
  If Assigned(N) and (GetObjectType(N) in SingleObjectTypes) then
    Result:=TPersistent(N.Data);
end;


function TDataDictEditor.GetCurrentField: TDDFieldDef;

begin
  Result:=TDDFieldDef(ObjectOfType(eotField));
end;


function TDataDictEditor.GetCurrentIndex: TDDIndexDef;

begin
  Result:=TDDIndexDef(ObjectOfType(eotIndex));
end;


function TDataDictEditor.GetCurrentTable: TDDTableDef;

begin
  Result:=TDDTableDef(ObjectOfType(eotTable));
end;


function TDataDictEditor.GetCurrentSequence: TDDSequenceDef;

begin
  Result:=TDDSequenceDef(ObjectOfType(eotSequence));
end;


function TDataDictEditor.GetCurrentDomain: TDDDomainDef;

begin
  Result:=TDDDomainDef(ObjectOfType(eotDomain));
end;


function TDataDictEditor.GetCurrentForeignKey: TDDForeignKeyDef;

begin
  Result:=TDDForeignKeyDef(ObjectOfType(eotForeignKey));
end;


function TDataDictEditor.GetObjectOwner(AObjectType: TEditObjectType): TObject;

begin
  Result:=Nil;
  Case ObjectTypeInfo[AObjectType].Scope of
    osDictionary :
      if AObjectType=eotTrigger then
        begin
        Result:=CurrentTable;
        if Result=Nil then
          Result:=FDD;
        end
      else
        Result:=FDD;
    osTable :
      Result:=CurrentTable;
    osProcedure :
      Result:=ObjectOfType(eotProcedure);
    osColumns :
      begin
      Result:=ObjectOfType(eotView);
      if Result=Nil then
        Result:=ObjectOfType(eotUserType);
      end;
    osNone : ;
  end;
end;


function TDataDictEditor.CanCreateObject(AObjectType: TEditObjectType): Boolean;

begin
  Result:=(AObjectType in SingleObjectTypes) and (GetObjectOwner(AObjectType)<>Nil);
end;


function TDataDictEditor.GetObjectCollection(AObjectType: TEditObjectType; AOwner: TObject): TCollection;

begin
  Case AObjectType of
    eotTable      : Result:=FDD.Tables;
    eotSequence   : Result:=FDD.Sequences;
    eotDomain     : Result:=FDD.Domains;
    eotField      : Result:=(AOwner as TDDTableDef).Fields;
    eotIndex      : Result:=(AOwner as TDDTableDef).Indexes;
    eotForeignKey : Result:=(AOwner as TDDTableDef).ForeignKeys;
{$IFDEF DDFULLMODEL}
    eotCheckConstraint  : Result:=(AOwner as TDDTableDef).CheckConstraints;
    eotUniqueConstraint : Result:=(AOwner as TDDTableDef).UniqueConstraints;
    eotSchema     : Result:=FDD.Schemas;
    eotView       : Result:=FDD.Views;
    eotColumn     :
      if AOwner is TDDViewDef then
        Result:=TDDViewDef(AOwner).Fields
      else
        Result:=(AOwner as TDDUserTypeDef).Fields;
    eotProcedure  : Result:=FDD.Procedures;
    eotParam      : Result:=(AOwner as TDDProcedureDef).Params;
    eotTrigger    : Result:=FDD.Triggers;
    eotException  : Result:=FDD.Exceptions;
    eotRole       : Result:=FDD.Roles;
    eotGrant      : Result:=FDD.Grants;
    eotUserType   : Result:=FDD.UserTypes;
{$ENDIF}
  else
    Result:=Nil;
  end;
end;


function TDataDictEditor.AddObject(AObjectType: TEditObjectType; AOwner: TObject; const AObjectName: String): TObject;

begin
  Case AObjectType of
    eotTable      : Result:=FDD.Tables.AddTable(AObjectName);
    eotSequence   : Result:=FDD.Sequences.AddSequence(AObjectName);
    eotDomain     : Result:=FDD.Domains.AddDomain(AObjectName);
    eotField      : Result:=(AOwner as TDDTableDef).Fields.AddField(AObjectName);
    eotIndex      : Result:=(AOwner as TDDTableDef).Indexes.AddIndex(AObjectName);
    eotForeignKey : Result:=(AOwner as TDDTableDef).ForeignKeys.AddForeignKeyDef(AObjectName);
{$IFDEF DDFULLMODEL}
    eotCheckConstraint  : Result:=(AOwner as TDDTableDef).CheckConstraints.AddCheckConstraint(AObjectName);
    eotUniqueConstraint : Result:=(AOwner as TDDTableDef).UniqueConstraints.AddUniqueConstraint(AObjectName);
    eotSchema     : Result:=FDD.Schemas.AddSchema(AObjectName);
    eotView       : Result:=FDD.Views.AddView(AObjectName);
    eotColumn     : Result:=TDDFieldDefs(GetObjectCollection(eotColumn,AOwner)).AddField(AObjectName);
    eotProcedure  : Result:=FDD.Procedures.AddProcedure(AObjectName);
    eotParam      : Result:=(AOwner as TDDProcedureDef).Params.AddParam(AObjectName);
    eotTrigger    :
      if AOwner is TDDTableDef then
        Result:=FDD.Triggers.AddTrigger(AObjectName,TDDTableDef(AOwner).TableName)
      else
        Result:=FDD.Triggers.AddTrigger(AObjectName);
    eotException  : Result:=FDD.Exceptions.AddException(AObjectName);
    eotRole       : Result:=FDD.Roles.AddRole(AObjectName);
    eotGrant      : Result:=FDD.Grants.AddGrant(otTable,AObjectName,'');
    eotUserType   : Result:=FDD.UserTypes.AddUserType(AObjectName);
{$ENDIF}
  else
    Raise EDataDict.CreateFmt(SErrUnknownType,[Ord(AObjectType)]);
  end;
end;


procedure TDataDictEditor.DoPopup(Sender: TObject);

Var
  B : Boolean;
  EOT, lNewType : TEditObjectType;
  I : Integer;

begin
  For I:=0 to FMINew.Count-1 do
    With FMINew.Items[I] do
      Enabled:=CanCreateObject(TEditObjectType(Tag));
  EOT:=ObjectType;
  if EOT in SingleObjectTypes then
    lNewType:=EOT
  else
    lNewType:=ObjectTypeInfo[EOT].Related;
  FMINewContext.Visible:=(lNewType in SingleObjectTypes) and CanCreateObject(lNewType);
  if FMINewContext.Visible then
    begin
    FMINewContext.Tag:=Ord(lNewType);
    FMINewContext.Caption:=NewObjectTypeName(lNewType);
    FMINewContext.ImageIndex:=EditObjectTypeImage(lNewType);
    end;
  B:=EOT in SingleObjectTypes;
  FMIDeleteObject.Enabled:=B;
  If B then
    FMIDeleteObject.Caption:=Format(SDeleteObject,[EditObjectTypeName(EOT)])
  else
    FMIDeleteObject.Caption:=Format(SDeleteObject,[SObject]);
end;


Function TDataDictEditor.AddNewItemPopup(aParent : TMenuItem; aObjectType : TEditObjectType) : TMenuItem;

begin
  Result:=TMenuItem.Create(Self);
  Result.Name:='NewItem'+GetEnumName(TypeInfo(TEditObjectType),Ord(aObjectType));
  Result.Tag:=Ord(aObjectType);
  Result.Caption:=NewObjectTypeName(aObjectType);
  Result.OnClick:=@DoNewObject;
  Result.ImageIndex:=EditObjectTypeImage(aObjectType);
  aParent.Add(Result);
end;


constructor TDataDictEditor.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FDD:=TFPDataDictionary.Create;
  CreateGUI;
end;


function TDataDictEditor.CreateTreeView(aParent : TWinControl) : TTreeView;

begin
  Result:=TTreeView.Create(Self);
  Result.OnCreateNodeClass:=@DoCreateNodeClass;
  Result.Parent:=aParent;
  Result.Align:=alClient;
  Result.ShowLines:=True;
  Result.HideSelection:=false;
  Result.Images:=ImgDatamodule.AppImages;
end;


procedure TDataDictEditor.DoCreateNodeClass(Sender: TCustomTreeView; var NodeClass: TTreeNodeClass);

begin
  NodeClass:=TDDTreeNode;
end;


Procedure TDataDictEditor.CreateGUI;

Var
  lType : TEditObjectType;

begin
  FEdit:=TPanel.Create(Self);
  FEdit.Parent:=Self;
  FEdit.Name:='FEdit';
  FEdit.Align:=alRight;
  FEdit.Caption:='';
  FEdit.Width:=320;
  FSplit:=TSplitter.Create(Self);
  FSplit.Parent:=Self;
  FSplit.Align:=alRight;
  FTV:=CreateTreeView(Self);
  FTV.Name:='FTV';
  FTV.OnSelectionChanged:=@DoSelectNode;
  FMenu:=TPopupMenu.Create(Self);
  FMenu.Name:='FMenu';
  FMenu.OnPopup:=@DoPopup;
  FMenu.Images:=ImgDatamodule.AppImages;
  FMINewContext:=TMenuItem.Create(Self);
  FMINewContext.OnClick:=@DoNewObject;
  FMenu.Items.Add(FMINewContext);
  FMINew:=TMenuItem.Create(Self);
  FMINew.Caption:=SNewObjectMenu;
  FMenu.Items.Add(FMINew);
  For lType in TEditObjectType do
    if lType in SingleObjectTypes then
      AddNewItemPopup(FMINew,lType);
  FMenu.Items.Add(NewLine);
  FMIDeleteObject:=TMenuItem.Create(Self);
  FMIDeleteObject.Caption:=Format(SDeleteObject,[SObject]);
  FMIDeleteObject.OnClick:=@DoDeleteObject;
  FMIDeleteObject.ImageIndex:=iiDelete;
  FMenu.Items.Add(FMIDeleteObject);
  FTV.PopupMenu:=FMenu;
end;


procedure TDataDictEditor.CreateHandle;

begin
  inherited;
  ShowDictionary;
end;


destructor TDataDictEditor.Destroy;

begin
  FreeAndNil(FTV);
  FreeAndNil(FDD);
  inherited Destroy;
end;


procedure TDataDictEditor.ShowDictionary;

var
  lType : TEditObjectType;

begin
  FTV.Items.BeginUpdate;
  try
    FTV.Items.Clear;
    FDDNode:=NewNode(FTV,Nil,ObjectDisplayName(FDD),eotDictionary);
    FDDNode.Data:=FDD;
    For lType in DictionaryGroups do
      if GroupAvailable(lType) then
        ShowGroup(FTV,FDDNode,lType,FDD);
    FDDNode.Expand(False);
    SetCaption;
    FTV.Selected:=FDDNode;
  finally
    FTV.Items.EndUpdate;
  end;
end;


procedure TDataDictEditor.ShowGroup(TV: TTreeView; ParentNode: TTreeNode; AGroupType: TEditObjectType; AOwner: TObject);

var
  N : TTreeNode;

begin
  N:=NewNode(TV,ParentNode,EditObjectTypeName(AGroupType),AGroupType);
  ShowObjectList(TV,N,ObjectTypeInfo[AGroupType].Related,AOwner,True);
end;


procedure TDataDictEditor.SelectObject(AObject: TObject);

var
  I : Integer;
  N : TTreeNode;

begin
  For I:=0 to FTV.Items.Count-1 do
    begin
    N:=FTV.Items[I];
    if (N.Data=Pointer(AObject)) and (GetObjectType(N) in SingleObjectTypes+[eotDictionary]) then
      begin
      FTV.Selected:=N;
      Exit;
      end;
    end;
end;


Function TDataDictEditor.NewObject(AObjectName: String; AObjectType : TEditObjectType) : TObject;

var
  lOwner : TObject;

begin
  lOwner:=GetObjectOwner(AObjectType);
  if lOwner=Nil then
    Raise EDataDict.CreateFmt(SErrUnknownType,[Ord(AObjectType)]);
  Result:=AddObject(AObjectType,lOwner,AObjectName);
  ShowDictionary;
  SelectObject(Result);
  Modified:=True;
end;


function TDataDictEditor.QueryNewObject(AObjectType: TEditObjectType): TObject;

Var
  S,N,lPrompt : String;

begin
  Result:=Nil;
  S:=EditObjectTypeName(AObjectType);
  N:='';
  if AObjectType=eotGrant then
    lPrompt:=SNameForGrant
  else
    lPrompt:=Format(SNameFor,[S]);
  if InputQuery(Format(SNewObject,[S]),lPrompt,N) and (N<>'') then
    Result:=NewObject(N,AObjectType);
end;


Function TDataDictEditor.NewGlobalObject(AObjectName: String; AObjectType : TEditObjectType) : TObject;

begin
  Result:=AddObject(AObjectType,FDD,AObjectName);
  ShowDictionary;
  SelectObject(Result);
  Modified:=True;
end;


Function TDataDictEditor.NewTableObject(AObjectName: String; TD: TDDTableDef; AObjectType : TEditObjectType) : TObject;

begin
  Result:=AddObject(AObjectType,TD,AObjectName);
  ShowDictionary;
  SelectObject(Result);
  Modified:=True;
end;


procedure TDataDictEditor.NewField(AFieldName: String; TD: TDDTableDef);

begin
  NewTableObject(AFieldName,TD,eotField);
end;


procedure TDataDictEditor.NewIndex(AIndexName: String; TD: TDDTableDef);

begin
  NewTableObject(AIndexName,TD,eotIndex);
end;


procedure TDataDictEditor.NewForeignKey(AKeyName: String; TD: TDDTableDef);

begin
  NewTableObject(AKeyName,TD,eotForeignKey);
end;


procedure TDataDictEditor.SetCaption;

Var
  S : String;

begin
  If (FDD.Name<>'') then
    S:=FDD.Name
  else
    S:=ChangeFileExt(ExtractFileName(FDD.FileName),'');
  If (S='') then
    S:=SNewDictionary;
  if FModified then
    S:=S+' *';
  Caption:=S;
end;


procedure TDataDictEditor.DoSelectNode(Sender: TObject);

Var
  N : TTreeNode;
  lType : TEditObjectType;

begin
  N:=FTV.Selected;
  If N=Nil then
    exit;
  lType:=GetObjectType(N);
  if lType=eotDictionary then
    SelectSingleObject(FDD)
  else if lType in SingleObjectTypes then
    SelectSingleObject(TPersistent(N.Data))
  else if (lType<>eotUnknown) and Assigned(N.Parent) then
    SelectObjectList(ObjectTypeInfo[lType].Related,TObject(N.Parent.Data))
  else
    ClearEditor;
end;


procedure TDataDictEditor.DoPropertyModified(Sender: TObject);

{$IFDEF DDFULLMODEL}
var
  lObject : TObject;
{$ENDIF}

begin
  Modified:=True;
{$IFDEF DDFULLMODEL}
  lObject:=CurrentObject;
  if lObject is TDDTriggerDef then
    begin
    ShowDictionary;
    SelectObject(lObject);
    exit;
    end;
{$ENDIF}
  UpdateSelectedNode;
  if Assigned(FSource) then
    FSource.Refresh;
end;


procedure TDataDictEditor.DoSourceModified(Sender: TObject);

begin
  Modified:=True;
  if Assigned(FGrid) then
    FGrid.RefreshPropertyValues;
end;


procedure TDataDictEditor.UpdateSelectedNode;

Var
  N : TTreeNode;

begin
  N:=FTV.Selected;
  If (N=Nil) or (N.Data=Nil) then
    Exit;
  if GetObjectType(N) in SingleObjectTypes+[eotDictionary] then
    N.Text:=ObjectDisplayName(TObject(N.Data));
end;


procedure TDataDictEditor.SelectObjectList(AObjectType : TEditObjectType; AOwner : TObject);

Var
  TV : TTreeView;

begin
  ClearEditor;
  TV:=CreateTreeView(FEdit);
  ShowObjectList(TV,Nil,AObjectType,AOwner,False);
  TV.OnDblClick:=@DoDoubleClick;
  FAllowDoubleClick:=AObjectType;
end;


procedure TDataDictEditor.DoDoubleClick(Sender : TObject);

Var
  TV : TTreeView;
  N: TTreeNode;

begin
  TV:=Sender As TTreeView;
  N:=TV.Selected;
  If (N<>Nil) and (GetObjectType(N)=FAllowDoubleClick) and (N.Data<>Nil) then
    SelectObject(TObject(N.Data));
end;


procedure TDataDictEditor.DoNewObject(Sender: TObject);

begin
  QueryNewObject(TEditObjectType((Sender as TMenuItem).Tag));
end;


procedure TDataDictEditor.DoDeleteObject(Sender: TObject);

begin
  DeleteCurrentObject;
end;


procedure TDataDictEditor.SetModified(const AValue: Boolean);

begin
  FModified:=AValue;
  SetCaption;
end;


Function TDataDictEditor.FindNodeWithData(TV : TTreeView; P : Pointer) : TTreeNode;

Var
  I : Integer;

begin
  I:=0;
  Result:=Nil;
  While (Result=Nil) and (I<TV.Items.Count) do
    begin
    if (TV.Items[i].Data=P) then
      Result:=TV.Items[i];
    Inc(i);
    end;
end;


procedure TDataDictEditor.ClearEditor;

begin
  FGrid:=Nil;
  FSource:=Nil;
  With FEdit do
    While (ControlCount>0) do
      Controls[ControlCount-1].Free;
end;


procedure TDataDictEditor.SelectSingleObject(AObject: TPersistent);

var
  lProp : String;
  lSplit : TSplitter;

begin
  ClearEditor;
  lProp:=SQLSourcePropertyName(AObject);
  if lProp<>'' then
    begin
    FSource:=TSQLSourceEdit.Create(Self);
    FSource.Parent:=FEdit;
    FSource.Align:=alBottom;
    FSource.Height:=FEdit.ClientHeight div 2;
    FSource.Bind(AObject,lProp,SSQLSource);
    FSource.OnModified:=@DoSourceModified;
    lSplit:=TSplitter.Create(Self);
    lSplit.Parent:=FEdit;
    lSplit.Align:=alBottom;
    lSplit.Top:=FSource.Top-lSplit.Height;
    end;
  FGrid:=CreatePropertyGrid(AObject);
end;


Function TDataDictEditor.CreatePropertyGrid(P : TPersistent) : TTIPropertyGrid;

begin
  Result:=TTIPropertyGrid.Create(Self);
  With Result do
    begin
    Parent:=FEdit;
    Align:=alClient;
    TIObject:=P;
    OnModified:=@DoPropertyModified;
    end;
end;


function TDataDictEditor.GetObjectType(Node: TTreeNode): TEditObjectType;

begin
  if Node is TDDTreeNode then
    Result:=TDDTreeNode(Node).ObjectType
  else
    Result:=eotUnknown;
end;


procedure TDataDictEditor.GetObjectsList(AObjectType : TEditObjectType; AOwner : TObject; List : TStrings);

Var
  I : Integer;
  lColl : TCollection;
  lItem : TObject;
{$IFDEF DDFULLMODEL}
  lTriggers : TFPDDTriggerList;
{$ENDIF}

begin
  if List is TStringList then
    TStringList(List).Duplicates:=dupAccept;
{$IFDEF DDFULLMODEL}
  if (AObjectType=eotTrigger) and (AOwner is TDDTableDef) then
    begin
    lTriggers:=TDDTableDef(AOwner).Triggers;
    For I:=0 to lTriggers.Count-1 do
      begin
      lItem:=lTriggers[I];
      List.AddObject(ObjectDisplayName(lItem),lItem);
      end;
    end
  else
{$ENDIF}
    begin
    lColl:=GetObjectCollection(AObjectType,AOwner);
    if Assigned(lColl) then
      For I:=0 to lColl.Count-1 do
        begin
        lItem:=lColl.Items[I];
        List.AddObject(ObjectDisplayName(lItem),lItem);
        end;
    end;
  If List is TStringList then
    TStringList(List).Sorted:=True;
end;


procedure TDataDictEditor.ShowObjectList(TV: TTreeView; ParentNode: TTreeNode; AObjectType: TEditObjectType; AOwner: TObject; AShowSubLists : Boolean);

Var
  TN : TTreeNode;
  TL : TStringList;
  I : Integer;

begin
  TL:=TStringList.Create;
  Try
    GetObjectsList(AObjectType,AOwner,TL);
    For I:=0 to TL.Count-1 do
      begin
      TN:=NewNode(TV,ParentNode,TL[i],AObjectType);
      TN.Data:=TL.Objects[i];
      If AShowSubLists then
        ShowSubLists(TV,TN,TL.Objects[i]);
      end;
    If Assigned(ParentNode) then
      ParentNode.Expand(False);
  Finally
    FreeAndNil(TL);
  end;
end;


procedure TDataDictEditor.ShowSubLists(TV: TTreeView; ParentNode: TTreeNode; AObject : TObject);

Var
  lType : TEditObjectType;

begin
  If AObject is TDDTableDef then
    begin
    For lType in TableGroups do
      if GroupAvailable(lType) then
        ShowGroup(TV,ParentNode,lType,AObject);
    end
{$IFDEF DDFULLMODEL}
  else if AObject is TDDProcedureDef then
    ShowGroup(TV,ParentNode,eotParams,AObject)
  else if (AObject is TDDViewDef) or (AObject is TDDUserTypeDef) then
    ShowGroup(TV,ParentNode,eotColumns,AObject)
{$ENDIF}
  ;
end;


procedure TDataDictEditor.LoadFromFile(AFileName: String);

begin
  FDD.LoadFromFile(UTF8ToSys(AFileName));
  ShowDictionary;
  SetCaption;
end;


procedure TDataDictEditor.SaveToFile(AFileName: String);

begin
  With FDD do
    begin
    If (Name='') then
      Name:=ChangeFileExt(ExtractFileName(AFileName),'');
    SaveToFile(AFileName);
    end;
  Modified:=False;
end;


procedure TDataDictEditor.DeleteObject(AObject: TObject);

var
  N : TTreeNode;
  lOwner : TObject;
{$IFDEF DDFULLMODEL}
  I : Integer;
{$ENDIF}

begin
  lOwner:=Nil;
  N:=FindNodeWithData(FTV,AObject);
  if Assigned(N) and Assigned(N.Parent) and Assigned(N.Parent.Parent) then
    lOwner:=TObject(N.Parent.Parent.Data);
  ClearEditor;
{$IFDEF DDFULLMODEL}
  if AObject is TDDTableDef then
    For I:=FDD.Triggers.Count-1 downto 0 do
      if SameText(FDD.Triggers[I].TableName,TDDTableDef(AObject).TableName) then
        FDD.Triggers[I].Free;
{$ENDIF}
  AObject.Free;
  ShowDictionary;
  if Assigned(lOwner) then
    SelectObject(lOwner);
  Modified:=True;
end;


procedure TDataDictEditor.DeleteTable(TD: TDDTableDef);

begin
  DeleteObject(TD);
end;


procedure TDataDictEditor.DeleteField(FD: TDDFieldDef);

begin
  DeleteObject(FD);
end;


procedure TDataDictEditor.DeleteIndex(ID: TDDIndexDef);

begin
  DeleteObject(ID);
end;


procedure TDataDictEditor.DeleteSequence(SD: TDDSequenceDef);

begin
  DeleteObject(SD);
end;


procedure TDataDictEditor.DeleteDomain(DD: TDDDomainDef);

begin
  DeleteObject(DD);
end;


procedure TDataDictEditor.DeleteForeignKey(KD: TDDForeignKeyDef);

begin
  DeleteObject(KD);
end;


procedure TDataDictEditor.DeleteCurrentObject;

begin
  If Assigned(CurrentObject) then
    DeleteObject(CurrentObject);
end;


procedure TDataDictEditor.CreateCode;

Var
  TD : TDDTableDef;
  DS : TDataset;

begin
  TD:=CurrentTable;
  If Not assigned(TD) then
    exit;
  DS:=CreateDatasetFromTabledef(TD,Self);
  try
    With TFPCodeGenerator.Create(DS) do
      try
        DataSet:=DS;
        TableNameHint:=TD.TableName;
        Execute;
      Finally
        Free;
      end;
  finally
    DS.Free;
  end;
end;


end.
