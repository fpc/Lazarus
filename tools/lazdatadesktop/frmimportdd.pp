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
unit frmimportdd;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,
  Forms, Controls, Dialogs, CheckLst, ActnList, StdCtrls, ExtCtrls,
  fpdatadict, lazdatadeskstr;

{$IF DECLARED(TDDObjectDef)}
{$DEFINE DDFULLMODEL}
{$ENDIF}

type

  { TDDImportSelection }

  TDDImportSelection = Class(TObject)
  Private
    FTables : TStrings;
    FUpdateExisting : Boolean;
{$IFDEF DDFULLMODEL}
    FOptions : TDDImportOptions;
{$ENDIF}
  Public
    Constructor Create;
    Destructor Destroy; override;
    // Import the selection from aEngine into aDict, returns True if anything was imported
    Function Execute(aEngine : TFPDDEngine; aDict : TFPDataDictionary) : Boolean;
    // Names of the tables to import
    Property Tables : TStrings Read FTables;
    // Update objects that already exist in the dictionary
    Property UpdateExisting : Boolean Read FUpdateExisting Write FUpdateExisting;
{$IFDEF DDFULLMODEL}
    // Kinds of objects to import
    Property Options : TDDImportOptions Read FOptions Write FOptions;
{$ENDIF}
  end;

  { TImportDDform }

  TImportDDform = class(TForm)
    ASelectNone: TAction;
    ASelectAll: TAction;
    ActionList1: TActionList;
    BOK: TButton;
    BCancel: TButton;
    BSelectNone: TButton;
    BSelectAll: TButton;
    CBUpdateExisting: TCheckBox;
    CGObjects: TCheckGroup;
    LBItems: TCheckListBox;
    Panel1: TPanel;
    procedure CGObjectsItemClick(Sender: TObject; Index: integer);
    procedure DoSelection(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure HaveItems(Sender: TObject);
  private
    procedure SelectItems(DoSelect : Boolean);
    procedure CheckTablesEnabled;
{$IFDEF DDFULLMODEL}
    procedure ShowOptions(aEngine : TFPDDEngine; aOptions : TDDImportOptions);
    function GetOptions : TDDImportOptions;
{$ENDIF}
  public
  end;

var
  ImportDDform: TImportDDform;

// Show the import dialog for aEngine and fill aSelection, returns False when cancelled
Function GetImportSelection(aEngine : TFPDDEngine; aSelection : TDDImportSelection) : Boolean;

implementation

{$R *.lfm}

{$IFDEF DDFULLMODEL}
Const
  ImportOptionCapability : Array[TDDImportOption] of TFPDDEngineCapability = (
    ecImport, ecImport, ecTableIndexes, ecForeignKeys, ecChecks, ecUniques,
    ecSequences, ecDomains, ecViews, ecTriggers, ecProcedures,
    ecExceptions, ecRoles, ecGrants, ecComments, ecSchemas, ecUserTypes,
    ecImport);

Var
  LastImportOptions : TDDImportOptions = DefaultImportOptions;

// Caption of an import option
Function ImportOptionName(aOption : TDDImportOption) : String;

begin
  Case aOption of
    ioTables        : Result:=SNodeTables;
    ioFields        : Result:=SNodeFields;
    ioIndexes       : Result:=SNodeIndexes;
    ioForeignKeys   : Result:=SNodeForeignkeys;
    ioChecks        : Result:=SNodeCheckConstraints;
    ioUniques       : Result:=SNodeUniqueConstraints;
    ioSequences     : Result:=SNodeSequences;
    ioDomains       : Result:=SNodeDomains;
    ioViews         : Result:=SNodeViews;
    ioTriggers      : Result:=SNodeTriggers;
    ioProcedures    : Result:=SNodeProcedures;
    ioExceptions    : Result:=SNodeExceptions;
    ioRoles         : Result:=SNodeRoles;
    ioGrants        : Result:=SNodeGrants;
    ioComments      : Result:=sld_Importcomments;
    ioSchemas       : Result:=SNodeSchemas;
    ioUserTypes     : Result:=SNodeUserTypes;
    ioSystemObjects : Result:=sld_Importsystemobjects;
  end;
end;
{$ENDIF}


Function GetImportSelection(aEngine : TFPDDEngine; aSelection : TDDImportSelection) : Boolean;

Var
  I : Integer;

begin
  With TImportDDForm.Create(Application) do
    try
      aEngine.GetTableList(LBItems.Items);
{$IFDEF DDFULLMODEL}
      ShowOptions(aEngine,aSelection.Options);
{$ENDIF}
      Result:=(ShowModal=mrOK);
      if Result then
        begin
        aSelection.Tables.Clear;
        For I:=0 to LBItems.Items.Count-1 do
          If LBItems.Checked[i] then
            aSelection.Tables.Add(LBItems.Items[i]);
        aSelection.UpdateExisting:=CBUpdateExisting.Checked;
{$IFDEF DDFULLMODEL}
        aSelection.Options:=GetOptions;
        LastImportOptions:=aSelection.Options;
        if not (ioTables in aSelection.Options) then
          aSelection.Tables.Clear;
{$ENDIF}
        end;
    finally
      Free;
    end;
end;


{ TDDImportSelection }

constructor TDDImportSelection.Create;

begin
  FTables:=TStringList.Create;
  TStringList(FTables).Sorted:=True;
  FUpdateExisting:=True;
{$IFDEF DDFULLMODEL}
  FOptions:=LastImportOptions;
{$ENDIF}
end;


destructor TDDImportSelection.Destroy;

begin
  FreeAndNil(FTables);
  inherited Destroy;
end;


function TDDImportSelection.Execute(aEngine: TFPDDEngine; aDict: TFPDataDictionary): Boolean;

begin
{$IFDEF DDFULLMODEL}
  aEngine.ImportOptions:=Options;
  Result:=False;
  if (ioTables in Options) and (Tables.Count>0) then
    Result:=aEngine.ImportTables(aDict.Tables,Tables,UpdateExisting)>0;
  if (Options-[ioTables,ioFields,ioIndexes,ioForeignKeys,ioChecks,ioUniques,ioComments,ioSystemObjects])<>[] then
    begin
    aEngine.ImportDatadict(aDict,Options-[ioTables],UpdateExisting);
    Result:=True;
    end;
  if Result and (aDict.SourceDialect='') then
    aDict.SourceDialect:=aEngine.SQLDialect;
{$ELSE}
  Result:=aEngine.ImportTables(aDict.Tables,Tables,UpdateExisting)>0;
{$ENDIF}
end;


{ TImportDDform }

procedure TImportDDform.HaveItems(Sender: TObject);

begin
  (Sender as TAction).Enabled:=LBItems.Enabled and (LBItems.Items.Count>0);
end;


procedure TImportDDform.DoSelection(Sender: TObject);

begin
  SelectItems(Sender=ASelectAll);
end;


procedure TImportDDform.CGObjectsItemClick(Sender: TObject; Index: integer);

begin
  CheckTablesEnabled;
end;


procedure TImportDDform.FormCreate(Sender: TObject);

begin
  Caption:= sld_Importupdatedatadictionary;
  BSelectAll.Caption:= sld_Selectall;
  BSelectNone.Caption:= sld_Selectnone;
  BOK.Caption:= sld_Ok;
  BCancel.Caption:= sld_Cancel;
  CGObjects.Caption:= sld_Importobjects;
{$IFDEF DDFULLMODEL}
  CBUpdateExisting.Caption:= sld_Updateexistingobjects;
{$ELSE}
  CBUpdateExisting.Caption:= sld_Updateexistingtables;
  CGObjects.Visible:=False;
{$ENDIF}
end;


procedure TImportDDform.FormShow(Sender: TObject);

begin
  SelectItems(True);
  CheckTablesEnabled;
end;


procedure TImportDDform.SelectItems(DoSelect : Boolean);

Var
  I : Integer;

begin
  For I:=0 to LBItems.Items.Count-1 do
    LBItems.Checked[i]:=DoSelect;
end;


procedure TImportDDform.CheckTablesEnabled;

begin
{$IFDEF DDFULLMODEL}
  LBItems.Enabled:=ioTables in GetOptions;
{$ENDIF}
end;


{$IFDEF DDFULLMODEL}
procedure TImportDDform.ShowOptions(aEngine: TFPDDEngine; aOptions: TDDImportOptions);

Var
  lOption : TDDImportOption;
  lCaps : TFPDDEngineCapabilities;
  lIdx : Integer;

begin
  lCaps:=aEngine.EngineCapabilities;
  CGObjects.Items.Clear;
  For lOption:=Low(TDDImportOption) to High(TDDImportOption) do
    if ImportOptionCapability[lOption] in lCaps then
      begin
      lIdx:=CGObjects.Items.AddObject(ImportOptionName(lOption),TObject(PtrInt(Ord(lOption))));
      CGObjects.Checked[lIdx]:=lOption in aOptions;
      end;
end;


function TImportDDform.GetOptions: TDDImportOptions;

Var
  I : Integer;

begin
  Result:=[];
  For I:=0 to CGObjects.Items.Count-1 do
    if CGObjects.Checked[I] then
      Include(Result,TDDImportOption(PtrInt(CGObjects.Items.Objects[I])));
end;
{$ENDIF}

end.

