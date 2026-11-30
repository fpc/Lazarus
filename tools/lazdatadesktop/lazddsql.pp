{
  CREATE and DROP statements for single data dictionary objects.

  See the file COPYING.GPL.txt, included in this distribution,
  for details about the license.
}
unit LazDDSQL;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpdatadict;

{$IF DECLARED(TDDObjectDef)}
{$DEFINE DDFULLMODEL}
{$ENDIF}

// CREATE statement for a data dictionary object, empty if there is none for its kind
Function ObjectCreateSQL(aEngine : TFPDDSQLEngine; aObject : TObject) : String;
// DROP statement for a data dictionary object, empty if there is none for its kind
Function ObjectDropSQL(aEngine : TFPDDSQLEngine; aObject : TObject) : String;

implementation

{$IFDEF DDFULLMODEL}
// Table a table level collection item belongs to, Nil if none
Function ItemTableDef(aItem : TCollectionItem) : TDDTableDef;

begin
  Result:=Nil;
  if Assigned(aItem) and (aItem.Collection is TDDTableCollection) then
    Result:=TDDTableCollection(aItem.Collection).TableDef;
end;
{$ENDIF}


Function ObjectCreateSQL(aEngine : TFPDDSQLEngine; aObject : TObject) : String;

begin
  Result:='';
  if aObject is TDDTableDef then
    begin
    aEngine.TableDef:=TDDTableDef(aObject);
    Result:=aEngine.CreateTableSQL;
    end
  else if aObject is TDDIndexDef then
    Result:=aEngine.CreateIndexSQL(TDDIndexDef(aObject))
  else if aObject is TDDForeignKeyDef then
    Result:=aEngine.CreateForeignKeySQL(TDDForeignKeyDef(aObject))
  else if aObject is TDDSequenceDef then
    Result:=aEngine.CreateSequenceSQL(TDDSequenceDef(aObject))
  else if aObject is TDDDomainDef then
    Result:=aEngine.CreateDomainSQL(TDDDomainDef(aObject))
{$IFDEF DDFULLMODEL}
  else if aObject is TDDFieldDef then
    begin
    if Assigned(ItemTableDef(TDDFieldDef(aObject))) then
      Result:=aEngine.AddFieldSQL(TDDFieldDef(aObject));
    end
  else if aObject is TDDCheckConstraintDef then
    Result:=aEngine.CreateCheckConstraintSQL(TDDCheckConstraintDef(aObject))
  else if aObject is TDDUniqueConstraintDef then
    Result:=aEngine.CreateUniqueConstraintSQL(TDDUniqueConstraintDef(aObject))
  else if aObject is TDDViewDef then
    Result:=aEngine.CreateViewSQL(TDDViewDef(aObject))
  else if aObject is TDDTriggerDef then
    Result:=aEngine.CreateTriggerSQL(TDDTriggerDef(aObject))
  else if aObject is TDDProcedureDef then
    Result:=aEngine.CreateProcedureSQL(TDDProcedureDef(aObject))
  else if aObject is TDDExceptionDef then
    Result:=aEngine.CreateExceptionSQL(TDDExceptionDef(aObject))
  else if aObject is TDDSchemaDef then
    Result:=aEngine.CreateSchemaSQL(TDDSchemaDef(aObject))
  else if aObject is TDDRoleDef then
    Result:=aEngine.CreateRoleSQL(TDDRoleDef(aObject))
  else if aObject is TDDGrantDef then
    Result:=aEngine.CreateGrantSQL(TDDGrantDef(aObject))
  else if aObject is TDDUserTypeDef then
    Result:=aEngine.CreateUserTypeSQL(TDDUserTypeDef(aObject))
{$ENDIF}
  ;
end;


Function ObjectDropSQL(aEngine : TFPDDSQLEngine; aObject : TObject) : String;

{$IFDEF DDFULLMODEL}
var
  lTable : TDDTableDef;
{$ENDIF}

begin
  Result:='';
{$IFDEF DDFULLMODEL}
  if aObject is TDDTableDef then
    Result:=aEngine.DropTableSQL(TDDTableDef(aObject))
  else if aObject is TDDIndexDef then
    Result:=aEngine.DropIndexSQL(TDDIndexDef(aObject))
  else if aObject is TDDForeignKeyDef then
    Result:=aEngine.DropForeignKeySQL(TDDForeignKeyDef(aObject))
  else if aObject is TDDSequenceDef then
    Result:=aEngine.DropSequenceSQL(TDDSequenceDef(aObject))
  else if aObject is TDDDomainDef then
    Result:=aEngine.DropDomainSQL(TDDDomainDef(aObject))
  else if aObject is TDDFieldDef then
    begin
    if Assigned(ItemTableDef(TDDFieldDef(aObject))) then
      Result:=aEngine.DropFieldSQL(TDDFieldDef(aObject));
    end
  else if (aObject is TDDCheckConstraintDef) or (aObject is TDDUniqueConstraintDef) then
    begin
    lTable:=ItemTableDef(TCollectionItem(aObject));
    if Assigned(lTable) then
      Result:=aEngine.DropConstraintSQL(lTable.TableName,TDDObjectDef(aObject).ObjectName);
    end
  else if aObject is TDDViewDef then
    Result:=aEngine.DropViewSQL(TDDViewDef(aObject))
  else if aObject is TDDTriggerDef then
    Result:=aEngine.DropTriggerSQL(TDDTriggerDef(aObject))
  else if aObject is TDDProcedureDef then
    Result:=aEngine.DropProcedureSQL(TDDProcedureDef(aObject))
  else if aObject is TDDExceptionDef then
    Result:=aEngine.DropExceptionSQL(TDDExceptionDef(aObject))
  else if aObject is TDDSchemaDef then
    Result:=aEngine.DropSchemaSQL(TDDSchemaDef(aObject))
  else if aObject is TDDRoleDef then
    Result:=aEngine.DropRoleSQL(TDDRoleDef(aObject))
  else if aObject is TDDGrantDef then
    Result:=aEngine.RevokeGrantSQL(TDDGrantDef(aObject))
  else if aObject is TDDUserTypeDef then
    Result:=aEngine.DropUserTypeSQL(TDDUserTypeDef(aObject));
{$ENDIF}
end;


end.
