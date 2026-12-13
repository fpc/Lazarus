{
  Comparison of two data dictionaries and the migration script between them.

  See the file COPYING.GPL.txt, included in this distribution,
  for details about the license.
}
unit LazDDCompare;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpdatadict, fpdddiff, fpddmigrate;

type

  { TDDMigrationBuilder }

  TDDMigrationBuilder = class
  private
    FDesired : TFPDataDictionary;
    FCurrent : TFPDataDictionary;
    FDesiredCopy : TFPDataDictionary;
    FCurrentCopy : TFPDataDictionary;
    FDialect : String;
    FTargetVersion : String;
    FOptions : TDDMigrateOptions;
    FQuoteIdentifiers : Boolean;
    FUseDelimiter : Boolean;
    FDiffer : TDDDiffer;
    FScript : TStringList;
    FMessages : TStringList;
    function GetDifferences: TDDDifferenceList;
    function Translate(aDict : TFPDataDictionary; aEngine : TFPDDSQLEngine; var aCopy : TFPDataDictionary) : TFPDataDictionary;
    procedure FormatScript(aSQL : TStrings; aEngine : TFPDDSQLEngine);
  public
    // Create a builder with the default options
    constructor Create;
    // Free the differences, the translated dictionaries and the script
    destructor Destroy; override;
    // Compare Desired with Current and fill Differences, Script and Messages
    procedure Execute;
    // Dictionary with the desired state
    property Desired : TFPDataDictionary read FDesired write FDesired;
    // Dictionary with the current state, the one the script is run on
    property Current : TFPDataDictionary read FCurrent write FCurrent;
    // SQL dialect of the script
    property Dialect : String read FDialect write FDialect;
    // Server version the script is generated for
    property TargetVersion : String read FTargetVersion write FTargetVersion;
    // Destructive or lossy changes that are allowed
    property Options : TDDMigrateOptions read FOptions write FOptions;
    // Quote all identifiers in the script
    property QuoteIdentifiers : Boolean read FQuoteIdentifiers write FQuoteIdentifiers;
    // Use DELIMITER instead of SET TERM around procedural statements
    property UseDelimiter : Boolean read FUseDelimiter write FUseDelimiter;
    // Differences found by the last Execute
    property Differences : TDDDifferenceList read GetDifferences;
    // Migration script of the last Execute, with statement terminators
    property Script : TStringList read FScript;
    // Translation issues and changes without statements of the last Execute
    property Messages : TStringList read FMessages;
  end;

const
  // Migration options that are set by default
  DefaultMigrateOptions = [dmoKeepIndexes,dmoKeepObjects];

// Caption of a migration option
Function MigrateOptionName(aOption : TDDMigrateOption) : String;
// Caption of a difference type
Function DifferenceTypeName(aType : TDifferenceType) : String;

implementation

uses
  fpddscript, fpddtranslate, LazDDSQL, lazdatadeskstr;

type

  { TDDEditorDiffer }

  // Cross-dialect differ that treats an empty native type name as matching any native type name
  TDDEditorDiffer = class(TDDCrossDiffer)
  protected
    function ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue, aTargetValue: String): Boolean; override;
  end;


function TDDEditorDiffer.ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue,
  aTargetValue: String): Boolean;

begin
  Result:=(SameText(aPropName,'DBTypeName') and ((aSourceValue='') or (aTargetValue='')))
          or inherited ValuesEqual(aSource,aTarget,aPropName,aSourceValue,aTargetValue);
end;


Function MigrateOptionName(aOption : TDDMigrateOption) : String;

begin
  Case aOption of
    dmoAllowDropColumn : Result:=sld_MigrateDropColumn;
    dmoAllowDropTable  : Result:=sld_MigrateDropTable;
    dmoAllowNarrowing  : Result:=sld_MigrateNarrowing;
    dmoKeepIndexes     : Result:=sld_MigrateKeepIndexes;
    dmoKeepObjects     : Result:=sld_MigrateKeepObjects;
  end;
end;


Function DifferenceTypeName(aType : TDifferenceType) : String;

begin
  Case aType of
    dtMissing   : Result:=sld_DiffMissing;
    dtDifferent : Result:=sld_DiffDifferent;
    dtSurplus   : Result:=sld_DiffSurplus;
  end;
end;


{ TDDMigrationBuilder }

constructor TDDMigrationBuilder.Create;

begin
  inherited Create;
  FOptions:=DefaultMigrateOptions;
  FDiffer:=TDDEditorDiffer.Create;
  FDiffer.IgnoreClientProperties;
  FScript:=TStringList.Create;
  FMessages:=TStringList.Create;
end;


destructor TDDMigrationBuilder.Destroy;

begin
  FreeAndNil(FDiffer);
  FreeAndNil(FDesiredCopy);
  FreeAndNil(FCurrentCopy);
  FreeAndNil(FMessages);
  FreeAndNil(FScript);
  inherited Destroy;
end;


function TDDMigrationBuilder.GetDifferences: TDDDifferenceList;

begin
  Result:=FDiffer.Differences;
end;


function TDDMigrationBuilder.Translate(aDict: TFPDataDictionary; aEngine: TFPDDSQLEngine;
  var aCopy: TFPDataDictionary): TFPDataDictionary;

var
  lTranslator : TDDDictionaryTranslator;

begin
  FreeAndNil(aCopy);
  Result:=aDict;
  if (aDict.SourceDialect='') or SameText(aDict.SourceDialect,aEngine.DialectName) then
    Exit;
  lTranslator:=TDDDictionaryTranslator.Create(Nil);
  try
    lTranslator.TargetEngine:=aEngine;
    aCopy:=TFPDataDictionary.Create;
    lTranslator.Translate(aDict,aCopy);
    if lTranslator.Issues.Count>0 then
      begin
      FMessages.Add(Format(sld_TranslationIssues,[aDict.SourceDialect,aEngine.DialectName]));
      lTranslator.Issues.ToStrings(FMessages);
      end;
    Result:=aCopy;
  finally
    lTranslator.Free;
  end;
end;


procedure TDDMigrationBuilder.FormatScript(aSQL: TStrings; aEngine: TFPDDSQLEngine);

const
  SetTermTerminator = '^';

var
  I : Integer;
  lTerm,lLine,S : String;
  lInSetTerm,lProcedural : Boolean;
  lPhase,lLastPhase : TDDMigrationPhase;
  lTerminator : IDDProceduralTerminator;

  // Add aText, followed by aTerm unless it ends with it
  procedure AddTerminated(const aText, aTerm : String);

  begin
    if (aTerm<>'') and (Copy(aText,Length(aText)-Length(aTerm)+1,Length(aTerm))<>aTerm) then
      FScript.AddText(aText+aTerm)
    else
      FScript.AddText(aText);
  end;

  // Add the command that switches the terminator from aFrom to aTo
  procedure AddSetTerm(const aTo, aFrom : String);

  begin
    if FUseDelimiter then
      FScript.Add('DELIMITER '+aTo)
    else
      FScript.Add('SET TERM '+aTo+' '+aFrom);
  end;

begin
  lTerm:=aEngine.StatementTerminator;
  lLine:='';
  if Supports(aEngine,IDDProceduralTerminator,lTerminator) then
    lLine:=lTerminator.ProceduralTerminatorLine;
  lInSetTerm:=False;
  lLastPhase:=Low(TDDMigrationPhase);
  For I:=0 to aSQL.Count-1 do
    begin
    S:=TrimRight(aSQL[I]);
    lPhase:=TDDMigrationPhase(PtrInt(aSQL.Objects[I]));
    lProcedural:=lPhase in [mpCreateProcedures,mpCreateTriggers];
    if (I>0) and (lPhase<>lLastPhase) and not lInSetTerm then
      FScript.Add('');
    lLastPhase:=lPhase;
    if lProcedural and aEngine.NeedsSetTerm then
      begin
      if not lInSetTerm then
        begin
        AddSetTerm(SetTermTerminator,lTerm);
        lInSetTerm:=True;
        end;
      AddTerminated(S,SetTermTerminator);
      end
    else
      begin
      if lInSetTerm then
        begin
        AddSetTerm(lTerm,SetTermTerminator);
        lInSetTerm:=False;
        FScript.Add('');
        end;
      if lProcedural and (lLine<>'') then
        begin
        FScript.AddText(S);
        FScript.Add(lLine);
        end
      else
        AddTerminated(S,lTerm);
      end;
    end;
  if lInSetTerm then
    AddSetTerm(lTerm,SetTermTerminator);
end;


procedure TDDMigrationBuilder.Execute;

var
  lEngine : TFPDDSQLEngine;
  lDesired,lCurrent : TFPDataDictionary;
  lGenerator : TDDMigrationGenerator;
  lSQL : TStringList;

begin
  FScript.Clear;
  FMessages.Clear;
  if not (Assigned(FDesired) and Assigned(FCurrent)) then
    Raise EDDMigration.Create(sld_CompareNoDictionaries);
  lGenerator:=Nil;
  lSQL:=Nil;
  lEngine:=CreateDialectEngine(FDialect,FTargetVersion);
  try
    if FQuoteIdentifiers then
      lEngine.Options:=lEngine.Options+[fpdatadict.eoQuoteFieldNames];
    lDesired:=Translate(FDesired,lEngine,FDesiredCopy);
    lCurrent:=Translate(FCurrent,lEngine,FCurrentCopy);
    FDiffer.CompareDictionaries(lDesired,lCurrent);
    lSQL:=TStringList.Create;
    lGenerator:=TDDMigrationGenerator.Create(lEngine);
    lGenerator.Options:=FOptions;
    lGenerator.SourceDD:=lDesired;
    lGenerator.TargetDD:=lCurrent;
    lGenerator.Generate(FDiffer.Differences,lSQL);
    if lGenerator.Skipped.Count>0 then
      begin
      FMessages.Add(sld_SkippedChanges);
      lGenerator.Skipped.ToStrings(FMessages);
      end;
    FormatScript(lSQL,lEngine);
  finally
    lGenerator.Free;
    lSQL.Free;
    lEngine.Free;
  end;
end;


end.
