{
  Form showing the CREATE and DROP script of a data dictionary or of a single object.

  See the file COPYING.GPL.txt, included in this distribution,
  for details about the license.
}
unit frmDDLScript;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Dialogs, StdCtrls, ExtCtrls,
  fpdatadict, SQLSourceEdit;

{$IF DECLARED(TDDObjectDef)}
{$DEFINE DDFULLMODEL}
{$ENDIF}

type
  // Called to open a script in the query tab of a connection
  TOpenScriptEvent = Procedure(Sender : TObject; const aScript : String) of object;

  { TDDLScriptForm }

  TDDLScriptForm = class(TForm)
    BClose: TButton;
    BCopy: TButton;
    BGenerate: TButton;
    BOpenInQuery: TButton;
    BSave: TButton;
    CBDelimiter: TCheckBox;
    CBDialect: TComboBox;
    CBQuote: TCheckBox;
    CGObjects: TCheckGroup;
    LBIssues: TListBox;
    LDialect: TLabel;
    PButtons: TPanel;
    PTop: TPanel;
    RGMode: TRadioGroup;
    SDScript: TSaveDialog;
    procedure BCopyClick(Sender: TObject);
    procedure BGenerateClick(Sender: TObject);
    procedure BOpenInQueryClick(Sender: TObject);
    procedure BSaveClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FDictionary : TFPDataDictionary;
    FDDLObject : TPersistent;
    FTargetVersion : String;
    FScript : TStringList;
    FSource : TSQLSourceEdit;
    FOnOpenInQuery : TOpenScriptEvent;
    function GetDialect: String;
    procedure SetDialect(const aValue: String);
    procedure SetDDLObject(aValue: TPersistent);
    procedure SetDictionary(aValue: TFPDataDictionary);
    procedure SetOnOpenInQuery(aValue: TOpenScriptEvent);
    procedure GenerateObjectSQL(aEngine : TFPDDSQLEngine);
    procedure GenerateDictionaryScript(aEngine : TFPDDSQLEngine);
  public
    // Generate the script with the current settings and show it
    Procedure Generate;
    // Show the script dialog for a whole dictionary
    Class Procedure ShowDictionaryScript(aDict : TFPDataDictionary; aOnOpen : TOpenScriptEvent);
    // Show the script dialog for the database of a connected engine
    Class Procedure ShowConnectionScript(aEngine : TFPDDEngine; aOnOpen : TOpenScriptEvent);
    // Show the create and drop statements of a single dictionary object
    Class Procedure ShowObjectScript(aObject : TPersistent; const aDialect : String; aOnOpen : TOpenScriptEvent);
    // Generated script
    Property Script : TStringList Read FScript;
    // Dictionary to generate the script for
    Property Dictionary : TFPDataDictionary Read FDictionary Write SetDictionary;
    // Single object to generate statements for, instead of a dictionary
    Property DDLObject : TPersistent Read FDDLObject Write SetDDLObject;
    // SQL dialect of the script
    Property Dialect : String Read GetDialect Write SetDialect;
    // Server version the script is generated for
    Property TargetVersion : String Read FTargetVersion Write FTargetVersion;
    // Handler of the Open in query tab button; the button is hidden when not set
    Property OnOpenInQuery : TOpenScriptEvent Read FOnOpenInQuery Write SetOnOpenInQuery;
  end;

// True if scripts for a whole dictionary can be generated
Function DDLScriptAvailable : Boolean;

implementation

{$R *.lfm}

uses
  Clipbrd, LazDDSQL, lazdatadeskstr
  {$IFDEF DDFULLMODEL}, fpddscript, fpddtranslate{$ENDIF};

{$IFDEF DDFULLMODEL}
// Check group caption of a script option
Function ScriptOptionName(aOption : TDDScriptOption) : String;

begin
  Case aOption of
    soSchemas        : Result:=sld_ScriptSchemas;
    soDomains        : Result:=sld_ScriptDomains;
    soUserTypes      : Result:=sld_ScriptUserTypes;
    soSequences      : Result:=sld_ScriptSequences;
    soExceptions     : Result:=sld_ScriptExceptions;
    soTables         : Result:=sld_ScriptTables;
    soConstraints    : Result:=sld_ScriptConstraints;
    soIndexes        : Result:=sld_ScriptIndexes;
    soForeignKeys    : Result:=sld_ScriptForeignKeys;
    soViews          : Result:=sld_ScriptViews;
    soProcedures     : Result:=sld_ScriptProcedures;
    soTriggers       : Result:=sld_ScriptTriggers;
    soComments       : Result:=sld_ScriptComments;
    soRoles          : Result:=sld_ScriptRoles;
    soGrants         : Result:=sld_ScriptGrants;
    soSequenceValues : Result:=sld_ScriptSequenceValues;
  end;
end;
{$ENDIF}


// Name of a dictionary object for the form caption
Function ObjectDisplayName(aObject : TPersistent) : String;

begin
{$IFDEF DDFULLMODEL}
  if aObject is TDDObjectDef then
    Exit(TDDObjectDef(aObject).ObjectName);
{$ENDIF}
  if aObject is TCollectionItem then
    Result:=TCollectionItem(aObject).DisplayName
  else
    Result:=aObject.ClassName;
end;


Function DDLScriptAvailable : Boolean;

begin
  Result:=DDFullModelAvailable;
end;


{ TDDLScriptForm }

class procedure TDDLScriptForm.ShowDictionaryScript(aDict: TFPDataDictionary; aOnOpen: TOpenScriptEvent);

begin
  With TDDLScriptForm.Create(Application) do
    try
      Dictionary:=aDict;
      Dialect:=DictionaryDialect(aDict);
      OnOpenInQuery:=aOnOpen;
      ShowModal;
    finally
      Free;
    end;
end;


class procedure TDDLScriptForm.ShowConnectionScript(aEngine: TFPDDEngine; aOnOpen: TOpenScriptEvent);

{$IFDEF DDFULLMODEL}
var
  lDict : TFPDataDictionary;
{$ENDIF}

begin
{$IFDEF DDFULLMODEL}
  lDict:=TFPDataDictionary.Create;
  try
    Screen.BeginWaitCursor;
    try
      aEngine.ImportDatadict(lDict,DefaultImportOptions,False);
    finally
      Screen.EndWaitCursor;
    end;
    if lDict.SourceDialect='' then
      lDict.SourceDialect:=aEngine.SQLDialect;
    With TDDLScriptForm.Create(Application) do
      try
        Dictionary:=lDict;
        Dialect:=EngineDialect(aEngine);
        TargetVersion:=aEngine.ServerVersion;
        OnOpenInQuery:=aOnOpen;
        ShowModal;
      finally
        Free;
      end;
  finally
    lDict.Free;
  end;
{$ENDIF}
end;


class procedure TDDLScriptForm.ShowObjectScript(aObject: TPersistent; const aDialect: String; aOnOpen: TOpenScriptEvent);

begin
  With TDDLScriptForm.Create(Application) do
    try
      DDLObject:=aObject;
      Dialect:=aDialect;
      OnOpenInQuery:=aOnOpen;
      ShowModal;
    finally
      Free;
    end;
end;


procedure TDDLScriptForm.FormCreate(Sender: TObject);

{$IFDEF DDFULLMODEL}
var
  lOption : TDDScriptOption;
{$ENDIF}

begin
  FScript:=TStringList.Create;
  FSource:=TSQLSourceEdit.Create(Self);
  FSource.Parent:=Self;
  FSource.Align:=alClient;
  FSource.BorderSpacing.Around:=4;
  Caption:=sld_DDLScript;
  LDialect.Caption:=sld_SQLDialect;
  RGMode.Caption:=sld_ScriptKind;
  RGMode.Items[0]:=sld_ScriptCreate;
  RGMode.Items[1]:=sld_ScriptDrop;
  RGMode.Items[2]:=sld_ScriptDropCreate;
  CGObjects.Caption:=sld_ScriptObjects;
  CBQuote.Caption:=sld_QuoteIdentifiers;
  CBDelimiter.Caption:=sld_UseDelimiter;
  BGenerate.Caption:=sld_Generate;
  BCopy.Caption:=sld_CopyScript;
  BSave.Caption:=sld_SaveScript;
  BOpenInQuery.Caption:=sld_OpenInQuery;
  BClose.Caption:=sld_Close;
  SDScript.Title:=sld_SaveScriptTitle;
  SDScript.Filter:=sld_ScriptFilter;
  GetDialectList(CBDialect.Items);
  CGObjects.Items.Clear;
{$IFDEF DDFULLMODEL}
  For lOption in TDDScriptOption do
    begin
    CGObjects.Items.Add(ScriptOptionName(lOption));
    CGObjects.Checked[Ord(lOption)]:=lOption in DefaultScriptOptions;
    end;
{$ELSE}
  RGMode.Visible:=False;
  CBDelimiter.Visible:=False;
  CGObjects.Visible:=False;
{$ENDIF}
  BOpenInQuery.Visible:=False;
  LBIssues.Visible:=False;
end;


procedure TDDLScriptForm.FormDestroy(Sender: TObject);

begin
  FreeAndNil(FScript);
end;


procedure TDDLScriptForm.FormShow(Sender: TObject);

begin
  if Assigned(FDictionary) or Assigned(FDDLObject) then
    Generate;
end;


function TDDLScriptForm.GetDialect: String;

begin
  if CBDialect.ItemIndex=-1 then
    Result:=''
  else
    Result:=CBDialect.Items[CBDialect.ItemIndex];
end;


procedure TDDLScriptForm.SetDialect(const aValue: String);

begin
  CBDialect.ItemIndex:=CBDialect.Items.IndexOf(aValue);
end;


procedure TDDLScriptForm.SetDDLObject(aValue: TPersistent);

begin
  FDDLObject:=aValue;
  CGObjects.Visible:=(FDDLObject=Nil) and DDFullModelAvailable;
  CBDelimiter.Visible:=CGObjects.Visible;
  if Assigned(FDDLObject) then
    Caption:=Format(sld_DDLScriptFor,[ObjectDisplayName(FDDLObject)])
  else
    Caption:=sld_DDLScript;
end;


procedure TDDLScriptForm.SetDictionary(aValue: TFPDataDictionary);

begin
  FDictionary:=aValue;
end;


procedure TDDLScriptForm.SetOnOpenInQuery(aValue: TOpenScriptEvent);

begin
  FOnOpenInQuery:=aValue;
  BOpenInQuery.Visible:=Assigned(aValue);
end;


procedure TDDLScriptForm.GenerateObjectSQL(aEngine: TFPDDSQLEngine);

var
  lTerm : String;
  lProcedural : Boolean;
{$IFDEF DDFULLMODEL}
  lLine : IDDProceduralTerminator;
{$ENDIF}

  // Add a statement with its terminator, separated from the previous one by an empty line
  procedure AddStatement(const aSQL : String; aIsProcedural : Boolean);

  var
    S : String;

  begin
    S:=TrimRight(aSQL);
    if S='' then
      Exit;
    if FScript.Count>0 then
      FScript.Add('');
{$IFDEF DDFULLMODEL}
    if aIsProcedural and aEngine.NeedsSetTerm then
      begin
      FScript.Add('SET TERM ^ '+lTerm);
      FScript.AddText(S+'^');
      FScript.Add('SET TERM '+lTerm+' ^');
      Exit;
      end;
    if aIsProcedural and Supports(aEngine,IDDProceduralTerminator,lLine) then
      begin
      FScript.AddText(S);
      FScript.Add(lLine.ProceduralTerminatorLine);
      Exit;
      end;
{$ENDIF}
    if Copy(S,Length(S)-Length(lTerm)+1,Length(lTerm))<>lTerm then
      S:=S+lTerm;
    FScript.AddText(S);
  end;

begin
{$IFDEF DDFULLMODEL}
  lTerm:=aEngine.StatementTerminator;
  lProcedural:=(FDDLObject is TDDProcedureDef) or (FDDLObject is TDDTriggerDef);
{$ELSE}
  lTerm:=';';
  lProcedural:=False;
{$ENDIF}
  if RGMode.ItemIndex in [1,2] then
    AddStatement(ObjectDropSQL(aEngine,FDDLObject),False);
  if RGMode.ItemIndex in [0,2] then
    AddStatement(ObjectCreateSQL(aEngine,FDDLObject),lProcedural);
end;


procedure TDDLScriptForm.GenerateDictionaryScript(aEngine: TFPDDSQLEngine);

{$IFDEF DDFULLMODEL}
var
  lDict,lTranslated : TFPDataDictionary;
  lTranslator : TDDDictionaryTranslator;
  lBuilder : TDDScriptBuilder;
  lPart : TStringList;
  lOptions : TDDScriptOptions;
  lOption : TDDScriptOption;
{$ENDIF}

begin
{$IFDEF DDFULLMODEL}
  lOptions:=[];
  For lOption in TDDScriptOption do
    if CGObjects.Checked[Ord(lOption)] then
      Include(lOptions,lOption);
  lTranslated:=Nil;
  lTranslator:=Nil;
  lBuilder:=Nil;
  lPart:=Nil;
  try
    lDict:=FDictionary;
    if (FDictionary.SourceDialect<>'') and not SameText(FDictionary.SourceDialect,aEngine.DialectName) then
      begin
      lTranslator:=TDDDictionaryTranslator.Create(Nil);
      lTranslator.TargetEngine:=aEngine;
      lTranslated:=TFPDataDictionary.Create;
      lTranslator.Translate(FDictionary,lTranslated);
      if lTranslator.Issues.Count>0 then
        begin
        LBIssues.Items.Add(Format(sld_TranslationIssues,[FDictionary.SourceDialect,aEngine.DialectName]));
        lTranslator.Issues.ToStrings(LBIssues.Items);
        end;
      lDict:=lTranslated;
      end;
    lBuilder:=TDDScriptBuilder.Create(Nil);
    lBuilder.Dictionary:=lDict;
    lBuilder.Engine:=aEngine;
    lBuilder.Options:=lOptions;
    if CBDelimiter.Checked then
      lBuilder.SetTermStyle:=tsDelimiter;
    Case RGMode.ItemIndex of
      1 : lBuilder.DropScript(FScript);
      2 :
        begin
        lPart:=TStringList.Create;
        lBuilder.DropScript(FScript);
        lBuilder.CreateScript(lPart);
        FScript.Add('');
        FScript.AddStrings(lPart);
        end;
    else
      lBuilder.CreateScript(FScript);
    end;
  finally
    lPart.Free;
    lBuilder.Free;
    lTranslated.Free;
    lTranslator.Free;
  end;
{$ENDIF}
end;


procedure TDDLScriptForm.Generate;

var
  lEngine : TFPDDSQLEngine;

begin
  FScript.Clear;
  LBIssues.Items.Clear;
  lEngine:=CreateDialectEngine(Dialect,FTargetVersion);
  try
    if CBQuote.Checked then
      lEngine.Options:=lEngine.Options+[fpdatadict.eoQuoteFieldNames];
    if Assigned(FDDLObject) then
      GenerateObjectSQL(lEngine)
    else if Assigned(FDictionary) then
      GenerateDictionaryScript(lEngine);
  finally
    lEngine.Free;
  end;
  LBIssues.Visible:=LBIssues.Items.Count>0;
  FSource.ShowText(Dialect,FScript.Text);
end;


procedure TDDLScriptForm.BGenerateClick(Sender: TObject);

begin
  Generate;
end;


procedure TDDLScriptForm.BCopyClick(Sender: TObject);

begin
  Clipboard.AsText:=FScript.Text;
end;


procedure TDDLScriptForm.BSaveClick(Sender: TObject);

begin
  if SDScript.Execute then
    FScript.SaveToFile(SDScript.FileName);
end;


procedure TDDLScriptForm.BOpenInQueryClick(Sender: TObject);

begin
  if Assigned(FOnOpenInQuery) then
    FOnOpenInQuery(Self,FScript.Text);
  ModalResult:=mrOK;
end;


end.
