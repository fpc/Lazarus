{
  Form comparing a data dictionary with another dictionary or a database and showing the migration script.

  See the file COPYING.GPL.txt, included in this distribution,
  for details about the license.
}
unit frmDDMigrate;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Dialogs, StdCtrls, ExtCtrls, ComCtrls,
  fpdatadict, SQLSourceEdit, frmDDLScript;

{$IF DECLARED(TDDObjectDef)}
{$DEFINE DDFULLMODEL}
{$ENDIF}

type

  { TDDMigrateForm }

  TDDMigrateForm = class(TForm)
    BClose: TButton;
    BCompare: TButton;
    BCopy: TButton;
    BOpenInQuery: TButton;
    BSave: TButton;
    CBDelimiter: TCheckBox;
    CBDialect: TComboBox;
    CBQuote: TCheckBox;
    CGOptions: TCheckGroup;
    LBMessages: TListBox;
    LDialect: TLabel;
    LVDifferences: TListView;
    PButtons: TPanel;
    PTop: TPanel;
    RGDirection: TRadioGroup;
    SDScript: TSaveDialog;
    SDifferences: TSplitter;
    procedure BCompareClick(Sender: TObject);
    procedure BCopyClick(Sender: TObject);
    procedure BOpenInQueryClick(Sender: TObject);
    procedure BSaveClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure RGDirectionClick(Sender: TObject);
  private
    FDictionary : TFPDataDictionary;
    FOtherDictionary : TFPDataDictionary;
    FDatabase : TFPDataDictionary;
    FEngine : TFPDDEngine;
    FDictionaryName : String;
    FOtherName : String;
    FScript : TStringList;
    FSource : TSQLSourceEdit;
    FOnOpenInQuery : TOpenScriptEvent;
    function GetDialect: String;
    function GetOther: TFPDataDictionary;
    procedure SetDialect(const aValue: String);
    procedure SetOnOpenInQuery(aValue: TOpenScriptEvent);
    procedure ImportDatabase;
    procedure UpdateDirections;
    procedure UpdateOpenInQuery;
    procedure SelectDefaultDialect;
{$IFDEF DDFULLMODEL}
    procedure ShowDifferences(aBuilder : TObject);
{$ENDIF}
  public
    // Compare the dictionaries in the selected direction and show the differences and the script
    Procedure Compare;
    // Show the compare dialog for dictionary aDict, named aDictName, and the database of connected engine aEngine, named aConnectionName
    Class Procedure ShowCompare(aDict : TFPDataDictionary; const aDictName : String; aEngine : TFPDDEngine;
      const aConnectionName : String; aOnOpen : TOpenScriptEvent);
    // Show the compare dialog for dictionary aDict, named aDictName, and dictionary aOther, named aOtherName
    Class Procedure ShowCompareDictionaries(aDict : TFPDataDictionary; const aDictName : String;
      aOther : TFPDataDictionary; const aOtherName : String; aOnOpen : TOpenScriptEvent);
    // Generated migration script
    Property Script : TStringList Read FScript;
    // First dictionary
    Property Dictionary : TFPDataDictionary Read FDictionary Write FDictionary;
    // Second dictionary, used when Engine is not set
    Property OtherDictionary : TFPDataDictionary Read FOtherDictionary Write FOtherDictionary;
    // Connected engine whose database is the second dictionary
    Property Engine : TFPDDEngine Read FEngine Write FEngine;
    // Name of the first dictionary
    Property DictionaryName : String Read FDictionaryName Write FDictionaryName;
    // Name of the second dictionary or of the connection
    Property OtherName : String Read FOtherName Write FOtherName;
    // Database structure imported from Engine
    Property Database : TFPDataDictionary Read FDatabase;
    // SQL dialect of the script
    Property Dialect : String Read GetDialect Write SetDialect;
    // Handler of the Open in query tab button; the button is hidden when not set
    Property OnOpenInQuery : TOpenScriptEvent Read FOnOpenInQuery Write SetOnOpenInQuery;
  end;

// True if a dictionary can be compared with a database or another dictionary
Function MigrationAvailable : Boolean;

implementation

{$R *.lfm}

uses
  Clipbrd, LazDDSQL, lazdatadeskstr
  {$IFDEF DDFULLMODEL}, fpdddiff, fpddmigrate, LazDDCompare{$ENDIF};

Function MigrationAvailable : Boolean;

begin
  Result:=DDFullModelAvailable;
end;


{ TDDMigrateForm }

class procedure TDDMigrateForm.ShowCompare(aDict: TFPDataDictionary; const aDictName: String; aEngine: TFPDDEngine;
  const aConnectionName: String; aOnOpen: TOpenScriptEvent);

begin
  With TDDMigrateForm.Create(Application) do
    try
      Dictionary:=aDict;
      DictionaryName:=aDictName;
      Engine:=aEngine;
      OtherName:=aConnectionName;
      OnOpenInQuery:=aOnOpen;
      ShowModal;
    finally
      Free;
    end;
end;


class procedure TDDMigrateForm.ShowCompareDictionaries(aDict: TFPDataDictionary; const aDictName: String;
  aOther: TFPDataDictionary; const aOtherName: String; aOnOpen: TOpenScriptEvent);

begin
  With TDDMigrateForm.Create(Application) do
    try
      Dictionary:=aDict;
      DictionaryName:=aDictName;
      OtherDictionary:=aOther;
      OtherName:=aOtherName;
      OnOpenInQuery:=aOnOpen;
      ShowModal;
    finally
      Free;
    end;
end;


procedure TDDMigrateForm.FormCreate(Sender: TObject);

{$IFDEF DDFULLMODEL}
var
  lOption : TDDMigrateOption;
{$ENDIF}

begin
  FScript:=TStringList.Create;
  FSource:=TSQLSourceEdit.Create(Self);
  FSource.Parent:=Self;
  FSource.Align:=alClient;
  FSource.BorderSpacing.Around:=4;
  LDialect.Caption:=sld_SQLDialect;
  CBQuote.Caption:=sld_QuoteIdentifiers;
  CBDelimiter.Caption:=sld_UseDelimiter;
  BCompare.Caption:=sld_Compare;
  RGDirection.Caption:=sld_CompareDirection;
  CGOptions.Caption:=sld_CompareOptions;
  LVDifferences.Columns[0].Caption:=sld_DiffChange;
  LVDifferences.Columns[1].Caption:=sld_DiffKind;
  LVDifferences.Columns[2].Caption:=sld_DiffObject;
  LVDifferences.Columns[3].Caption:=sld_DiffTable;
  LVDifferences.Columns[4].Caption:=sld_DiffProperties;
  BCopy.Caption:=sld_CopyScript;
  BSave.Caption:=sld_SaveScript;
  BOpenInQuery.Caption:=sld_OpenInQuery;
  BClose.Caption:=sld_Close;
  SDScript.Title:=sld_SaveMigrationTitle;
  SDScript.Filter:=sld_ScriptFilter;
  GetDialectList(CBDialect.Items);
  CGOptions.Items.Clear;
{$IFDEF DDFULLMODEL}
  For lOption in TDDMigrateOption do
    begin
    CGOptions.Items.Add(MigrateOptionName(lOption));
    CGOptions.Checked[Ord(lOption)]:=lOption in DefaultMigrateOptions;
    end;
{$ENDIF}
  BOpenInQuery.Visible:=False;
  LBMessages.Visible:=False;
end;


procedure TDDMigrateForm.FormDestroy(Sender: TObject);

begin
  FreeAndNil(FDatabase);
  FreeAndNil(FScript);
end;


procedure TDDMigrateForm.FormShow(Sender: TObject);

begin
  Caption:=Format(sld_CompareTitle,[FDictionaryName,FOtherName]);
  UpdateDirections;
  SelectDefaultDialect;
  UpdateOpenInQuery;
  if Assigned(FDictionary) and (Assigned(FEngine) or Assigned(FOtherDictionary)) then
    Compare;
end;


procedure TDDMigrateForm.RGDirectionClick(Sender: TObject);

begin
  SelectDefaultDialect;
  UpdateOpenInQuery;
end;


function TDDMigrateForm.GetDialect: String;

begin
  if CBDialect.ItemIndex=-1 then
    Result:=''
  else
    Result:=CBDialect.Items[CBDialect.ItemIndex];
end;


function TDDMigrateForm.GetOther: TFPDataDictionary;

begin
  if Assigned(FEngine) then
    Result:=FDatabase
  else
    Result:=FOtherDictionary;
end;


procedure TDDMigrateForm.SetDialect(const aValue: String);

begin
  CBDialect.ItemIndex:=CBDialect.Items.IndexOf(aValue);
end;


procedure TDDMigrateForm.SetOnOpenInQuery(aValue: TOpenScriptEvent);

begin
  FOnOpenInQuery:=aValue;
  UpdateOpenInQuery;
end;


procedure TDDMigrateForm.UpdateDirections;

var
  lIndex : Integer;

begin
  lIndex:=RGDirection.ItemIndex;
  if lIndex<0 then
    lIndex:=0;
  RGDirection.Items[0]:=Format(sld_CompareChange,[FOtherName,FDictionaryName]);
  RGDirection.Items[1]:=Format(sld_CompareChange,[FDictionaryName,FOtherName]);
  RGDirection.ItemIndex:=lIndex;
end;


procedure TDDMigrateForm.UpdateOpenInQuery;

begin
  BOpenInQuery.Visible:=Assigned(FOnOpenInQuery);
  BOpenInQuery.Enabled:=(FEngine=Nil) or (RGDirection.ItemIndex=0);
end;


procedure TDDMigrateForm.SelectDefaultDialect;

begin
  if RGDirection.ItemIndex=1 then
    Dialect:=DictionaryDialect(FDictionary)
  else if Assigned(FEngine) then
    Dialect:=EngineDialect(FEngine)
  else
    Dialect:=DictionaryDialect(FOtherDictionary);
end;


procedure TDDMigrateForm.ImportDatabase;

begin
  if Assigned(FDatabase) then
    Exit;
  FDatabase:=TFPDataDictionary.Create;
{$IFDEF DDFULLMODEL}
  Screen.BeginWaitCursor;
  try
    try
      FEngine.ImportDatadict(FDatabase,DefaultImportOptions,False);
    except
      FreeAndNil(FDatabase);
      Raise;
    end;
  finally
    Screen.EndWaitCursor;
  end;
  if FDatabase.SourceDialect='' then
    FDatabase.SourceDialect:=FEngine.SQLDialect;
{$ENDIF}
end;


{$IFDEF DDFULLMODEL}
procedure TDDMigrateForm.ShowDifferences(aBuilder: TObject);

var
  lBuilder : TDDMigrationBuilder absolute aBuilder;
  lDiff : TDDDifference;
  I : Integer;

begin
  LVDifferences.Items.BeginUpdate;
  try
    LVDifferences.Items.Clear;
    For I:=0 to lBuilder.Differences.Count-1 do
      begin
      lDiff:=lBuilder.Differences[I];
      With LVDifferences.Items.Add do
        begin
        Caption:=DifferenceTypeName(lDiff.DifferenceType);
        SubItems.Add(DDObjectTypeName(lDiff.ObjectType));
        SubItems.Add(lDiff.ObjectName);
        SubItems.Add(lDiff.TableName);
        SubItems.Add(lDiff.ChangedProperties.CommaText);
        end;
      end;
    if LVDifferences.Items.Count=0 then
      LVDifferences.Items.Add.Caption:=sld_NoDifferences;
  finally
    LVDifferences.Items.EndUpdate;
  end;
  LBMessages.Items.AddStrings(lBuilder.Messages);
end;
{$ENDIF}


procedure TDDMigrateForm.Compare;

{$IFDEF DDFULLMODEL}
var
  lBuilder : TDDMigrationBuilder;
  lOther : TFPDataDictionary;
  lOption : TDDMigrateOption;
{$ENDIF}

begin
  FScript.Clear;
  LBMessages.Items.Clear;
  LVDifferences.Items.Clear;
{$IFDEF DDFULLMODEL}
  lBuilder:=TDDMigrationBuilder.Create;
  try
    try
      if Assigned(FEngine) then
        ImportDatabase;
      lOther:=GetOther;
      if RGDirection.ItemIndex=1 then
        begin
        lBuilder.Desired:=lOther;
        lBuilder.Current:=FDictionary;
        end
      else
        begin
        lBuilder.Desired:=FDictionary;
        lBuilder.Current:=lOther;
        if Assigned(FEngine) and SameText(Dialect,EngineDialect(FEngine)) then
          lBuilder.TargetVersion:=FEngine.ServerVersion;
        end;
      lBuilder.Dialect:=Dialect;
      lBuilder.Options:=[];
      For lOption in TDDMigrateOption do
        if CGOptions.Checked[Ord(lOption)] then
          lBuilder.Options:=lBuilder.Options+[lOption];
      lBuilder.QuoteIdentifiers:=CBQuote.Checked;
      lBuilder.UseDelimiter:=CBDelimiter.Checked;
      lBuilder.Execute;
      ShowDifferences(lBuilder);
      FScript.Assign(lBuilder.Script);
    except
      on E : Exception do
        LBMessages.Items.Add(E.Message);
    end;
  finally
    lBuilder.Free;
  end;
{$ENDIF}
  LBMessages.Visible:=LBMessages.Items.Count>0;
  FSource.ShowText(Dialect,FScript.Text);
end;


procedure TDDMigrateForm.BCompareClick(Sender: TObject);

begin
  Compare;
end;


procedure TDDMigrateForm.BCopyClick(Sender: TObject);

begin
  Clipboard.AsText:=FScript.Text;
end;


procedure TDDMigrateForm.BSaveClick(Sender: TObject);

begin
  if SDScript.Execute then
    FScript.SaveToFile(SDScript.FileName);
end;


procedure TDDMigrateForm.BOpenInQueryClick(Sender: TObject);

begin
  if Assigned(FOnOpenInQuery) then
    FOnOpenInQuery(Self,FScript.Text);
  ModalResult:=mrOK;
end;


end.
