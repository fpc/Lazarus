{
  Editor panel for a SQL text property of a data dictionary object.

  See the file COPYING.GPL.txt, included in this distribution,
  for details about the license.
}
unit SQLSourceEdit;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Controls, ExtCtrls, StdCtrls, SynEdit, SynHighlighterSQL;

Type

  { TSQLSourceEdit }

  TSQLSourceEdit = Class(TPanel)
  Private
    FEdit : TSynEdit;
    FLabel : TLabel;
    FHighlighter : TSynSQLSyn;
    FObject : TPersistent;
    FPropName : String;
    FOnModified : TNotifyEvent;
    FUpdating : Boolean;
    procedure DoChange(Sender: TObject);
  Public
    Constructor Create(aOwner : TComponent); override;
    // Show and edit the string property aPropName of aObject
    Procedure Bind(aObject : TPersistent; const aPropName, aCaption : String);
    // Show aText read-only, without a bound property
    Procedure ShowText(const aCaption, aText : String);
    // Reload the text from the bound property
    Procedure Refresh;
    // Called after the text was written to the bound property
    Property OnModified : TNotifyEvent Read FOnModified Write FOnModified;
  end;

implementation

uses TypInfo;

{ TSQLSourceEdit }

constructor TSQLSourceEdit.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  Caption:='';
  BevelOuter:=bvNone;
  FLabel:=TLabel.Create(Self);
  FLabel.Parent:=Self;
  FLabel.Align:=alTop;
  FLabel.BorderSpacing.Around:=2;
  FHighlighter:=TSynSQLSyn.Create(Self);
  FHighlighter.SQLDialect:=sqlStandard;
  FEdit:=TSynEdit.Create(Self);
  FEdit.Parent:=Self;
  FEdit.Align:=alClient;
  FEdit.Highlighter:=FHighlighter;
  FEdit.Gutter.Visible:=False;
  FEdit.OnChange:=@DoChange;
end;


procedure TSQLSourceEdit.Bind(aObject: TPersistent; const aPropName, aCaption: String);

begin
  FObject:=aObject;
  FPropName:=aPropName;
  FLabel.Caption:=aCaption;
  FEdit.ReadOnly:=False;
  Refresh;
end;


procedure TSQLSourceEdit.ShowText(const aCaption, aText: String);

begin
  FObject:=Nil;
  FPropName:='';
  FLabel.Caption:=aCaption;
  FEdit.ReadOnly:=True;
  FUpdating:=True;
  try
    FEdit.Lines.Text:=aText;
  finally
    FUpdating:=False;
  end;
end;


procedure TSQLSourceEdit.Refresh;

begin
  if not Assigned(FObject) then
    exit;
  FUpdating:=True;
  try
    FEdit.Lines.Text:=GetStrProp(FObject,FPropName);
  finally
    FUpdating:=False;
  end;
end;


procedure TSQLSourceEdit.DoChange(Sender: TObject);

var
  lText : String;

begin
  if FUpdating or not Assigned(FObject) then
    exit;
  lText:=FEdit.Lines.Text;
  // Lines.Text ends with a line break
  if Copy(lText,Length(lText)-Length(sLineBreak)+1,Length(sLineBreak))=sLineBreak then
    SetLength(lText,Length(lText)-Length(sLineBreak));
  SetStrProp(FObject,FPropName,lText);
  if Assigned(FOnModified) then
    FOnModified(Self);
end;


end.
