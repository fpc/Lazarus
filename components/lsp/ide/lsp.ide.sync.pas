{
  SynEdit plugin passing the line edits of a text buffer to the LSP document synchronization.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.sync;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, SynEdit, LazSynEditText;

Type
  TLSPLineEditEvent = procedure(Sender : TObject; aLinePos, aBytePos, aCount, aLineBrkCnt : Integer; const aText : String) of object;

  { TLSPSyncPlugin }

  // One per file: reports the edits of the text buffer shared by all editors of the file
  TLSPSyncPlugin = class(TLazSynEditPlugin)
  private
    FOnLineEdit : TLSPLineEditEvent;
    FOnDestroyed : TNotifyEvent;
    FData : TObject;
    procedure DoLineEdit(Sender : TSynEditStrings; aLinePos, aBytePos, aCount, aLineBrkCnt : Integer; aText : String);
    function GetLines : TStrings;
  protected
    procedure DoEditorAdded(aValue : TCustomSynEdit); override;
    procedure DoEditorRemoving(aValue : TCustomSynEdit); override;
  public
    destructor Destroy; override;
    // Called for every edit of the text buffer
    property OnLineEdit : TLSPLineEditEvent Read FOnLineEdit Write FOnLineEdit;
    // Called when the plugin is destroyed, also when its editor is destroyed
    property OnDestroyed : TNotifyEvent Read FOnDestroyed Write FOnDestroyed;
    // Text as the edits report it, including trailing spaces not yet written to the buffer; Nil without editor
    property Lines : TStrings Read GetLines;
    // Free for use by the owner of the event handlers
    property Data : TObject Read FData Write FData;
  end;

implementation

procedure TLSPSyncPlugin.DoLineEdit(Sender: TSynEditStrings; aLinePos, aBytePos, aCount, aLineBrkCnt: Integer; aText: String);

begin
  if Assigned(FOnLineEdit) then
    FOnLineEdit(Self,aLinePos,aBytePos,aCount,aLineBrkCnt,aText);
end;


function TLSPSyncPlugin.GetLines: TStrings;

begin
  if Assigned(Editor) then
    Result:=ViewedTextBuffer
  else
    Result:=Nil;
end;


procedure TLSPSyncPlugin.DoEditorAdded(aValue: TCustomSynEdit);

begin
  inherited DoEditorAdded(aValue);
  ViewedTextBuffer.AddEditHandler(@DoLineEdit);
end;


procedure TLSPSyncPlugin.DoEditorRemoving(aValue: TCustomSynEdit);

begin
  if Assigned(Editor) then
    ViewedTextBuffer.RemoveEditHandler(@DoLineEdit);
  inherited DoEditorRemoving(aValue);
end;


destructor TLSPSyncPlugin.Destroy;

begin
  if Assigned(FOnDestroyed) then
    FOnDestroyed(Self);
  inherited Destroy;
end;


end.
