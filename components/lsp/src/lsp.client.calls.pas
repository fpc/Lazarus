{
  Language Server Protocol request classes, one per method, with typed reply events.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.client.calls;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpjson, rpc.types, rpc.clienttool, lsp.types;

Type
  TLSPCall = class;

  TLSPDoneEvent = procedure(Sender : TLSPCall; const aError : TRPCError) of object;
  TLSPRawEvent = procedure(Sender : TLSPCall; aResult : TJSONData; const aError : TRPCError) of object;
  TLSPInitializeEvent = procedure(Sender : TLSPCall; const aResult : TLSPInitializeResult; const aError : TRPCError) of object;
  TLSPCompletionEvent = procedure(Sender : TLSPCall; const aList : TLSPCompletionList; const aError : TRPCError) of object;
  TLSPCompletionItemEvent = procedure(Sender : TLSPCall; const aItem : TLSPCompletionItem; const aError : TRPCError) of object;
  TLSPHoverEvent = procedure(Sender : TLSPCall; const aHover : TLSPHover; aFound : Boolean; const aError : TRPCError) of object;
  TLSPLocationsEvent = procedure(Sender : TLSPCall; const aLocations : TLSPLocationArray; const aError : TRPCError) of object;
  TLSPWorkspaceEditEvent = procedure(Sender : TLSPCall; const aEdit : TLSPWorkspaceEdit; const aError : TRPCError) of object;
  TLSPTextEditsEvent = procedure(Sender : TLSPCall; const aEdits : TLSPTextEditArray; const aError : TRPCError) of object;
  TLSPDocumentSymbolsEvent = procedure(Sender : TLSPCall; aSymbols : TLSPDocumentSymbolList; const aError : TRPCError) of object;
  TLSPCodeActionsEvent = procedure(Sender : TLSPCall; const aActions : TLSPCodeActionArray; const aError : TRPCError) of object;
  TLSPSignatureHelpEvent = procedure(Sender : TLSPCall; const aHelp : TLSPSignatureHelp; const aError : TRPCError) of object;

  { TLSPCall }

  // Base request: owns its params; the client frees the call after the reply event.
  TLSPCall = class(TRPCCall)
  private
    FParams : TJSONObject;
    FTag : PtrInt;
    FData : TObject;
    FURI : String;
  protected
    procedure ReplyData(aData : TJSONData); override;
    procedure HandleError(aError : TRPCError); override;
    // Convert the result and fire the reply event
    procedure DoReply(aData : TJSONData); virtual; abstract;
    // Fire the reply event with an empty result and aError
    procedure DoError(const aError : TRPCError); virtual; abstract;
  public
    // Create a call with an empty params object
    constructor Create(aClient : TRPCClientTool); virtual;
    destructor Destroy; override;
    // Send the request with Params
    function Execute : TRequestID;
    // Replace Params by aParams; the call takes ownership
    procedure ReplaceParams(aParams : TJSONObject);
    // Request params; owned by the call
    property Params : TJSONObject Read FParams;
    // Document the request is about, empty if none
    property URI : String Read FURI Write FURI;
    // Free for use by the caller
    property Tag : PtrInt Read FTag Write FTag;
    // Free for use by the caller, not freed by the call
    property Data : TObject Read FData Write FData;
  end;
  TLSPCallClass = class of TLSPCall;

  { TLSPInitializeCall }

  TLSPInitializeCall = class(TLSPCall)
  private
    FOnReply : TLSPInitializeEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // initialize
    class function MethodName : string; override;
    // Called with the server capabilities
    property OnReply : TLSPInitializeEvent Read FOnReply Write FOnReply;
  end;

  { TLSPDoneCall }

  // Request whose result is ignored
  TLSPDoneCall = class(TLSPCall)
  private
    FOnReply : TLSPDoneEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // Called when the request completes
    property OnReply : TLSPDoneEvent Read FOnReply Write FOnReply;
  end;

  { TLSPShutdownCall }

  TLSPShutdownCall = class(TLSPDoneCall)
  public
    // shutdown
    class function MethodName : string; override;
  end;

  { TLSPExecuteCommandCall }

  TLSPExecuteCommandCall = class(TLSPCall)
  private
    FOnReply : TLSPRawEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // workspace/executeCommand
    class function MethodName : string; override;
    // Called with the command result
    property OnReply : TLSPRawEvent Read FOnReply Write FOnReply;
  end;

  { TLSPCompletionCall }

  TLSPCompletionCall = class(TLSPCall)
  private
    FOnReply : TLSPCompletionEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // textDocument/completion
    class function MethodName : string; override;
    // Called with the completion items
    property OnReply : TLSPCompletionEvent Read FOnReply Write FOnReply;
  end;

  { TLSPCompletionResolveCall }

  TLSPCompletionResolveCall = class(TLSPCall)
  private
    FOnReply : TLSPCompletionItemEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // completionItem/resolve
    class function MethodName : string; override;
    // Called with the resolved item
    property OnReply : TLSPCompletionItemEvent Read FOnReply Write FOnReply;
  end;

  { TLSPHoverCall }

  TLSPHoverCall = class(TLSPCall)
  private
    FOnReply : TLSPHoverEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // textDocument/hover
    class function MethodName : string; override;
    // Called with the hover text; aFound is False for a null result
    property OnReply : TLSPHoverEvent Read FOnReply Write FOnReply;
  end;

  { TLSPLocationsCall }

  // Request returning Location, Location[] or LocationLink[]
  TLSPLocationsCall = class(TLSPCall)
  private
    FOnReply : TLSPLocationsEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // Called with the locations
    property OnReply : TLSPLocationsEvent Read FOnReply Write FOnReply;
  end;
  TLSPLocationsCallClass = class of TLSPLocationsCall;

  { TLSPDefinitionCall }

  TLSPDefinitionCall = class(TLSPLocationsCall)
  public
    // textDocument/definition
    class function MethodName : string; override;
  end;

  { TLSPDeclarationCall }

  TLSPDeclarationCall = class(TLSPLocationsCall)
  public
    // textDocument/declaration
    class function MethodName : string; override;
  end;

  { TLSPTypeDefinitionCall }

  TLSPTypeDefinitionCall = class(TLSPLocationsCall)
  public
    // textDocument/typeDefinition
    class function MethodName : string; override;
  end;

  { TLSPImplementationCall }

  TLSPImplementationCall = class(TLSPLocationsCall)
  public
    // textDocument/implementation
    class function MethodName : string; override;
  end;

  { TLSPReferencesCall }

  TLSPReferencesCall = class(TLSPLocationsCall)
  public
    // textDocument/references
    class function MethodName : string; override;
  end;

  { TLSPRenameCall }

  TLSPRenameCall = class(TLSPCall)
  private
    FOnReply : TLSPWorkspaceEditEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // textDocument/rename
    class function MethodName : string; override;
    // Called with the edits to apply
    property OnReply : TLSPWorkspaceEditEvent Read FOnReply Write FOnReply;
  end;

  { TLSPTextEditsCall }

  // Request returning TextEdit[]
  TLSPTextEditsCall = class(TLSPCall)
  private
    FOnReply : TLSPTextEditsEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // Called with the edits to apply
    property OnReply : TLSPTextEditsEvent Read FOnReply Write FOnReply;
  end;

  { TLSPFormattingCall }

  TLSPFormattingCall = class(TLSPTextEditsCall)
  public
    // textDocument/formatting
    class function MethodName : string; override;
  end;

  { TLSPRangeFormattingCall }

  TLSPRangeFormattingCall = class(TLSPTextEditsCall)
  public
    // textDocument/rangeFormatting
    class function MethodName : string; override;
  end;

  { TLSPDocumentSymbolCall }

  TLSPDocumentSymbolCall = class(TLSPCall)
  private
    FOnReply : TLSPDocumentSymbolsEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // textDocument/documentSymbol
    class function MethodName : string; override;
    // Called with the symbols; the list is freed after the event
    property OnReply : TLSPDocumentSymbolsEvent Read FOnReply Write FOnReply;
  end;

  { TLSPCodeActionCall }

  TLSPCodeActionCall = class(TLSPCall)
  private
    FOnReply : TLSPCodeActionsEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // textDocument/codeAction
    class function MethodName : string; override;
    // Called with the code actions
    property OnReply : TLSPCodeActionsEvent Read FOnReply Write FOnReply;
  end;

  { TLSPSignatureHelpCall }

  TLSPSignatureHelpCall = class(TLSPCall)
  private
    FOnReply : TLSPSignatureHelpEvent;
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  public
    // textDocument/signatureHelp
    class function MethodName : string; override;
    // Called with the signatures
    property OnReply : TLSPSignatureHelpEvent Read FOnReply Write FOnReply;
  end;


implementation

{ TLSPCall }

constructor TLSPCall.Create(aClient: TRPCClientTool);

begin
  inherited Create(aClient);
  FParams:=TJSONObject.Create;
end;


destructor TLSPCall.Destroy;

begin
  FreeAndNil(FParams);
  inherited Destroy;
end;


procedure TLSPCall.ReplyData(aData: TJSONData);

begin
  DoReply(aData);
end;


procedure TLSPCall.HandleError(aError: TRPCError);

begin
  inherited HandleError(aError);
  DoError(aError);
end;


function TLSPCall.Execute: TRequestID;

begin
  Result:=Call(FParams);
end;


procedure TLSPCall.ReplaceParams(aParams: TJSONObject);

begin
  if aParams=FParams then
    exit;
  FParams.Free;
  FParams:=aParams;
end;


{ TLSPInitializeCall }

class function TLSPInitializeCall.MethodName: string;

begin
  Result:='initialize';
end;


procedure TLSPInitializeCall.DoReply(aData: TJSONData);

var
  lResult : TLSPInitializeResult;

begin
  lResult:=Default(TLSPInitializeResult);
  if aData is TJSONObject then
    lResult.FromJSON(TJSONObject(aData))
  else
    lResult.Capabilities.PositionEncoding:='utf-16';
  if Assigned(FOnReply) then
    FOnReply(Self,lResult,TRPCError.NoError);
end;


procedure TLSPInitializeCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,Default(TLSPInitializeResult),aError);
end;


{ TLSPDoneCall }

procedure TLSPDoneCall.DoReply(aData: TJSONData);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,TRPCError.NoError);
end;


procedure TLSPDoneCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,aError);
end;


{ TLSPShutdownCall }

class function TLSPShutdownCall.MethodName: string;

begin
  Result:='shutdown';
end;


{ TLSPExecuteCommandCall }

class function TLSPExecuteCommandCall.MethodName: string;

begin
  Result:='workspace/executeCommand';
end;


procedure TLSPExecuteCommandCall.DoReply(aData: TJSONData);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,aData,TRPCError.NoError);
end;


procedure TLSPExecuteCommandCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,Nil,aError);
end;


{ TLSPCompletionCall }

class function TLSPCompletionCall.MethodName: string;

begin
  Result:='textDocument/completion';
end;


procedure TLSPCompletionCall.DoReply(aData: TJSONData);

var
  lList : TLSPCompletionList;

begin
  lList.FromJSON(aData);
  if Assigned(FOnReply) then
    FOnReply(Self,lList,TRPCError.NoError);
end;


procedure TLSPCompletionCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,Default(TLSPCompletionList),aError);
end;


{ TLSPCompletionResolveCall }

class function TLSPCompletionResolveCall.MethodName: string;

begin
  Result:='completionItem/resolve';
end;


procedure TLSPCompletionResolveCall.DoReply(aData: TJSONData);

var
  lItem : TLSPCompletionItem;

begin
  lItem:=Default(TLSPCompletionItem);
  if aData is TJSONObject then
    lItem.FromJSON(TJSONObject(aData));
  if Assigned(FOnReply) then
    FOnReply(Self,lItem,TRPCError.NoError);
end;


procedure TLSPCompletionResolveCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,Default(TLSPCompletionItem),aError);
end;


{ TLSPHoverCall }

class function TLSPHoverCall.MethodName: string;

begin
  Result:='textDocument/hover';
end;


procedure TLSPHoverCall.DoReply(aData: TJSONData);

var
  lHover : TLSPHover;
  lFound : Boolean;

begin
  lHover:=Default(TLSPHover);
  lFound:=aData is TJSONObject;
  if lFound then
    lHover.FromJSON(TJSONObject(aData));
  if Assigned(FOnReply) then
    FOnReply(Self,lHover,lFound,TRPCError.NoError);
end;


procedure TLSPHoverCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,Default(TLSPHover),False,aError);
end;


{ TLSPLocationsCall }

procedure TLSPLocationsCall.DoReply(aData: TJSONData);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,LSPLocationsFromJSON(aData),TRPCError.NoError);
end;


procedure TLSPLocationsCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,[],aError);
end;


{ TLSPDefinitionCall }

class function TLSPDefinitionCall.MethodName: string;

begin
  Result:='textDocument/definition';
end;


{ TLSPDeclarationCall }

class function TLSPDeclarationCall.MethodName: string;

begin
  Result:='textDocument/declaration';
end;


{ TLSPTypeDefinitionCall }

class function TLSPTypeDefinitionCall.MethodName: string;

begin
  Result:='textDocument/typeDefinition';
end;


{ TLSPImplementationCall }

class function TLSPImplementationCall.MethodName: string;

begin
  Result:='textDocument/implementation';
end;


{ TLSPReferencesCall }

class function TLSPReferencesCall.MethodName: string;

begin
  Result:='textDocument/references';
end;


{ TLSPRenameCall }

class function TLSPRenameCall.MethodName: string;

begin
  Result:='textDocument/rename';
end;


procedure TLSPRenameCall.DoReply(aData: TJSONData);

var
  lEdit : TLSPWorkspaceEdit;

begin
  lEdit:=Default(TLSPWorkspaceEdit);
  if aData is TJSONObject then
    lEdit.FromJSON(TJSONObject(aData));
  if Assigned(FOnReply) then
    FOnReply(Self,lEdit,TRPCError.NoError);
end;


procedure TLSPRenameCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,Default(TLSPWorkspaceEdit),aError);
end;


{ TLSPTextEditsCall }

procedure TLSPTextEditsCall.DoReply(aData: TJSONData);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,LSPTextEditsFromJSON(aData),TRPCError.NoError);
end;


procedure TLSPTextEditsCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,[],aError);
end;


{ TLSPFormattingCall }

class function TLSPFormattingCall.MethodName: string;

begin
  Result:='textDocument/formatting';
end;


{ TLSPRangeFormattingCall }

class function TLSPRangeFormattingCall.MethodName: string;

begin
  Result:='textDocument/rangeFormatting';
end;


{ TLSPDocumentSymbolCall }

class function TLSPDocumentSymbolCall.MethodName: string;

begin
  Result:='textDocument/documentSymbol';
end;


procedure TLSPDocumentSymbolCall.DoReply(aData: TJSONData);

var
  lList : TLSPDocumentSymbolList;

begin
  lList:=TLSPDocumentSymbolList.Create(True);
  try
    lList.AddFromJSON(aData);
    if Assigned(FOnReply) then
      FOnReply(Self,lList,TRPCError.NoError);
  finally
    lList.Free;
  end;
end;


procedure TLSPDocumentSymbolCall.DoError(const aError: TRPCError);

var
  lList : TLSPDocumentSymbolList;

begin
  lList:=TLSPDocumentSymbolList.Create(True);
  try
    if Assigned(FOnReply) then
      FOnReply(Self,lList,aError);
  finally
    lList.Free;
  end;
end;


{ TLSPCodeActionCall }

class function TLSPCodeActionCall.MethodName: string;

begin
  Result:='textDocument/codeAction';
end;


procedure TLSPCodeActionCall.DoReply(aData: TJSONData);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,LSPCodeActionsFromJSON(aData),TRPCError.NoError);
end;


procedure TLSPCodeActionCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,[],aError);
end;


{ TLSPSignatureHelpCall }

class function TLSPSignatureHelpCall.MethodName: string;

begin
  Result:='textDocument/signatureHelp';
end;


procedure TLSPSignatureHelpCall.DoReply(aData: TJSONData);

var
  lHelp : TLSPSignatureHelp;

begin
  lHelp.FromJSON(aData);
  if Assigned(FOnReply) then
    FOnReply(Self,lHelp,TRPCError.NoError);
end;


procedure TLSPSignatureHelpCall.DoError(const aError: TRPCError);

begin
  if Assigned(FOnReply) then
    FOnReply(Self,Default(TLSPSignatureHelp),aError);
end;


end.
