{
  Language Server Protocol client: lifecycle, server notifications and requests, document requests.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.client;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpjson, rpc.types, rpc.clienttool, lsp.types, lsp.client.calls, lsp.document;

Type
  TLSPClientState = (lcsStopped, lcsInitializing, lcsReady, lcsShuttingDown);
  TLSPMessageType = (lmtNone, lmtError, lmtWarning, lmtInfo, lmtLog, lmtDebug);

  TLSPDiagnosticsEvent = procedure(Sender : TObject; const aURI : String; aVersion : Integer; const aDiagnostics : TLSPDiagnosticArray) of object;
  TLSPMessageEvent = procedure(Sender : TObject; aType : TLSPMessageType; const aMessage : String) of object;
  TLSPProgressEvent = procedure(Sender : TObject; const aToken, aKind, aTitle, aMessage : String; aPercentage : Integer) of object;
  TLSPConfigurationEvent = procedure(Sender : TObject; aItems : TJSONArray; aResult : TJSONArray) of object;
  TLSPApplyEditEvent = procedure(Sender : TObject; const aLabel : String; const aEdit : TLSPWorkspaceEdit; var aApplied : Boolean; var aFailureReason : String) of object;

  { TLSPClient }

  TLSPClient = class(TRPCClientTool)
  private
    FState : TLSPClientState;
    FRootPath : String;
    FWorkspaceFolders : TStrings;
    FInitializationOptions : String;
    FInitResult : TLSPInitializeResult;
    FDocuments : TLSPDocumentList;
    FOnStateChange : TNotifyEvent;
    FOnDiagnostics : TLSPDiagnosticsEvent;
    FOnLogMessage : TLSPMessageEvent;
    FOnShowMessage : TLSPMessageEvent;
    FOnProgress : TLSPProgressEvent;
    FOnConfiguration : TLSPConfigurationEvent;
    FOnApplyEdit : TLSPApplyEditEvent;
    FOnInitialized : TLSPInitializeEvent;
    function GetPositionEncoding: String;
    procedure SetState(aValue : TLSPClientState);
    procedure SetWorkspaceFolders(aValue : TStrings);
    procedure InitializeReply(Sender : TLSPCall; const aResult : TLSPInitializeResult; const aError : TRPCError);
    procedure ShutdownReply(Sender : TLSPCall; const aError : TRPCError);
    function TextDocumentParams(aCall : TLSPCall; const aURI : String) : TJSONObject;
    function PositionParams(aCall : TLSPCall; const aURI : String; const aPos : TLSPPosition) : TJSONObject;
    function CanSend(const aURI : String) : Boolean;
  protected
    // Return the client capabilities sent with initialize
    function CreateClientCapabilities : TJSONObject; virtual;
    // Return the params of the initialize request
    function CreateInitializeParams : TJSONObject; virtual;
    procedure DoCancelRequest(aID : TRequestID); override;
    function DispatchIncomingNotification(const aMethod : String; aParams : TJSONObject) : Boolean; override;
    function DispatchServerRequest(const aID : TJSONStringType; const aMethod : String; aParams : TJSONObject) : Boolean; override;
    procedure HandleDiagnostics(aParams : TJSONObject); virtual;
    procedure HandleProgress(aParams : TJSONObject); virtual;
    procedure HandleConfiguration(const aID : TJSONStringType; aParams : TJSONObject); virtual;
    procedure HandleApplyEdit(const aID : TJSONStringType; aParams : TJSONObject); virtual;
  public
    constructor Create(aOwner : TComponent); override;
    destructor Destroy; override;
    // Connect the transport and send initialize; OnInitialized fires when the server replied
    function Start : TLSPInitializeCall;
    // Send shutdown, then exit when the server replied
    function Shutdown : TLSPShutdownCall;
    // Shut down, wait up to aTimeout milliseconds for the reply and disconnect the transport
    procedure Stop(aTimeout : Integer = 2000);
    // Mark documents closed and cancel pending calls after the transport ended unexpectedly
    procedure ConnectionLost;
    // Request completion items at aPos
    function Completion(const aURI : String; const aPos : TLSPPosition; aOnReply : TLSPCompletionEvent) : TLSPCompletionCall;
    // Request the details of a completion item
    function ResolveCompletionItem(const aItem : TLSPCompletionItem; aOnReply : TLSPCompletionItemEvent) : TLSPCompletionResolveCall;
    // Request hover information at aPos
    function Hover(const aURI : String; const aPos : TLSPPosition; aOnReply : TLSPHoverEvent) : TLSPHoverCall;
    // Request locations for one of the location calls (definition, declaration, ...) at aPos
    function Locations(aClass : TLSPLocationsCallClass; const aURI : String; const aPos : TLSPPosition; aOnReply : TLSPLocationsEvent) : TLSPLocationsCall;
    // Request the definition of the symbol at aPos
    function Definition(const aURI : String; const aPos : TLSPPosition; aOnReply : TLSPLocationsEvent) : TLSPLocationsCall;
    // Request the references of the symbol at aPos
    function References(const aURI : String; const aPos : TLSPPosition; aIncludeDeclaration : Boolean; aOnReply : TLSPLocationsEvent) : TLSPLocationsCall;
    // Request the edits to rename the symbol at aPos
    function Rename(const aURI : String; const aPos : TLSPPosition; const aNewName : String; aOnReply : TLSPWorkspaceEditEvent) : TLSPRenameCall;
    // Request formatting edits for the whole document
    function Formatting(const aURI : String; aTabSize : Integer; aInsertSpaces : Boolean; aOnReply : TLSPTextEditsEvent) : TLSPFormattingCall;
    // Request formatting edits for aRange
    function RangeFormatting(const aURI : String; const aRange : TLSPRange; aTabSize : Integer; aInsertSpaces : Boolean; aOnReply : TLSPTextEditsEvent) : TLSPRangeFormattingCall;
    // Request the symbols of a document
    function DocumentSymbols(const aURI : String; aOnReply : TLSPDocumentSymbolsEvent) : TLSPDocumentSymbolCall;
    // Request code actions for aRange and the diagnostics in it
    function CodeActions(const aURI : String; const aRange : TLSPRange; const aDiagnostics : TLSPDiagnosticArray; aOnReply : TLSPCodeActionsEvent) : TLSPCodeActionCall;
    // Request signature help at aPos
    function SignatureHelp(const aURI : String; const aPos : TLSPPosition; aOnReply : TLSPSignatureHelpEvent) : TLSPSignatureHelpCall;
    // Ask the server to execute a command
    function ExecuteCommand(const aCommand : TLSPCommand; aOnReply : TLSPRawEvent) : TLSPExecuteCommandCall;
    // Current lifecycle state
    property State : TLSPClientState Read FState;
    // Capabilities and server info received from initialize
    property InitializeResult : TLSPInitializeResult Read FInitResult;
    // Position encoding chosen by the server: utf-8, utf-16 or utf-32
    property PositionEncoding : String Read GetPositionEncoding;
    // Documents synchronized with the server
    property Documents : TLSPDocumentList Read FDocuments;
  published
    // Workspace root directory
    property RootPath : String Read FRootPath Write FRootPath;
    // Additional workspace folder directories
    property WorkspaceFolders : TStrings Read FWorkspaceFolders Write SetWorkspaceFolders;
    // JSON text sent as initializationOptions, empty for none
    property InitializationOptions : String Read FInitializationOptions Write FInitializationOptions;
    // Called after State changed
    property OnStateChange : TNotifyEvent Read FOnStateChange Write FOnStateChange;
    // Called after initialize completed and initialized was sent
    property OnInitialized : TLSPInitializeEvent Read FOnInitialized Write FOnInitialized;
    // Called for textDocument/publishDiagnostics
    property OnDiagnostics : TLSPDiagnosticsEvent Read FOnDiagnostics Write FOnDiagnostics;
    // Called for window/logMessage
    property OnLogMessage : TLSPMessageEvent Read FOnLogMessage Write FOnLogMessage;
    // Called for window/showMessage and window/showMessageRequest
    property OnShowMessage : TLSPMessageEvent Read FOnShowMessage Write FOnShowMessage;
    // Called for $/progress work done reports
    property OnProgress : TLSPProgressEvent Read FOnProgress Write FOnProgress;
    // Fills the result of workspace/configuration; unset items stay null
    property OnConfiguration : TLSPConfigurationEvent Read FOnConfiguration Write FOnConfiguration;
    // Applies the edit of workspace/applyEdit; without handler the edit is refused
    property OnApplyEdit : TLSPApplyEditEvent Read FOnApplyEdit Write FOnApplyEdit;
  end;


implementation

{$IFDEF UNIX}
uses
  BaseUnix;
{$ENDIF}

resourcestring
  SErrNoApplyEditHandler = 'Client cannot apply edits';

// Return the process ID of this program
function CurrentProcessID : Integer;

begin
  {$IFDEF UNIX}
  Result:=fpGetPID;
  {$ELSE}
  Result:=GetProcessID;
  {$ENDIF}
end;


{ TLSPClient }

constructor TLSPClient.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FWorkspaceFolders:=TStringList.Create;
  FDocuments:=TLSPDocumentList.Create(Self);
  ClientName:='Lazarus';
end;


destructor TLSPClient.Destroy;

begin
  FreeAndNil(FDocuments);
  FreeAndNil(FWorkspaceFolders);
  inherited Destroy;
end;


function TLSPClient.GetPositionEncoding: String;

begin
  Result:=FInitResult.Capabilities.PositionEncoding;
  if Result='' then
    Result:='utf-16';
end;


procedure TLSPClient.SetState(aValue: TLSPClientState);

begin
  if FState=aValue then
    exit;
  FState:=aValue;
  if Assigned(FOnStateChange) then
    FOnStateChange(Self);
end;


procedure TLSPClient.SetWorkspaceFolders(aValue: TStrings);

begin
  FWorkspaceFolders.Assign(aValue);
end;


function TLSPClient.CreateClientCapabilities: TJSONObject;

var
  lDocFormats : TJSONArray;

  // Return a new array with the documentation formats this client renders
  function Formats : TJSONArray;

  begin
    Result:=TJSONArray(lDocFormats.Clone);
  end;

begin
  lDocFormats:=TJSONArray.Create(['markdown','plaintext']);
  try
    Result:=TJSONObject.Create([
      'general',TJSONObject.Create([
        'positionEncodings',TJSONArray.Create(['utf-8','utf-16'])
      ]),
      'offsetEncoding',TJSONArray.Create(['utf-8','utf-16']),
      'textDocument',TJSONObject.Create([
        'synchronization',TJSONObject.Create(['dynamicRegistration',False,'didSave',True,'willSave',False]),
        'completion',TJSONObject.Create([
          'completionItem',TJSONObject.Create([
            'snippetSupport',False,
            'documentationFormat',Formats,
            'insertReplaceSupport',False
          ]),
          'contextSupport',True
        ]),
        'hover',TJSONObject.Create(['contentFormat',Formats]),
        'signatureHelp',TJSONObject.Create([
          'signatureInformation',TJSONObject.Create([
            'documentationFormat',Formats,
            'parameterInformation',TJSONObject.Create(['labelOffsetSupport',True]),
            'activeParameterSupport',True
          ])
        ]),
        'declaration',TJSONObject.Create(['linkSupport',True]),
        'definition',TJSONObject.Create(['linkSupport',True]),
        'typeDefinition',TJSONObject.Create(['linkSupport',True]),
        'implementation',TJSONObject.Create(['linkSupport',True]),
        'references',TJSONObject.Create,
        'documentSymbol',TJSONObject.Create(['hierarchicalDocumentSymbolSupport',True]),
        'formatting',TJSONObject.Create,
        'rangeFormatting',TJSONObject.Create,
        'rename',TJSONObject.Create(['prepareSupport',False]),
        'codeAction',TJSONObject.Create([
          'codeActionLiteralSupport',TJSONObject.Create([
            'codeActionKind',TJSONObject.Create([
              'valueSet',TJSONArray.Create(['','quickfix','refactor','refactor.extract','refactor.inline','refactor.rewrite','source','source.organizeImports'])
            ])
          ]),
          'isPreferredSupport',True
        ]),
        'publishDiagnostics',TJSONObject.Create(['relatedInformation',False,'versionSupport',True])
      ]),
      'workspace',TJSONObject.Create([
        'applyEdit',True,
        'workspaceEdit',TJSONObject.Create(['documentChanges',True]),
        'configuration',True,
        'workspaceFolders',True
      ]),
      'window',TJSONObject.Create([
        'workDoneProgress',True,
        'showMessage',TJSONObject.Create
      ])
    ]);
  finally
    lDocFormats.Free;
  end;
end;


function TLSPClient.CreateInitializeParams: TJSONObject;

var
  lFolders : TJSONArray;
  lFolder : String;
  lOptions : TJSONData;

  // Add a workspace folder entry for aDir
  procedure AddFolder(const aDir : String);

  begin
    lFolders.Add(TJSONObject.Create([
      'uri',LSPFileNameToURI(aDir),
      'name',ExtractFileName(ExcludeTrailingPathDelimiter(aDir))
    ]));
  end;

begin
  Result:=TJSONObject.Create([
    'processId',CurrentProcessID,
    'clientInfo',TJSONObject.Create(['name',ClientName,'version',ClientVersion])
  ]);
  if FRootPath<>'' then
    begin
    Result.Add('rootUri',LSPFileNameToURI(FRootPath));
    Result.Add('rootPath',ExpandFileName(FRootPath));
    end
  else
    Result.Add('rootUri',TJSONNull.Create);
  lFolders:=TJSONArray.Create;
  Result.Add('workspaceFolders',lFolders);
  if FRootPath<>'' then
    AddFolder(FRootPath);
  for lFolder in FWorkspaceFolders do
    AddFolder(lFolder);
  if FInitializationOptions<>'' then
    begin
    lOptions:=GetJSON(FInitializationOptions);
    Result.Add('initializationOptions',lOptions);
    end;
  Result.Add('capabilities',CreateClientCapabilities);
end;


function TLSPClient.Start: TLSPInitializeCall;

var
  lParams : TJSONObject;

begin
  if not Assigned(Transport) then
    Raise ERPCClient.Create('No transport assigned');
  FInitResult:=Default(TLSPInitializeResult);
  Transport.Connected:=True;
  Result:=TLSPInitializeCall.Create(Self);
  Result.OnReply:=@InitializeReply;
  lParams:=CreateInitializeParams;
  Result.ReplaceParams(lParams);
  SetState(lcsInitializing);
  Result.Execute;
end;


procedure TLSPClient.InitializeReply(Sender: TLSPCall; const aResult: TLSPInitializeResult; const aError: TRPCError);

var
  lEmpty : TJSONObject;

begin
  if aError.IsError then
    begin
    SetState(lcsStopped);
    if Assigned(FOnInitialized) then
      FOnInitialized(Sender,aResult,aError);
    exit;
    end;
  FInitResult:=aResult;
  lEmpty:=TJSONObject.Create;
  try
    SendNotification('initialized',lEmpty);
  finally
    lEmpty.Free;
  end;
  with FInitResult.Capabilities do
    FDocuments.Activate(TextDocumentSync,OpenClose,Save,SaveIncludeText);
  SetState(lcsReady);
  if Assigned(FOnInitialized) then
    FOnInitialized(Sender,aResult,aError);
end;


function TLSPClient.Shutdown: TLSPShutdownCall;

begin
  Result:=Nil;
  if FState<>lcsReady then
    exit;
  FDocuments.Deactivate;
  Result:=TLSPShutdownCall.Create(Self);
  Result.OnReply:=@ShutdownReply;
  SetState(lcsShuttingDown);
  Result.Execute;
end;


procedure TLSPClient.ShutdownReply(Sender: TLSPCall; const aError: TRPCError);

begin
  try
    SendNotification('exit',Nil);
  except
    on E : Exception do ;
  end;
  SetState(lcsStopped);
end;


procedure TLSPClient.Stop(aTimeout: Integer);

var
  lDeadline : QWord;

begin
  if not Assigned(Transport) then
    exit;
  if FState=lcsReady then
    begin
    Shutdown;
    lDeadline:=GetTickCount64+QWord(aTimeout);
    While (FState=lcsShuttingDown) and Transport.Connected and (GetTickCount64<lDeadline) do
      begin
      CheckMessages;
      if FState=lcsShuttingDown then
        Sleep(10);
      end;
    end;
  FDocuments.Deactivate;
  Transport.Disconnect;
  AbortCalls(True);
  SetState(lcsStopped);
end;


procedure TLSPClient.ConnectionLost;

begin
  FDocuments.Deactivate;
  AbortCalls(True);
  SetState(lcsStopped);
end;


procedure TLSPClient.DoCancelRequest(aID: TRequestID);

var
  lParams : TJSONObject;

begin
  if not (Assigned(Transport) and Transport.Connected) then
    exit;
  lParams:=TJSONObject.Create(['id',aID]);
  try
    SendNotification('$/cancelRequest',lParams);
  finally
    lParams.Free;
  end;
end;


function TLSPClient.DispatchIncomingNotification(const aMethod: String; aParams: TJSONObject): Boolean;

var
  lType : Integer;
  lMsgType : TLSPMessageType;

begin
  Result:=True;
  if aMethod='textDocument/publishDiagnostics' then
    HandleDiagnostics(aParams)
  else if (aMethod='window/logMessage') or (aMethod='window/showMessage') then
    begin
    lType:=aParams.Get('type',0);
    if (lType>=Ord(Low(TLSPMessageType))) and (lType<=Ord(High(TLSPMessageType))) then
      lMsgType:=TLSPMessageType(lType)
    else
      lMsgType:=lmtNone;
    if aMethod='window/logMessage' then
      begin
      if Assigned(FOnLogMessage) then
        FOnLogMessage(Self,lMsgType,aParams.Get('message',''));
      end
    else if Assigned(FOnShowMessage) then
      FOnShowMessage(Self,lMsgType,aParams.Get('message',''));
    end
  else if aMethod='$/progress' then
    HandleProgress(aParams)
  else
    Result:=False;
  inherited DispatchIncomingNotification(aMethod,aParams);
end;


procedure TLSPClient.HandleDiagnostics(aParams: TJSONObject);

begin
  if Assigned(FOnDiagnostics) then
    FOnDiagnostics(Self,aParams.Get('uri',''),aParams.Get('version',-1),LSPDiagnosticsFromJSON(aParams.Find('diagnostics')));
end;


procedure TLSPClient.HandleProgress(aParams: TJSONObject);

var
  lValue : TJSONObject;
  lToken : TJSONData;
  lTokenStr : String;

begin
  if not Assigned(FOnProgress) then
    exit;
  lValue:=LSPGetObject(aParams,'value');
  if lValue=Nil then
    exit;
  lToken:=aParams.Find('token');
  if Assigned(lToken) then
    lTokenStr:=lToken.AsString
  else
    lTokenStr:='';
  FOnProgress(Self,lTokenStr,lValue.Get('kind',''),lValue.Get('title',''),lValue.Get('message',''),lValue.Get('percentage',-1));
end;


procedure TLSPClient.HandleConfiguration(const aID: TJSONStringType; aParams: TJSONObject);

var
  lItems,lResult : TJSONArray;
  I : Integer;

begin
  lItems:=LSPGetArray(aParams,'items');
  lResult:=TJSONArray.Create;
  if Assigned(lItems) then
    For I:=0 to lItems.Count-1 do
      lResult.Add(TJSONNull.Create);
  if Assigned(FOnConfiguration) and Assigned(lItems) then
    try
      FOnConfiguration(Self,lItems,lResult);
    except
      on E : Exception do
        RPCLog(rllError,'Exception %s in OnConfiguration: %s',[E.ClassName,E.Message]);
    end;
  SendResponse(aID,lResult);
end;


procedure TLSPClient.HandleApplyEdit(const aID: TJSONStringType; aParams: TJSONObject);

var
  lEdit : TLSPWorkspaceEdit;
  lEditJSON : TJSONObject;
  lApplied : Boolean;
  lReason : String;
  lResult : TJSONObject;

begin
  lEdit:=Default(TLSPWorkspaceEdit);
  lEditJSON:=LSPGetObject(aParams,'edit');
  if Assigned(lEditJSON) then
    lEdit.FromJSON(lEditJSON);
  lApplied:=False;
  lReason:=SErrNoApplyEditHandler;
  if Assigned(FOnApplyEdit) then
    begin
    lReason:='';
    try
      FOnApplyEdit(Self,aParams.Get('label',''),lEdit,lApplied,lReason);
    except
      on E : Exception do
        begin
        lApplied:=False;
        lReason:=E.Message;
        end;
    end;
    end;
  lResult:=TJSONObject.Create(['applied',lApplied]);
  if not lApplied and (lReason<>'') then
    lResult.Add('failureReason',lReason);
  SendResponse(aID,lResult);
end;


function TLSPClient.DispatchServerRequest(const aID: TJSONStringType; const aMethod: String; aParams: TJSONObject): Boolean;

var
  lFolders : TJSONArray;
  lFolder : String;

begin
  Result:=True;
  if aMethod='workspace/configuration' then
    HandleConfiguration(aID,aParams)
  else if aMethod='workspace/applyEdit' then
    HandleApplyEdit(aID,aParams)
  else if (aMethod='client/registerCapability') or (aMethod='client/unregisterCapability')
       or (aMethod='window/workDoneProgress/create') then
    SendResponse(aID,Nil)
  else if aMethod='window/showMessageRequest' then
    begin
    if Assigned(FOnShowMessage) then
      FOnShowMessage(Self,TLSPMessageType(aParams.Get('type',3) mod 6),aParams.Get('message',''));
    SendResponse(aID,Nil);
    end
  else if aMethod='workspace/workspaceFolders' then
    begin
    lFolders:=TJSONArray.Create;
    if FRootPath<>'' then
      lFolders.Add(TJSONObject.Create(['uri',LSPFileNameToURI(FRootPath),'name',ExtractFileName(ExcludeTrailingPathDelimiter(FRootPath))]));
    for lFolder in FWorkspaceFolders do
      lFolders.Add(TJSONObject.Create(['uri',LSPFileNameToURI(lFolder),'name',ExtractFileName(ExcludeTrailingPathDelimiter(lFolder))]));
    SendResponse(aID,lFolders);
    end
  else
    Result:=inherited DispatchServerRequest(aID,aMethod,aParams);
end;


function TLSPClient.CanSend(const aURI: String): Boolean;

begin
  Result:=FState=lcsReady;
  if Result and (aURI<>'') then
    FDocuments.Flush(aURI);
end;


function TLSPClient.TextDocumentParams(aCall: TLSPCall; const aURI: String): TJSONObject;

begin
  aCall.URI:=aURI;
  Result:=aCall.Params;
  Result.Add('textDocument',TJSONObject.Create(['uri',aURI]));
end;


function TLSPClient.PositionParams(aCall: TLSPCall; const aURI: String; const aPos: TLSPPosition): TJSONObject;

begin
  Result:=TextDocumentParams(aCall,aURI);
  Result.Add('position',aPos.ToJSON);
end;


function TLSPClient.Completion(const aURI: String; const aPos: TLSPPosition; aOnReply: TLSPCompletionEvent): TLSPCompletionCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPCompletionCall.Create(Self);
  Result.OnReply:=aOnReply;
  PositionParams(Result,aURI,aPos).Add('context',TJSONObject.Create(['triggerKind',1]));
  Result.Execute;
end;


function TLSPClient.ResolveCompletionItem(const aItem: TLSPCompletionItem; aOnReply: TLSPCompletionItemEvent): TLSPCompletionResolveCall;

var
  lItem : TJSONData;

begin
  Result:=Nil;
  if not CanSend('') then
    exit;
  lItem:=GetJSON(aItem.RawJSON);
  if not (lItem is TJSONObject) then
    begin
    lItem.Free;
    exit;
    end;
  Result:=TLSPCompletionResolveCall.Create(Self);
  Result.OnReply:=aOnReply;
  Result.ReplaceParams(TJSONObject(lItem));
  Result.Execute;
end;


function TLSPClient.Hover(const aURI: String; const aPos: TLSPPosition; aOnReply: TLSPHoverEvent): TLSPHoverCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPHoverCall.Create(Self);
  Result.OnReply:=aOnReply;
  PositionParams(Result,aURI,aPos);
  Result.Execute;
end;


function TLSPClient.Locations(aClass: TLSPLocationsCallClass; const aURI: String; const aPos: TLSPPosition; aOnReply: TLSPLocationsEvent): TLSPLocationsCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=aClass.Create(Self);
  Result.OnReply:=aOnReply;
  PositionParams(Result,aURI,aPos);
  Result.Execute;
end;


function TLSPClient.Definition(const aURI: String; const aPos: TLSPPosition; aOnReply: TLSPLocationsEvent): TLSPLocationsCall;

begin
  Result:=Locations(TLSPDefinitionCall,aURI,aPos,aOnReply);
end;


function TLSPClient.References(const aURI: String; const aPos: TLSPPosition; aIncludeDeclaration: Boolean; aOnReply: TLSPLocationsEvent): TLSPLocationsCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPReferencesCall.Create(Self);
  Result.OnReply:=aOnReply;
  PositionParams(Result,aURI,aPos).Add('context',TJSONObject.Create(['includeDeclaration',aIncludeDeclaration]));
  Result.Execute;
end;


function TLSPClient.Rename(const aURI: String; const aPos: TLSPPosition; const aNewName: String; aOnReply: TLSPWorkspaceEditEvent): TLSPRenameCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPRenameCall.Create(Self);
  Result.OnReply:=aOnReply;
  PositionParams(Result,aURI,aPos).Add('newName',aNewName);
  Result.Execute;
end;


function TLSPClient.Formatting(const aURI: String; aTabSize: Integer; aInsertSpaces: Boolean; aOnReply: TLSPTextEditsEvent): TLSPFormattingCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPFormattingCall.Create(Self);
  Result.OnReply:=aOnReply;
  TextDocumentParams(Result,aURI).Add('options',TJSONObject.Create(['tabSize',aTabSize,'insertSpaces',aInsertSpaces]));
  Result.Execute;
end;


function TLSPClient.RangeFormatting(const aURI: String; const aRange: TLSPRange; aTabSize: Integer; aInsertSpaces: Boolean;
  aOnReply: TLSPTextEditsEvent): TLSPRangeFormattingCall;

var
  lParams : TJSONObject;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPRangeFormattingCall.Create(Self);
  Result.OnReply:=aOnReply;
  lParams:=TextDocumentParams(Result,aURI);
  lParams.Add('range',aRange.ToJSON);
  lParams.Add('options',TJSONObject.Create(['tabSize',aTabSize,'insertSpaces',aInsertSpaces]));
  Result.Execute;
end;


function TLSPClient.DocumentSymbols(const aURI: String; aOnReply: TLSPDocumentSymbolsEvent): TLSPDocumentSymbolCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPDocumentSymbolCall.Create(Self);
  Result.OnReply:=aOnReply;
  TextDocumentParams(Result,aURI);
  Result.Execute;
end;


function TLSPClient.CodeActions(const aURI: String; const aRange: TLSPRange; const aDiagnostics: TLSPDiagnosticArray;
  aOnReply: TLSPCodeActionsEvent): TLSPCodeActionCall;

var
  lParams : TJSONObject;
  lDiags : TJSONArray;
  lDiag : TLSPDiagnostic;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPCodeActionCall.Create(Self);
  Result.OnReply:=aOnReply;
  lParams:=TextDocumentParams(Result,aURI);
  lParams.Add('range',aRange.ToJSON);
  lDiags:=TJSONArray.Create;
  for lDiag in aDiagnostics do
    lDiags.Add(lDiag.ToJSON);
  lParams.Add('context',TJSONObject.Create(['diagnostics',lDiags]));
  Result.Execute;
end;


function TLSPClient.SignatureHelp(const aURI: String; const aPos: TLSPPosition; aOnReply: TLSPSignatureHelpEvent): TLSPSignatureHelpCall;

begin
  Result:=Nil;
  if not CanSend(aURI) then
    exit;
  Result:=TLSPSignatureHelpCall.Create(Self);
  Result.OnReply:=aOnReply;
  PositionParams(Result,aURI,aPos);
  Result.Execute;
end;


function TLSPClient.ExecuteCommand(const aCommand: TLSPCommand; aOnReply: TLSPRawEvent): TLSPExecuteCommandCall;

var
  lArgs : TJSONData;

begin
  Result:=Nil;
  if not CanSend('') then
    exit;
  Result:=TLSPExecuteCommandCall.Create(Self);
  Result.OnReply:=aOnReply;
  Result.Params.Add('command',aCommand.Command);
  if aCommand.Arguments<>'' then
    begin
    lArgs:=GetJSON(aCommand.Arguments);
    Result.Params.Add('arguments',lArgs);
    end;
  Result.Execute;
end;


end.
