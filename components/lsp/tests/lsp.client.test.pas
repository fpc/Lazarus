{
  Tests for TLSPClient and document synchronization over an in-memory transport.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.client.test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, jsonparser, rpc.types, rpc.clienttool,
  lsp.types, lsp.client.calls, lsp.document, lsp.client;

Type

  { TLSPMemoryTransport }

  TLSPMemoryTransport = class(TRPCClientCustomTransport)
  private
    FIncoming : TStringList;
    FSent : TStringList;
  protected
    procedure DoConnect; override;
    procedure DoDisconnect; override;
    procedure DoSendMessage(J: TJSONStringType); override;
    function DoGetMessage(out J: TJSONStringType): Boolean; override;
  public
    constructor Create(aOwner: TComponent); override;
    destructor Destroy; override;
    // Add a message the client receives on the next CheckMessages
    procedure Queue(const aMessage: string);
    // Return sent message aIndex as a JSON object; the caller frees it
    function SentObject(aIndex: Integer): TJSONObject;
    // Index of the last sent message with method aMethod, -1 if none
    function IndexOfMethod(const aMethod: string): Integer;
    // Messages sent by the client
    property Sent : TStringList Read FSent;
  end;

  { TLSPClientTest }

  TLSPClientTest = class(TTestCase)
  private
    FClient : TLSPClient;
    FTransport : TLSPMemoryTransport;
    FDiagURI : String;
    FDiagVersion : Integer;
    FDiagCount : Integer;
    FHoverFound : Boolean;
    FHoverText : String;
    FHoverCalls : Integer;
    FLastError : TRPCError;
    FLocations : TLSPLocationArray;
    FInitCalls : Integer;
    FLogText : String;
    FDocText : String;
    procedure DoDiagnostics(Sender: TObject; const aURI: String; aVersion: Integer; const aDiagnostics: TLSPDiagnosticArray);
    procedure DoHover(Sender: TLSPCall; const aHover: TLSPHover; aFound: Boolean; const aError: TRPCError);
    procedure DoLocations(Sender: TLSPCall; const aLocations: TLSPLocationArray; const aError: TRPCError);
    procedure DoInitialized(Sender: TLSPCall; const aResult: TLSPInitializeResult; const aError: TRPCError);
    procedure DoLog(Sender: TObject; aType: TLSPMessageType; const aMessage: String);
    procedure DoConfiguration(Sender: TObject; aItems: TJSONArray; aResult: TJSONArray);
    procedure DoApplyEdit(Sender: TObject; const aLabel: String; const aEdit: TLSPWorkspaceEdit; var aApplied: Boolean; var aFailureReason: String);
    procedure DoGetText(Sender: TLSPDocument; out aText: String);
    function LastID : Int64;
    procedure StartAndReply(const aCapabilities: String);
    function SentMethodParams(const aMethod: String): TJSONObject;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInitializeRequest;
    procedure TestInitializedAfterReply;
    procedure TestInitializeError;
    procedure TestPositionEncoding;
    procedure TestRequestBeforeReadyReturnsNil;
    procedure TestHover;
    procedure TestHoverNull;
    procedure TestDefinitionLinks;
    procedure TestCancelSendsCancelRequest;
    procedure TestTimeoutSendsCancelRequest;
    procedure TestDiagnostics;
    procedure TestLogMessage;
    procedure TestConfiguration;
    procedure TestApplyEdit;
    procedure TestApplyEditWithoutHandler;
    procedure TestRegisterCapability;
    procedure TestShutdownSendsExit;
    procedure TestDocumentOpenBeforeReady;
    procedure TestIncrementalChanges;
    procedure TestFullSync;
    procedure TestRequestFlushesChanges;
    procedure TestSaveIncludesText;
    procedure TestCloseDocument;
  end;

implementation

{ TLSPMemoryTransport }

procedure TLSPMemoryTransport.DoConnect;

begin
end;


procedure TLSPMemoryTransport.DoDisconnect;

begin
end;


procedure TLSPMemoryTransport.DoSendMessage(J: TJSONStringType);

begin
  FSent.Add(J);
end;


function TLSPMemoryTransport.DoGetMessage(out J: TJSONStringType): Boolean;

begin
  Result:=FIncoming.Count>0;
  if Result then
    begin
    J:=FIncoming[0];
    FIncoming.Delete(0);
    end
  else
    J:='';
end;


constructor TLSPMemoryTransport.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FIncoming:=TStringList.Create;
  FSent:=TStringList.Create;
end;


destructor TLSPMemoryTransport.Destroy;

begin
  inherited Destroy;
  FreeAndNil(FIncoming);
  FreeAndNil(FSent);
end;


procedure TLSPMemoryTransport.Queue(const aMessage: string);

begin
  FIncoming.Add(aMessage);
end;


function TLSPMemoryTransport.SentObject(aIndex: Integer): TJSONObject;

begin
  Result:=GetJSON(FSent[aIndex]) as TJSONObject;
end;


function TLSPMemoryTransport.IndexOfMethod(const aMethod: string): Integer;

var
  lObj : TJSONObject;

begin
  Result:=FSent.Count-1;
  While Result>=0 do
    begin
    lObj:=SentObject(Result);
    try
      if lObj.Get('method','')=aMethod then
        exit;
    finally
      lObj.Free;
    end;
    Dec(Result);
    end;
end;


{ TLSPClientTest }

procedure TLSPClientTest.SetUp;

begin
  FClient:=TLSPClient.Create(Nil);
  FTransport:=TLSPMemoryTransport.Create(Nil);
  FClient.Transport:=FTransport;
  FClient.RootPath:=GetTempDir;
  FClient.OnDiagnostics:=@DoDiagnostics;
  FClient.OnInitialized:=@DoInitialized;
  FClient.OnLogMessage:=@DoLog;
  FDiagCount:=0;
  FHoverCalls:=0;
  FInitCalls:=0;
  FDocText:='int main() {}';
end;


procedure TLSPClientTest.TearDown;

begin
  FreeAndNil(FClient);
  FreeAndNil(FTransport);
end;


procedure TLSPClientTest.DoDiagnostics(Sender: TObject; const aURI: String; aVersion: Integer; const aDiagnostics: TLSPDiagnosticArray);

begin
  FDiagURI:=aURI;
  FDiagVersion:=aVersion;
  FDiagCount:=Length(aDiagnostics);
end;


procedure TLSPClientTest.DoHover(Sender: TLSPCall; const aHover: TLSPHover; aFound: Boolean; const aError: TRPCError);

begin
  Inc(FHoverCalls);
  FHoverFound:=aFound;
  FHoverText:=aHover.Contents.Value;
  FLastError:=aError;
end;


procedure TLSPClientTest.DoLocations(Sender: TLSPCall; const aLocations: TLSPLocationArray; const aError: TRPCError);

begin
  FLocations:=aLocations;
  FLastError:=aError;
end;


procedure TLSPClientTest.DoInitialized(Sender: TLSPCall; const aResult: TLSPInitializeResult; const aError: TRPCError);

begin
  Inc(FInitCalls);
  FLastError:=aError;
end;


procedure TLSPClientTest.DoLog(Sender: TObject; aType: TLSPMessageType; const aMessage: String);

begin
  FLogText:=IntToStr(Ord(aType))+':'+aMessage;
end;


procedure TLSPClientTest.DoConfiguration(Sender: TObject; aItems: TJSONArray; aResult: TJSONArray);

begin
  if TJSONObject(aItems[0]).Get('section','')='clangd' then
    aResult.Items[0]:=TJSONObject.Create(['fallbackFlags',TJSONArray.Create(['-std=c11'])]);
end;


procedure TLSPClientTest.DoApplyEdit(Sender: TObject; const aLabel: String; const aEdit: TLSPWorkspaceEdit; var aApplied: Boolean;
  var aFailureReason: String);

begin
  aApplied:=(aLabel='rename') and (Length(aEdit.DocumentEdits)=1);
end;


procedure TLSPClientTest.DoGetText(Sender: TLSPDocument; out aText: String);

begin
  aText:=FDocText;
end;


function TLSPClientTest.LastID: Int64;

var
  lObj : TJSONObject;

begin
  lObj:=FTransport.SentObject(FTransport.Sent.Count-1);
  try
    Result:=lObj.Get('id',Int64(0));
  finally
    lObj.Free;
  end;
end;


procedure TLSPClientTest.StartAndReply(const aCapabilities: String);

begin
  FClient.Start;
  FTransport.Queue(Format('{"jsonrpc":"2.0","id":%d,"result":{"capabilities":%s,"serverInfo":{"name":"mock","version":"1"}}}',[LastID,aCapabilities]));
  FClient.CheckMessages;
end;


function TLSPClientTest.SentMethodParams(const aMethod: String): TJSONObject;

var
  lIdx : Integer;
  lObj : TJSONObject;

begin
  lIdx:=FTransport.IndexOfMethod(aMethod);
  AssertTrue('Method '+aMethod+' was sent',lIdx>=0);
  lObj:=FTransport.SentObject(lIdx);
  try
    Result:=TJSONObject(lObj.Objects['params'].Clone);
  finally
    lObj.Free;
  end;
end;


procedure TLSPClientTest.TestInitializeRequest;

var
  lParams : TJSONObject;

begin
  FClient.Start;
  AssertTrue('State initializing',FClient.State=lcsInitializing);
  lParams:=SentMethodParams('initialize');
  try
    AssertTrue('Has processId',lParams.Find('processId')<>Nil);
    AssertTrue('Root URI is a file URI',Pos('file://',lParams.Get('rootUri',''))=1);
    AssertEquals('One workspace folder',1,lParams.Arrays['workspaceFolders'].Count);
    AssertEquals('Offers utf-8 first','utf-8',lParams.Objects['capabilities'].Objects['general'].Arrays['positionEncodings'].Strings[0]);
    AssertTrue('Hierarchical symbols',lParams.Objects['capabilities'].Objects['textDocument'].Objects['documentSymbol'].Get('hierarchicalDocumentSymbolSupport',False));
  finally
    lParams.Free;
  end;
end;


procedure TLSPClientTest.TestInitializedAfterReply;

var
  lParams : TJSONObject;

begin
  StartAndReply('{"textDocumentSync":2,"hoverProvider":true}');
  AssertTrue('State ready',FClient.State=lcsReady);
  AssertEquals('OnInitialized fired once',1,FInitCalls);
  AssertEquals('Server name','mock',FClient.InitializeResult.ServerInfo.Name);
  AssertTrue('Hover capability',FClient.InitializeResult.Capabilities.Hover);
  lParams:=SentMethodParams('initialized');
  lParams.Free;
end;


procedure TLSPClientTest.TestInitializeError;

begin
  FClient.Start;
  FTransport.Queue(Format('{"jsonrpc":"2.0","id":%d,"error":{"code":-32603,"message":"boom"}}',[LastID]));
  FClient.CheckMessages;
  AssertTrue('State stopped',FClient.State=lcsStopped);
  AssertEquals('OnInitialized fired',1,FInitCalls);
  AssertEquals('Error passed',-32603,FLastError.Code);
  AssertEquals('No initialized notification',-1,FTransport.IndexOfMethod('initialized'));
end;


procedure TLSPClientTest.TestPositionEncoding;

begin
  StartAndReply('{}');
  AssertEquals('Default encoding','utf-16',FClient.PositionEncoding);
  FClient.Free;
  FClient:=TLSPClient.Create(Nil);
  FClient.Transport:=FTransport;
  StartAndReply('{"positionEncoding":"utf-8"}');
  AssertEquals('Negotiated encoding','utf-8',FClient.PositionEncoding);
end;


procedure TLSPClientTest.TestRequestBeforeReadyReturnsNil;

begin
  FClient.Start;
  AssertNull('No hover call before ready',FClient.Hover('file:///a.c',TLSPPosition.Create(0,0),@DoHover));
end;


procedure TLSPClientTest.TestHover;

var
  lCall : TLSPHoverCall;
  lParams : TJSONObject;

begin
  StartAndReply('{"hoverProvider":true}');
  lCall:=FClient.Hover('file:///a.c',TLSPPosition.Create(3,7),@DoHover);
  AssertNotNull('Hover call created',lCall);
  AssertEquals('Call knows its document','file:///a.c',lCall.URI);
  lParams:=SentMethodParams('textDocument/hover');
  try
    AssertEquals('Line',3,lParams.Objects['position'].Get('line',0));
    AssertEquals('Character',7,lParams.Objects['position'].Get('character',0));
    AssertEquals('URI','file:///a.c',lParams.Objects['textDocument'].Get('uri',''));
  finally
    lParams.Free;
  end;
  FTransport.Queue(Format('{"jsonrpc":"2.0","id":%d,"result":{"contents":{"kind":"markdown","value":"int x"}}}',[LastID]));
  FClient.CheckMessages;
  AssertEquals('Reply event fired',1,FHoverCalls);
  AssertTrue('Found',FHoverFound);
  AssertEquals('Text','int x',FHoverText);
end;


procedure TLSPClientTest.TestHoverNull;

begin
  StartAndReply('{"hoverProvider":true}');
  FClient.Hover('file:///a.c',TLSPPosition.Create(0,0),@DoHover);
  FTransport.Queue(Format('{"jsonrpc":"2.0","id":%d,"result":null}',[LastID]));
  FClient.CheckMessages;
  AssertEquals('Reply event fired',1,FHoverCalls);
  AssertFalse('Not found',FHoverFound);
  AssertTrue('No error',FLastError.IsSuccess);
end;


procedure TLSPClientTest.TestDefinitionLinks;

begin
  StartAndReply('{"definitionProvider":true}');
  FClient.Definition('file:///a.c',TLSPPosition.Create(1,1),@DoLocations);
  FTransport.Queue(Format('{"jsonrpc":"2.0","id":%d,"result":[{"targetUri":"file:///b.h",'+
    '"targetRange":{"start":{"line":0,"character":0},"end":{"line":5,"character":0}},'+
    '"targetSelectionRange":{"start":{"line":2,"character":4},"end":{"line":2,"character":7}}}]}',[LastID]));
  FClient.CheckMessages;
  AssertEquals('One location',1,Length(FLocations));
  AssertEquals('Target URI','file:///b.h',FLocations[0].URI);
  AssertEquals('Selection line',2,FLocations[0].Range.StartPos.Line);
end;


procedure TLSPClientTest.TestCancelSendsCancelRequest;

var
  lCall : TLSPHoverCall;
  lID : Int64;
  lParams : TJSONObject;

begin
  StartAndReply('{"hoverProvider":true}');
  lCall:=FClient.Hover('file:///a.c',TLSPPosition.Create(0,0),@DoHover);
  lID:=LastID;
  AssertTrue('Cancelled',FClient.CancelCall(lCall));
  AssertEquals('Reply event fired with error',RPCErrRequestCancelled,FLastError.Code);
  lParams:=SentMethodParams('$/cancelRequest');
  try
    AssertEquals('Cancelled id',lID,lParams.Get('id',Int64(0)));
  finally
    lParams.Free;
  end;
end;


procedure TLSPClientTest.TestTimeoutSendsCancelRequest;

var
  lCall : TLSPHoverCall;

begin
  StartAndReply('{"hoverProvider":true}');
  lCall:=FClient.Hover('file:///a.c',TLSPPosition.Create(0,0),@DoHover);
  AssertNotNull('Hover call created',lCall);
  FClient.DefaultTimeout:=0;
  lCall.Timeout:=-1;
  FClient.CheckMessages;
  AssertEquals('No timeout without deadline',-1,FTransport.IndexOfMethod('$/cancelRequest'));
  FClient.DefaultTimeout:=1;
  FClient.Hover('file:///a.c',TLSPPosition.Create(0,0),@DoHover);
  Sleep(20);
  FClient.CheckMessages;
  AssertEquals('Timeout reported',RPCErrRequestTimeout,FLastError.Code);
  AssertTrue('Cancel request sent',FTransport.IndexOfMethod('$/cancelRequest')>=0);
end;


procedure TLSPClientTest.TestDiagnostics;

begin
  StartAndReply('{}');
  FTransport.Queue('{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"file:///a.c","version":3,'+
    '"diagnostics":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":1}},"severity":1,"message":"x"},'+
    '{"range":{"start":{"line":1,"character":0},"end":{"line":1,"character":1}},"severity":2,"message":"y"}]}}');
  FClient.CheckMessages;
  AssertEquals('URI','file:///a.c',FDiagURI);
  AssertEquals('Version',3,FDiagVersion);
  AssertEquals('Count',2,FDiagCount);
end;


procedure TLSPClientTest.TestLogMessage;

begin
  StartAndReply('{}');
  FTransport.Queue('{"jsonrpc":"2.0","method":"window/logMessage","params":{"type":3,"message":"indexing"}}');
  FClient.CheckMessages;
  AssertEquals('Log type and text','3:indexing',FLogText);
end;


procedure TLSPClientTest.TestConfiguration;

var
  lReply : TJSONObject;
  lResult : TJSONArray;

begin
  FClient.OnConfiguration:=@DoConfiguration;
  StartAndReply('{}');
  FTransport.Queue('{"jsonrpc":"2.0","id":"cfg1","method":"workspace/configuration","params":{"items":[{"section":"clangd"},{"section":"other"}]}}');
  FClient.CheckMessages;
  lReply:=FTransport.SentObject(FTransport.Sent.Count-1);
  try
    AssertEquals('String id echoed','cfg1',lReply.Get('id',''));
    lResult:=lReply.Arrays['result'];
    AssertEquals('One entry per item',2,lResult.Count);
    AssertTrue('First filled by handler',lResult[0] is TJSONObject);
    AssertTrue('Second stays null',lResult[1].JSONType=jtNull);
  finally
    lReply.Free;
  end;
end;


procedure TLSPClientTest.TestApplyEdit;

var
  lReply : TJSONObject;

begin
  FClient.OnApplyEdit:=@DoApplyEdit;
  StartAndReply('{}');
  FTransport.Queue('{"jsonrpc":"2.0","id":5,"method":"workspace/applyEdit","params":{"label":"rename","edit":{"changes":{"file:///a.c":[]}}}}');
  FClient.CheckMessages;
  lReply:=FTransport.SentObject(FTransport.Sent.Count-1);
  try
    AssertTrue('Applied',lReply.Objects['result'].Get('applied',False));
  finally
    lReply.Free;
  end;
end;


procedure TLSPClientTest.TestApplyEditWithoutHandler;

var
  lReply : TJSONObject;

begin
  StartAndReply('{}');
  FTransport.Queue('{"jsonrpc":"2.0","id":6,"method":"workspace/applyEdit","params":{"edit":{"changes":{}}}}');
  FClient.CheckMessages;
  lReply:=FTransport.SentObject(FTransport.Sent.Count-1);
  try
    AssertFalse('Not applied',lReply.Objects['result'].Get('applied',True));
    AssertTrue('Failure reason given',lReply.Objects['result'].Get('failureReason','')<>'');
  finally
    lReply.Free;
  end;
end;


procedure TLSPClientTest.TestRegisterCapability;

var
  lReply : TJSONObject;

begin
  StartAndReply('{}');
  FTransport.Queue('{"jsonrpc":"2.0","id":7,"method":"client/registerCapability","params":{"registrations":[]}}');
  FClient.CheckMessages;
  lReply:=FTransport.SentObject(FTransport.Sent.Count-1);
  try
    AssertTrue('Null result',lReply.Find('result').JSONType=jtNull);
    AssertNull('No error',lReply.Find('error'));
  finally
    lReply.Free;
  end;
end;


procedure TLSPClientTest.TestShutdownSendsExit;

begin
  StartAndReply('{}');
  AssertNotNull('Shutdown call',FClient.Shutdown);
  AssertTrue('Shutting down',FClient.State=lcsShuttingDown);
  FTransport.Queue(Format('{"jsonrpc":"2.0","id":%d,"result":null}',[LastID]));
  FClient.CheckMessages;
  AssertTrue('Exit sent',FTransport.IndexOfMethod('exit')>=0);
  AssertTrue('Stopped',FClient.State=lcsStopped);
end;


procedure TLSPClientTest.TestDocumentOpenBeforeReady;

var
  lDoc : TLSPDocument;
  lParams : TJSONObject;

begin
  FClient.Start;
  lDoc:=FClient.Documents.Add('file:///a.c','c');
  lDoc.Open('int x;');
  AssertFalse('Not open before ready',lDoc.IsOpen);
  AssertEquals('No didOpen before ready',-1,FTransport.IndexOfMethod('textDocument/didOpen'));
  FTransport.Queue(Format('{"jsonrpc":"2.0","id":%d,"result":{"capabilities":{"textDocumentSync":2}}}',[1]));
  FClient.CheckMessages;
  AssertTrue('Open after ready',lDoc.IsOpen);
  lParams:=SentMethodParams('textDocument/didOpen');
  try
    AssertEquals('Language','c',lParams.Objects['textDocument'].Get('languageId',''));
    AssertEquals('Text','int x;',lParams.Objects['textDocument'].Get('text',''));
    AssertEquals('Version',1,lParams.Objects['textDocument'].Get('version',0));
  finally
    lParams.Free;
  end;
end;


procedure TLSPClientTest.TestIncrementalChanges;

var
  lDoc : TLSPDocument;
  lParams : TJSONObject;
  lChanges : TJSONArray;

begin
  StartAndReply('{"textDocumentSync":2}');
  lDoc:=FClient.Documents.Add('file:///a.c','c');
  lDoc.Open('ab');
  lDoc.Change(TLSPRange.Create(0,1,0,1),'X');
  lDoc.Change(TLSPRange.Create(0,0,0,1),'');
  AssertTrue('Pending changes',lDoc.HasPendingChanges);
  AssertEquals('Nothing sent before flush',-1,FTransport.IndexOfMethod('textDocument/didChange'));
  lDoc.Flush;
  AssertFalse('No pending changes',lDoc.HasPendingChanges);
  lParams:=SentMethodParams('textDocument/didChange');
  try
    AssertEquals('Version incremented',2,lParams.Objects['textDocument'].Get('version',0));
    lChanges:=lParams.Arrays['contentChanges'];
    AssertEquals('Two changes in order',2,lChanges.Count);
    AssertEquals('First change text','X',TJSONObject(lChanges[0]).Get('text',''));
    AssertEquals('Second change start',0,TJSONObject(lChanges[1]).Objects['range'].Objects['start'].Get('character',-1));
  finally
    lParams.Free;
  end;
end;


procedure TLSPClientTest.TestFullSync;

var
  lDoc : TLSPDocument;
  lParams : TJSONObject;
  lChanges : TJSONArray;

begin
  StartAndReply('{"textDocumentSync":1}');
  lDoc:=FClient.Documents.Add('file:///a.c','c');
  lDoc.OnGetText:=@DoGetText;
  lDoc.Open('');
  FDocText:='int y;';
  lDoc.Change(TLSPRange.Create(0,0,0,0),'ignored');
  lDoc.Flush;
  lParams:=SentMethodParams('textDocument/didChange');
  try
    lChanges:=lParams.Arrays['contentChanges'];
    AssertEquals('One full change',1,lChanges.Count);
    AssertNull('No range',TJSONObject(lChanges[0]).Find('range'));
    AssertEquals('Current text','int y;',TJSONObject(lChanges[0]).Get('text',''));
  finally
    lParams.Free;
  end;
end;


procedure TLSPClientTest.TestRequestFlushesChanges;

var
  lDoc : TLSPDocument;
  lChangeIdx,lHoverIdx : Integer;

begin
  StartAndReply('{"textDocumentSync":2,"hoverProvider":true}');
  lDoc:=FClient.Documents.Add('file:///a.c','c');
  lDoc.Open('ab');
  lDoc.Change(TLSPRange.Create(0,0,0,0),'Z');
  FClient.Hover('file:///a.c',TLSPPosition.Create(0,1),@DoHover);
  lChangeIdx:=FTransport.IndexOfMethod('textDocument/didChange');
  lHoverIdx:=FTransport.IndexOfMethod('textDocument/hover');
  AssertTrue('didChange sent',lChangeIdx>=0);
  AssertTrue('didChange sent before hover',lChangeIdx<lHoverIdx);
end;


procedure TLSPClientTest.TestSaveIncludesText;

var
  lDoc : TLSPDocument;
  lParams : TJSONObject;

begin
  StartAndReply('{"textDocumentSync":{"openClose":true,"change":2,"save":{"includeText":true}}}');
  lDoc:=FClient.Documents.Add('file:///a.c','c');
  lDoc.OnGetText:=@DoGetText;
  lDoc.Open('');
  lDoc.Save;
  lParams:=SentMethodParams('textDocument/didSave');
  try
    AssertEquals('Text included','int main() {}',lParams.Get('text',''));
  finally
    lParams.Free;
  end;
end;


procedure TLSPClientTest.TestCloseDocument;

var
  lDoc : TLSPDocument;

begin
  StartAndReply('{"textDocumentSync":2}');
  lDoc:=FClient.Documents.Add('file:///a.c','c');
  lDoc.Open('x');
  FClient.Documents.Remove('file:///a.c');
  AssertTrue('didClose sent',FTransport.IndexOfMethod('textDocument/didClose')>=0);
  AssertNull('Document removed',FClient.Documents.Find('file:///a.c'));
end;


initialization
  RegisterTest(TLSPClientTest);
end.
