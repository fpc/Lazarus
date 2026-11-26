{
  Integration tests: TLSPClient and TLSPProcessTransport against the lspmockserver program.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.integration.test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, jsonparser, rpc.types, rpc.clienttool,
  lsp.types, lsp.transport, lsp.client.calls, lsp.document, lsp.client;

Type
  TLSPIntegrationTest = class;

  { TLSPTestRawCall }

  TLSPTestRawCall = class(TLSPCall)
  protected
    procedure DoReply(aData : TJSONData); override;
    procedure DoError(const aError : TRPCError); override;
  end;

  { TLSPBigCall }

  TLSPBigCall = class(TLSPTestRawCall)
  public
    // test/big
    class function MethodName : string; override;
  end;

  { TLSPAskConfigCall }

  TLSPAskConfigCall = class(TLSPTestRawCall)
  public
    // test/askConfig
    class function MethodName : string; override;
  end;

  { TLSPStderrCall }

  TLSPStderrCall = class(TLSPTestRawCall)
  public
    // test/stderr
    class function MethodName : string; override;
  end;

  { TLSPIntegrationTest }

  TLSPIntegrationTest = class(TTestCase)
  private
    FClient : TLSPClient;
    FTransport : TLSPProcessTransport;
    FStderr : TStringList;
    FDiagMessage : String;
    FDiagVersion : Integer;
    FLog : String;
    FHover : String;
    FRawResult : String;
    FRawDone : Boolean;
    FDataEvents : Integer;
    procedure DoDiagnostic(Sender : TObject; const aOutput : UTF8String);
    procedure DoDiagnostics(Sender : TObject; const aURI : String; aVersion : Integer; const aDiagnostics : TLSPDiagnosticArray);
    procedure DoLog(Sender : TObject; aType : TLSPMessageType; const aMessage : String);
    procedure DoHover(Sender : TLSPCall; const aHover : TLSPHover; aFound : Boolean; const aError : TRPCError);
    procedure DoConfiguration(Sender : TObject; aItems : TJSONArray; aResult : TJSONArray);
    procedure DoDataAvailable(Sender : TObject);
    function MockServerPath : String;
    function Pump(aTimeout : Integer; const aWhat : String) : Boolean;
    procedure StartServer;
    procedure SendRaw(aCall : TLSPTestRawCall);
  public
    // Record the raw result of a test call
    procedure SetRawResult(const aResult : String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInitializeHandshake;
    procedure TestDiagnosticsAfterOpen;
    procedure TestIncrementalChange;
    procedure TestHover;
    procedure TestLargeMessage;
    procedure TestServerRequestRoundTrip;
    procedure TestStderrLines;
    procedure TestDataAvailableEvent;
    procedure TestStopExitCode;
  end;

implementation

var
  WaitCondition : Integer;

{ TLSPTestRawCall }

procedure TLSPTestRawCall.DoReply(aData: TJSONData);

begin
  if Assigned(aData) then
    TLSPIntegrationTest(Data).SetRawResult(aData.AsJSON)
  else
    TLSPIntegrationTest(Data).SetRawResult('<nil>');
end;


procedure TLSPTestRawCall.DoError(const aError: TRPCError);

begin
  TLSPIntegrationTest(Data).SetRawResult('error '+IntToStr(aError.Code)+' '+aError.Message);
end;


class function TLSPBigCall.MethodName: string;

begin
  Result:='test/big';
end;


class function TLSPAskConfigCall.MethodName: string;

begin
  Result:='test/askConfig';
end;


class function TLSPStderrCall.MethodName: string;

begin
  Result:='test/stderr';
end;


{ TLSPIntegrationTest }

function TLSPIntegrationTest.MockServerPath: String;

begin
  Result:=ExtractFilePath(ParamStr(0))+'mockserver'+PathDelim+'lspmockserver'{$IFDEF WINDOWS}+'.exe'{$ENDIF};
end;


procedure TLSPIntegrationTest.SetUp;

begin
  AssertTrue('Mock server binary exists at '+MockServerPath,FileExists(MockServerPath));
  FStderr:=TStringList.Create;
  FTransport:=TLSPProcessTransport.Create(Nil);
  FTransport.Executable:=MockServerPath;
  FTransport.StopTimeout:=2000;
  FTransport.OnDiagnostic:=@DoDiagnostic;
  FClient:=TLSPClient.Create(Nil);
  FClient.Transport:=FTransport;
  FClient.RootPath:=GetTempDir;
  FClient.OnDiagnostics:=@DoDiagnostics;
  FClient.OnLogMessage:=@DoLog;
  FClient.OnConfiguration:=@DoConfiguration;
  FDiagVersion:=-1;
end;


procedure TLSPIntegrationTest.TearDown;

begin
  if Assigned(FClient) then
    FClient.Stop;
  FreeAndNil(FClient);
  FreeAndNil(FTransport);
  FreeAndNil(FStderr);
end;


procedure TLSPIntegrationTest.DoDiagnostic(Sender: TObject; const aOutput: UTF8String);

begin
  FStderr.Add(aOutput);
end;


procedure TLSPIntegrationTest.DoDiagnostics(Sender: TObject; const aURI: String; aVersion: Integer; const aDiagnostics: TLSPDiagnosticArray);

begin
  FDiagVersion:=aVersion;
  if Length(aDiagnostics)>0 then
    FDiagMessage:=aDiagnostics[0].Message;
end;


procedure TLSPIntegrationTest.DoLog(Sender: TObject; aType: TLSPMessageType; const aMessage: String);

begin
  FLog:=aMessage;
end;


procedure TLSPIntegrationTest.DoHover(Sender: TLSPCall; const aHover: TLSPHover; aFound: Boolean; const aError: TRPCError);

begin
  FHover:=aHover.Contents.Value;
end;


procedure TLSPIntegrationTest.DoConfiguration(Sender: TObject; aItems: TJSONArray; aResult: TJSONArray);

begin
  aResult.Items[0]:=TJSONObject.Create(['answer',42]);
end;


procedure TLSPIntegrationTest.DoDataAvailable(Sender: TObject);

begin
  Inc(FDataEvents);
end;


procedure TLSPIntegrationTest.SetRawResult(const aResult: String);

begin
  FRawResult:=aResult;
  FRawDone:=True;
end;


function TLSPIntegrationTest.Pump(aTimeout: Integer; const aWhat: String): Boolean;

var
  lDeadline : QWord;

begin
  lDeadline:=GetTickCount64+QWord(aTimeout);
  repeat
    FClient.CheckMessages;
    FTransport.CheckDiagnostic;
    CheckSynchronize(5);
    case WaitCondition of
      1 : Result:=FClient.State=lcsReady;
      2 : Result:=FDiagMessage<>'';
      3 : Result:=FHover<>'';
      4 : Result:=FRawDone;
      5 : Result:=FDiagVersion=2;
      6 : Result:=FStderr.Count>=3;
      7 : Result:=FDataEvents>0;
    else
      Result:=False;
    end;
  until Result or (GetTickCount64>lDeadline);
  AssertTrue('Waiting for '+aWhat,Result);
end;


procedure TLSPIntegrationTest.StartServer;

begin
  FClient.Start;
  WaitCondition:=1;
  Pump(5000,'server ready');
end;


procedure TLSPIntegrationTest.SendRaw(aCall: TLSPTestRawCall);

begin
  FRawDone:=False;
  FRawResult:='';
  aCall.Data:=Self;
  aCall.Execute;
  WaitCondition:=4;
  Pump(10000,aCall.MethodName+' reply');
end;


procedure TLSPIntegrationTest.TestInitializeHandshake;

begin
  StartServer;
  AssertEquals('Server name','lspmockserver',FClient.InitializeResult.ServerInfo.Name);
  AssertEquals('Server accepted utf-8','utf-8',FClient.PositionEncoding);
  AssertTrue('Incremental sync',FClient.InitializeResult.Capabilities.TextDocumentSync=tdsIncremental);
  AssertTrue('Running',FTransport.Running);
end;


procedure TLSPIntegrationTest.TestDiagnosticsAfterOpen;

var
  lDoc : TLSPDocument;

begin
  StartServer;
  lDoc:=FClient.Documents.Add('file:///tmp/a.c','c');
  lDoc.Open('caf'#$C3#$A9);
  WaitCondition:=2;
  Pump(5000,'diagnostics');
  AssertEquals('Message with byte count and UTF-8 text','opened 5 bytes caf'#$C3#$A9,FDiagMessage);
  AssertEquals('Log message received','mock ready',FLog);
end;


procedure TLSPIntegrationTest.TestIncrementalChange;

var
  lDoc : TLSPDocument;

begin
  StartServer;
  lDoc:=FClient.Documents.Add('file:///tmp/a.c','c');
  lDoc.Open('ab');
  lDoc.Change(TLSPRange.Create(0,0,0,0),'x');
  lDoc.Change(TLSPRange.Create(0,1,0,1),'y');
  lDoc.Flush;
  WaitCondition:=5;
  Pump(5000,'diagnostics for version 2');
  AssertEquals('Server received both changes','changes 2',FDiagMessage);
end;


procedure TLSPIntegrationTest.TestHover;

begin
  StartServer;
  AssertNotNull('Hover sent',FClient.Hover('file:///tmp/a.c',TLSPPosition.Create(4,2),@DoHover));
  WaitCondition:=3;
  Pump(5000,'hover');
  AssertEquals('Hover text','hover 4:2',FHover);
end;


procedure TLSPIntegrationTest.TestLargeMessage;

var
  lCall : TLSPBigCall;
  lData : TJSONData;

begin
  StartServer;
  lCall:=TLSPBigCall.Create(FClient);
  lCall.Params.Add('size',2000000);
  SendRaw(lCall);
  lData:=GetJSON(FRawResult);
  try
    AssertEquals('String length in bytes',2000003,Length(lData.AsString));
    AssertEquals('Ends with euro sign',#$E2#$82#$AC,Copy(lData.AsString,2000001,3));
  finally
    lData.Free;
  end;
end;


procedure TLSPIntegrationTest.TestServerRequestRoundTrip;

begin
  StartServer;
  SendRaw(TLSPAskConfigCall.Create(FClient));
  AssertEquals('Server got the configuration answer','[{ "answer" : 42 }]',FRawResult);
end;


procedure TLSPIntegrationTest.TestStderrLines;

begin
  StartServer;
  SendRaw(TLSPStderrCall.Create(FClient));
  WaitCondition:=6;
  Pump(5000,'stderr lines');
  AssertEquals('Startup line','mock: initialize',FStderr[0]);
  AssertEquals('First line','line one',FStderr[1]);
  AssertEquals('Second line','line two',FStderr[2]);
end;


procedure TLSPIntegrationTest.TestDataAvailableEvent;

begin
  FTransport.OnDataAvailable:=@DoDataAvailable;
  FClient.Start;
  WaitCondition:=7;
  Pump(5000,'data available event');
  AssertTrue('Event queued to the main thread',FDataEvents>0);
end;


procedure TLSPIntegrationTest.TestStopExitCode;

begin
  StartServer;
  FClient.Stop;
  AssertTrue('Client stopped',FClient.State=lcsStopped);
  AssertFalse('Transport disconnected',FTransport.Connected);
  AssertEquals('Server exited cleanly after shutdown and exit',0,FTransport.ExitCode);
end;


initialization
  RegisterTest(TLSPIntegrationTest);
end.
