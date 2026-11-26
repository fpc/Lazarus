{
  Minimal language server for the LSP client integration tests.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
program lspmockserver;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cwstring,{$ENDIF}
  Classes, SysUtils, fpjson, jsonparser, lsp.transport;

var
  InStream, OutStream : THandleStream;
  Framer : TLSPMessageFramer;
  ShutdownReceived : Boolean = False;
  PendingConfigID : TJSONData = Nil;

// Write one framed message to stdout
procedure Send(aMsg : TJSONObject);

var
  lFrame : RawByteString;

begin
  try
    lFrame:=TLSPMessageFramer.Frame(aMsg.AsJSON);
    OutStream.WriteBuffer(lFrame[1],Length(lFrame));
  finally
    aMsg.Free;
  end;
end;


// Send a response with aResult (owned) for request aID
procedure Respond(aID : TJSONData; aResult : TJSONData);

begin
  if aResult=Nil then
    aResult:=TJSONNull.Create;
  Send(TJSONObject.Create(['jsonrpc','2.0','id',aID.Clone,'result',aResult]));
end;


// Send a notification with aParams (owned)
procedure Notify(const aMethod : String; aParams : TJSONObject);

begin
  Send(TJSONObject.Create(['jsonrpc','2.0','method',aMethod,'params',aParams]));
end;


// Publish one diagnostic for aURI whose message names the event
procedure PublishDiagnostics(const aURI : String; aVersion : Integer; const aMessage : String);

begin
  Notify('textDocument/publishDiagnostics',TJSONObject.Create([
    'uri',aURI,
    'version',aVersion,
    'diagnostics',TJSONArray.Create([TJSONObject.Create([
      'range',TJSONObject.Create([
        'start',TJSONObject.Create(['line',0,'character',0]),
        'end',TJSONObject.Create(['line',0,'character',1])
      ]),
      'severity',1,
      'message',aMessage
    ])])
  ]));
end;


// Return the result of the initialize request
function InitializeResult(aParams : TJSONObject) : TJSONObject;

var
  lEncoding : String;
  lEncodings : TJSONArray;

begin
  lEncoding:='utf-16';
  lEncodings:=aParams.FindPath('capabilities.general.positionEncodings') as TJSONArray;
  if Assigned(lEncodings) and (lEncodings.Count>0) then
    lEncoding:=lEncodings.Strings[0];
  Result:=TJSONObject.Create([
    'capabilities',TJSONObject.Create([
      'positionEncoding',lEncoding,
      'textDocumentSync',2,
      'hoverProvider',True,
      'definitionProvider',True,
      'completionProvider',TJSONObject.Create(['triggerCharacters',TJSONArray.Create(['.'])])
    ]),
    'serverInfo',TJSONObject.Create(['name','lspmockserver','version','1.0'])
  ]);
end;


// Handle one incoming message
procedure Handle(aMsg : TJSONObject);

var
  lMethod : String;
  lID : TJSONData;
  lParams : TJSONObject;
  lDoc : TJSONObject;
  lSize : Integer;

begin
  lMethod:=aMsg.Get('method','');
  lID:=aMsg.Find('id');
  lParams:=Nil;
  if aMsg.Find('params') is TJSONObject then
    lParams:=aMsg.Objects['params'];
  if lMethod='' then
    begin
    if Assigned(PendingConfigID) and Assigned(aMsg.Find('result')) then
      begin
      Respond(PendingConfigID,aMsg.Find('result').Clone);
      FreeAndNil(PendingConfigID);
      end;
    exit;
    end;
  if lMethod='initialize' then
    begin
    WriteLn(StdErr,'mock: initialize');
    Respond(lID,InitializeResult(lParams));
    end
  else if lMethod='initialized' then
    Notify('window/logMessage',TJSONObject.Create(['type',3,'message','mock ready']))
  else if lMethod='textDocument/didOpen' then
    begin
    lDoc:=lParams.Objects['textDocument'];
    PublishDiagnostics(lDoc.Get('uri',''),lDoc.Get('version',0),'opened '+IntToStr(Length(lDoc.Get('text','')))+' bytes caf'#$C3#$A9);
    end
  else if lMethod='textDocument/didChange' then
    begin
    lDoc:=lParams.Objects['textDocument'];
    PublishDiagnostics(lDoc.Get('uri',''),lDoc.Get('version',0),'changes '+IntToStr(lParams.Arrays['contentChanges'].Count));
    end
  else if lMethod='textDocument/hover' then
    Respond(lID,TJSONObject.Create(['contents',TJSONObject.Create(['kind','markdown',
      'value',Format('hover %d:%d',[lParams.Objects['position'].Get('line',0),lParams.Objects['position'].Get('character',0)])])]))
  else if lMethod='textDocument/definition' then
    Respond(lID,Nil)
  else if lMethod='test/big' then
    begin
    lSize:=lParams.Get('size',0);
    Respond(lID,TJSONString.Create(StringOfChar('x',lSize)+#$E2#$82#$AC));
    end
  else if lMethod='test/askConfig' then
    begin
    PendingConfigID:=lID.Clone;
    Send(TJSONObject.Create(['jsonrpc','2.0','id','srv-1','method','workspace/configuration',
      'params',TJSONObject.Create(['items',TJSONArray.Create([TJSONObject.Create(['section','mock'])])])]));
    end
  else if lMethod='test/stderr' then
    begin
    WriteLn(StdErr,'line one');
    WriteLn(StdErr,'line two');
    Flush(StdErr);
    Respond(lID,Nil);
    end
  else if lMethod='shutdown' then
    begin
    ShutdownReceived:=True;
    Respond(lID,Nil);
    end
  else if lMethod='exit' then
    begin
    if ShutdownReceived then
      Halt(0)
    else
      Halt(1);
    end
  else if Assigned(lID) then
    Send(TJSONObject.Create(['jsonrpc','2.0','id',lID.Clone,
      'error',TJSONObject.Create(['code',-32601,'message','Method not found: '+lMethod])]));
end;


var
  Buf : array[0..65535] of Byte;
  Count : Integer;
  Msg : TJSONStringType;
  Data : TJSONData;

begin
  InStream:=THandleStream.Create(StdInputHandle);
  OutStream:=THandleStream.Create(StdOutputHandle);
  Framer:=TLSPMessageFramer.Create;
  try
    repeat
      Count:=InStream.Read(Buf,SizeOf(Buf));
      if Count<=0 then
        break;
      Framer.Feed(Buf,Count);
      While Framer.NextMessage(Msg) do
        begin
        Data:=GetJSON(Msg);
        try
          if Data is TJSONObject then
            Handle(TJSONObject(Data));
        finally
          Data.Free;
        end;
        end;
    until False;
  finally
    Framer.Free;
    OutStream.Free;
    InStream.Free;
  end;
  if ShutdownReceived then
    Halt(0)
  else
    Halt(1);
end.
