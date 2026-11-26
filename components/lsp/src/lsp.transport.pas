{
  Language Server Protocol transport: Content-Length framing over a child process.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.transport;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, SyncObjs, Pipes, Process, Generics.Collections, fpjson, rpc.clienttool, rpc.client.process;

Type
  ELSPFraming = class(Exception);
  TLSPStringQueue = specialize TQueue<UTF8String>;

  { TLSPMessageFramer }

  // Splits a byte stream into Content-Length framed messages.
  TLSPMessageFramer = class
  private
    FBuffer : TBytes;
    FCount : Integer;
    FStart : Integer;
    FMaxHeaderSize: Integer;
    function FindHeaderEnd: Integer;
    function ParseContentLength(aHeaderEnd: Integer): Integer;
    procedure Compact;
  public
    constructor Create;
    // Append aCount bytes of received data
    procedure Feed(const aData; aCount: Integer);
    // Extract the next complete message body; False if none is complete yet
    function NextMessage(out aMessage: TJSONStringType): Boolean;
    // Discard all buffered data
    procedure Clear;
    // Number of buffered bytes not yet returned as a message
    function Pending: Integer;
    // Return the header and body bytes for a message body
    class function Frame(const aBody: TJSONStringType): RawByteString;
    // Header block size limit; larger header blocks raise ELSPFraming
    property MaxHeaderSize : Integer Read FMaxHeaderSize Write FMaxHeaderSize;
  end;

  TLSPProcessTransport = class;

  { TLSPPipeReader }

  TLSPPipeReader = class(TThread)
  private
    FStream : TInputPipeStream;
    FOwner : TLSPProcessTransport;
    FIsStdErr : Boolean;
  protected
    procedure Execute; override;
  public
    // Create a started reader that passes data from aStream to aOwner
    constructor Create(aOwner: TLSPProcessTransport; aStream: TInputPipeStream; aIsStdErr: Boolean);
  end;

  { TLSPProcessTransport }

  // Runs a language server and exchanges Content-Length framed messages over its stdin/stdout.
  // Background threads drain stdout and stderr; messages are fetched with the polling API.
  TLSPProcessTransport = class(TRPCClientProcessTransport)
  private
    FLock : TCriticalSection;
    FWriteLock : TCriticalSection;
    FFramer : TLSPMessageFramer;
    FMessages : TLSPStringQueue;
    FDiagnostics : TLSPStringQueue;
    FErrLine : UTF8String;
    FStdOutReader : TLSPPipeReader;
    FStdErrReader : TLSPPipeReader;
    FNotifyPending : Boolean;
    FOnDataAvailable: TNotifyEvent;
    FFramingError: String;
    FEndOfOutput : Boolean;
    procedure StopReaders;
    procedure DoDataAvailable;
  protected
    procedure HandleStdOut(const aData; aCount: Integer; aThread: TThread);
    procedure HandleStdErr(const aData; aCount: Integer);
    procedure HandleEndOfStream(aIsStdErr: Boolean);
    procedure StartProcess(aProcess: TProcess); override;
    procedure StopProcess(aProcess: TProcess); override;
    function DoGetMessage(out J: TJSONStringType): Boolean; override;
    procedure DoSendMessage(J: TJSONStringType); override;
    function DoCheckDiagnostic(out aMsg: UTF8String): Boolean; override;
    procedure DoCloseSendChannel; override;
  public
    constructor Create(aOwner: TComponent); override;
    destructor Destroy; override;
    // True when the server closed its standard output
    property EndOfOutput : Boolean Read FEndOfOutput;
    // Description of the last framing error, empty if none
    property FramingError : String Read FFramingError;
  published
    // Queued to the main thread when new messages or diagnostics arrive
    property OnDataAvailable : TNotifyEvent Read FOnDataAvailable Write FOnDataAvailable;
  end;


implementation

{$IFDEF UNIX}
uses
  BaseUnix;
{$ENDIF}

resourcestring
  SErrHeaderTooLarge = 'LSP header block exceeds %d bytes';
  SErrNoContentLength = 'LSP header block without valid Content-Length: %s';

const
  DefaultMaxHeaderSize = 8192;
  ReadBufferSize = 65536;
  KillTimeout = 2000;

{$IFDEF UNIX}
var
  SigPipeIgnored : Boolean = False;

// Make writes to a closed pipe fail with an error instead of terminating the program
procedure IgnoreSigPipe;

begin
  if SigPipeIgnored then
    exit;
  fpSignal(SIGPIPE,SignalHandler(SIG_IGN));
  SigPipeIgnored:=True;
end;
{$ENDIF}


{ TLSPMessageFramer }

constructor TLSPMessageFramer.Create;

begin
  FMaxHeaderSize:=DefaultMaxHeaderSize;
end;


procedure TLSPMessageFramer.Feed(const aData; aCount: Integer);

begin
  if aCount<=0 then
    exit;
  if FCount+aCount>Length(FBuffer) then
    begin
    Compact;
    if FCount+aCount>Length(FBuffer) then
      SetLength(FBuffer,(FCount+aCount)*2);
    end;
  Move(aData,FBuffer[FCount],aCount);
  Inc(FCount,aCount);
end;


procedure TLSPMessageFramer.Compact;

begin
  if FStart=0 then
    exit;
  if FCount>FStart then
    Move(FBuffer[FStart],FBuffer[0],FCount-FStart);
  Dec(FCount,FStart);
  FStart:=0;
end;


function TLSPMessageFramer.FindHeaderEnd: Integer;

var
  I : Integer;

begin
  Result:=-1;
  I:=FStart;
  While (I+3<FCount) do
    begin
    if (FBuffer[I]=13) and (FBuffer[I+1]=10) and (FBuffer[I+2]=13) and (FBuffer[I+3]=10) then
      Exit(I);
    Inc(I);
    end;
end;


function TLSPMessageFramer.ParseContentLength(aHeaderEnd: Integer): Integer;

var
  lHeaders : AnsiString;
  lLines : TStringArray;
  lLine,lName : AnsiString;
  P : Integer;

begin
  Result:=-1;
  SetLength(lHeaders,aHeaderEnd-FStart);
  if Length(lHeaders)>0 then
    Move(FBuffer[FStart],lHeaders[1],Length(lHeaders));
  lLines:=lHeaders.Split([#13#10]);
  for lLine in lLines do
    begin
    P:=Pos(':',lLine);
    if P=0 then
      continue;
    lName:=LowerCase(Trim(Copy(lLine,1,P-1)));
    if lName='content-length' then
      Result:=StrToIntDef(Trim(Copy(lLine,P+1,Length(lLine)-P)),-1);
    end;
  if Result<0 then
    begin
    FStart:=aHeaderEnd+4;
    Raise ELSPFraming.CreateFmt(SErrNoContentLength,[lHeaders]);
    end;
end;


function TLSPMessageFramer.NextMessage(out aMessage: TJSONStringType): Boolean;

var
  lHeaderEnd,lLen,lBodyStart : Integer;

begin
  aMessage:='';
  Result:=False;
  lHeaderEnd:=FindHeaderEnd;
  if lHeaderEnd<0 then
    begin
    if (FCount-FStart)>FMaxHeaderSize then
      begin
      FStart:=FCount;
      Raise ELSPFraming.CreateFmt(SErrHeaderTooLarge,[FMaxHeaderSize]);
      end;
    exit;
    end;
  lLen:=ParseContentLength(lHeaderEnd);
  lBodyStart:=lHeaderEnd+4;
  if FCount-lBodyStart<lLen then
    exit;
  SetLength(aMessage,lLen);
  if lLen>0 then
    Move(FBuffer[lBodyStart],aMessage[1],lLen);
  FStart:=lBodyStart+lLen;
  if FStart=FCount then
    begin
    FStart:=0;
    FCount:=0;
    end;
  Result:=True;
end;


procedure TLSPMessageFramer.Clear;

begin
  FStart:=0;
  FCount:=0;
end;


function TLSPMessageFramer.Pending: Integer;

begin
  Result:=FCount-FStart;
end;


class function TLSPMessageFramer.Frame(const aBody: TJSONStringType): RawByteString;

var
  lHeader : RawByteString;

begin
  lHeader:='Content-Length: '+IntToStr(Length(aBody))+#13#10#13#10;
  SetLength(Result,Length(lHeader)+Length(aBody));
  Move(lHeader[1],Result[1],Length(lHeader));
  if Length(aBody)>0 then
    Move(aBody[1],Result[Length(lHeader)+1],Length(aBody));
end;


{ TLSPPipeReader }

constructor TLSPPipeReader.Create(aOwner: TLSPProcessTransport; aStream: TInputPipeStream; aIsStdErr: Boolean);

begin
  FOwner:=aOwner;
  FStream:=aStream;
  FIsStdErr:=aIsStdErr;
  FreeOnTerminate:=False;
  inherited Create(False);
end;


procedure TLSPPipeReader.Execute;

var
  lBuf : array[0..ReadBufferSize-1] of Byte;
  lCount : Integer;

begin
  lBuf[0]:=0;
  try
    repeat
      lCount:=FStream.Read(lBuf,SizeOf(lBuf));
      if lCount>0 then
        if FIsStdErr then
          FOwner.HandleStdErr(lBuf,lCount)
        else
          FOwner.HandleStdOut(lBuf,lCount,Self);
    until (lCount<=0) or Terminated;
  except
    on E : Exception do ;
  end;
  FOwner.HandleEndOfStream(FIsStdErr);
end;


{ TLSPProcessTransport }

constructor TLSPProcessTransport.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FLock:=TCriticalSection.Create;
  FWriteLock:=TCriticalSection.Create;
  FFramer:=TLSPMessageFramer.Create;
  FMessages:=TLSPStringQueue.Create;
  FDiagnostics:=TLSPStringQueue.Create;
end;


destructor TLSPProcessTransport.Destroy;

begin
  inherited Destroy;
  StopReaders;
  FreeAndNil(FDiagnostics);
  FreeAndNil(FMessages);
  FreeAndNil(FFramer);
  FreeAndNil(FWriteLock);
  FreeAndNil(FLock);
end;


procedure TLSPProcessTransport.HandleStdOut(const aData; aCount: Integer; aThread: TThread);

var
  lMsg : TJSONStringType;
  lNotify : Boolean;

begin
  lNotify:=False;
  FLock.Enter;
  try
    FFramer.Feed(aData,aCount);
    repeat
      try
        if not FFramer.NextMessage(lMsg) then
          break;
        FMessages.Enqueue(lMsg);
      except
        on E : ELSPFraming do
          FFramingError:=E.Message;
      end;
    until False;
    if (FMessages.Count>0) and Assigned(FOnDataAvailable) and not FNotifyPending then
      begin
      FNotifyPending:=True;
      lNotify:=True;
      end;
  finally
    FLock.Leave;
  end;
  if lNotify then
    TThread.Queue(aThread,@DoDataAvailable);
end;


procedure TLSPProcessTransport.HandleStdErr(const aData; aCount: Integer);

var
  lChunk : UTF8String;
  P : Integer;
  lLine : UTF8String;

begin
  SetLength(lChunk,aCount);
  Move(aData,lChunk[1],aCount);
  FLock.Enter;
  try
    FErrLine:=FErrLine+lChunk;
    P:=Pos(#10,FErrLine);
    While P>0 do
      begin
      lLine:=Copy(FErrLine,1,P-1);
      if (lLine<>'') and (lLine[Length(lLine)]=#13) then
        SetLength(lLine,Length(lLine)-1);
      FDiagnostics.Enqueue(lLine);
      Delete(FErrLine,1,P);
      P:=Pos(#10,FErrLine);
      end;
  finally
    FLock.Leave;
  end;
end;


procedure TLSPProcessTransport.HandleEndOfStream(aIsStdErr: Boolean);

begin
  FLock.Enter;
  try
    if aIsStdErr then
      begin
      if FErrLine<>'' then
        FDiagnostics.Enqueue(FErrLine);
      FErrLine:='';
      end
    else
      FEndOfOutput:=True;
  finally
    FLock.Leave;
  end;
end;


procedure TLSPProcessTransport.DoDataAvailable;

begin
  FLock.Enter;
  try
    FNotifyPending:=False;
  finally
    FLock.Leave;
  end;
  if Assigned(FOnDataAvailable) then
    FOnDataAvailable(Self);
end;


procedure TLSPProcessTransport.StartProcess(aProcess: TProcess);

begin
  {$IFDEF UNIX}
  IgnoreSigPipe;
  {$ENDIF}
  aProcess.Options:=[poUsePipes];
  FFramer.Clear;
  FMessages.Clear;
  FDiagnostics.Clear;
  FErrLine:='';
  FFramingError:='';
  FEndOfOutput:=False;
  FNotifyPending:=False;
  inherited StartProcess(aProcess);
  FStdOutReader:=TLSPPipeReader.Create(Self,aProcess.Output,False);
  FStdErrReader:=TLSPPipeReader.Create(Self,aProcess.Stderr,True);
end;


procedure TLSPProcessTransport.StopReaders;

begin
  if Assigned(FStdOutReader) then
    begin
    FStdOutReader.Terminate;
    FStdOutReader.WaitFor;
    FreeAndNil(FStdOutReader);
    end;
  if Assigned(FStdErrReader) then
    begin
    FStdErrReader.Terminate;
    FStdErrReader.WaitFor;
    FreeAndNil(FStdErrReader);
    end;
end;


procedure TLSPProcessTransport.StopProcess(aProcess: TProcess);

var
  lDeadline : QWord;

begin
  inherited StopProcess(aProcess);
  lDeadline:=GetTickCount64+KillTimeout;
  While aProcess.Running and (GetTickCount64<lDeadline) do
    Sleep(10);
  {$IFDEF UNIX}
  if aProcess.Running then
    fpKill(aProcess.ProcessID,SIGKILL);
  {$ENDIF}
  StopReaders;
end;


function TLSPProcessTransport.DoGetMessage(out J: TJSONStringType): Boolean;

begin
  J:='';
  FLock.Enter;
  try
    Result:=FMessages.Count>0;
    if Result then
      J:=FMessages.Dequeue;
  finally
    FLock.Leave;
  end;
end;


procedure TLSPProcessTransport.DoSendMessage(J: TJSONStringType);

var
  lFrame : RawByteString;

begin
  lFrame:=TLSPMessageFramer.Frame(J);
  FWriteLock.Enter;
  try
    Process.Input.WriteBuffer(lFrame[1],Length(lFrame));
  finally
    FWriteLock.Leave;
  end;
end;


function TLSPProcessTransport.DoCheckDiagnostic(out aMsg: UTF8String): Boolean;

begin
  aMsg:='';
  FLock.Enter;
  try
    Result:=FDiagnostics.Count>0;
    if Result then
      aMsg:=FDiagnostics.Dequeue;
  finally
    FLock.Leave;
  end;
end;


procedure TLSPProcessTransport.DoCloseSendChannel;

begin
  if Assigned(Process) then
    Process.CloseInput;
end;


end.
