{
    This file is part of the Free Component Library

    JSON-RPC client tool base class
    Copyright (c) 2025 by Michael Van Canneyt michael@freepascal.org

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit rpc.clienttool;

{$mode objfpc}
{$H+}

interface

uses
  Classes, SysUtils, contnrs, fpjson, rpc.types;

Type

  TRPCClientTool = class;
  TRPCCall = class;
  TRequestID = {$IFDEF CPU64}Int64{$ELSE}Integer{$ENDIF};
  TRequestSID = TJSONStringType;

  TRPCClientErrorEvent = Procedure(Sender : TObject; aRequest : TRPCCall; const aError : TRPCError) of object;

  { TRPCCall }

  TRPCCall = class(TObject)
  private
    FClient: TRPCClientTool;
    FCurrentCall : TRequestID;
    FTimeout: Integer;
    FDeadline : QWord;
  protected
    // Handle a result that is a JSON object.
    Procedure Reply(aData : TJSONObject); virtual;
    // Handle a result of any JSON type, Nil if the result member is missing.
    // The default passes objects to Reply and reports other types as an error.
    Procedure ReplyData(aData : TJSONData); virtual;
    // Handle an error response, a timeout or a cancellation.
    Procedure HandleError(aError : TRPCError); virtual;
  Public
    // Create a call for the given client
    constructor create(aClient : TRPCClientTool);
    // Remove the call from the client's pending list
    destructor Destroy; override;
    // JSON-RPC method name of this call
    class function MethodName: string; virtual; abstract ;
    // Send the request; aArguments stays owned by the caller
    function Call(aArguments : TJSONData) : TRequestID;
    // Client this call belongs to
    property Client : TRPCClientTool Read FClient;
    // ID of the request in progress, 0 if none
    property CurrentCall : TRequestID Read FCurrentCall;
    // Timeout in milliseconds; 0 uses the client's DefaultTimeout, negative disables it
    property Timeout : Integer Read FTimeout Write FTimeout;
  end;


  { TRPCClientCustomTransport }
  TDiagnosticOutputEvent = procedure (Sender : TObject; Const aOutput : UTF8String) of Object;
  TRPCClientCustomTransport = class(TComponent)
  Private
    FConnected: Boolean;
    FLastMessage : TJSONStringType;
    FOnDiagnostic: TDiagnosticOutputEvent;
    procedure SetConnected(AValue: Boolean);
  Protected
    procedure DoConnect; virtual; abstract;
    procedure DoDisconnect; virtual; abstract;
    procedure DoCloseSendChannel; virtual;
    Procedure DoSendMessage(J : TJSONStringType) ; virtual; abstract;
    function  DoGetMessage(out J : TJSONStringType) : Boolean; virtual; abstract;
    function  DoCheckDiagnostic(out aMsg : UTF8String) : Boolean; virtual;
  Public
    // Disconnect and free
    Destructor Destroy; override;
    // True if a complete message is available
    Function HaveMessage : Boolean;
    // Return the next message, Nil if none is available
    Function GetMessage : TJSONObject; virtual;
    // Open the connection
    Procedure Connect;
    // Close the connection, optionally reading pending diagnostics first
    Procedure DisConnect(SkipDiagnostics : Boolean = False);
    // Send a message; aMessage stays owned by the caller
    Procedure SendMessage(aMessage : TJSONObject); virtual;
    // Signal the end of input to the server
    Procedure CloseSendChannel;
    // Read one diagnostic message and pass it to OnDiagnostic
    function CheckDiagnostic : Boolean;
  Published
    // Connection state; setting it connects or disconnects
    Property Connected : Boolean Read FConnected Write SetConnected;
    // Called for each diagnostic (stderr) line
    Property OnDiagnostic : TDiagnosticOutputEvent Read FOnDiagnostic Write FOnDiagnostic;
  end;


  TRPCNotificationEvent = Procedure(Sender : TObject; const aMethod : string; aParams : TJSONObject) of object;

  { TRPCClientTool }

  TRPCClientTool = class(TComponent)
  Private
    FClientName: string;
    FClientVersion: string;
    FDefaultTimeout: Integer;
    FOnServerNotification: TRPCNotificationEvent;
    FProtocolVersion: string;
    FCalls : TFPObjectHashTable;
    FStringIDs : TStringList;
    FTransport: TRPCClientCustomTransport;
    FNextRequestID : Integer;
    FExpired : TFPList;
    FCollectAll : Boolean;
    procedure CollectExpired(Item: TObject; const Key: string; var Continue: Boolean);
    function ResponseID(const aID: TJSONStringType): TJSONData;
    procedure SetTransport(AValue: TRPCClientCustomTransport);
  Protected
    // General
    function GetRequestID : Integer;
    function FindCall(const aID: TRequestID): TRPCCall; virtual;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    // Handle results
    function DispatchIncomingNotification(const aMethod: String; aParams: TJSONObject): Boolean; virtual;
    function HandleServerMessage(J: TJSONObject): Boolean; virtual;
    function DoServerError(const aID: TJSONStringType; aError: TJSONData): Boolean;
    function DoServerResponse(const aID: TJSONStringType; aResult: TJSONData): Boolean; virtual;
    // Handle sending messages
    Procedure RemoveCall(ID : TRequestID);
    procedure DoRequest(aRequest: TRPCCall; aRequestID: TRequestID; aArgs: TJSONData); virtual;
    Function Request(aRequest : TRPCCall; aArguments : TJSONData) : TRequestID;
    // Tell the server that a request is no longer needed; does nothing by default
    procedure DoCancelRequest(aID: TRequestID); virtual;
    procedure SendResponse(aID: TJSONStringType; aResult: TJSONData); virtual;
    procedure SendError(aID: TJSONStringType; const aError: TRPCError);virtual;
    procedure SendError(aID: TJSONStringType; aCode: Integer; const aMessage: String);
    // Handle a server request; return False if the method is not supported
    function DispatchServerRequest(const aID: TJSONStringType; const aMethod: String; aParams: TJSONObject): Boolean; virtual;
  Public
    Constructor Create(aOwner : TComponent); override;
    Destructor Destroy; override;
    // Check whether messages arrived and dispatch them, then expire timed out calls
    Function CheckMessages : integer;
    // Report and free all calls whose timeout passed; returns their number
    Function CheckTimeouts : Integer;
    // Send a notification; aParams stays owned by the caller and may be Nil
    Procedure SendNotification(const aMethod : string; aParams : TJSONData);
    // Cancel a pending call: notify the server, report RPCErrRequestCancelled and free the call
    Function CancelCall(aCall : TRPCCall) : Boolean;
    // Number of calls waiting for a response
    Function PendingCallCount : Integer;
    // Free all pending calls; with aNotify each call first gets RPCErrRequestCancelled
    Procedure AbortCalls(aNotify : Boolean);
    // protocol version to report to server
    property Protocolversion : string read FProtocolVersion write FProtocolVersion;
    // Transport to use.
    Property Transport : TRPCClientCustomTransport Read FTransport Write SetTransport;
    // Client version to report to server
    property ClientVersion : string read FClientVersion write FClientVersion;
    // Client name to report to server
    property ClientName : string read FClientName Write FClientName;
    // Timeout in milliseconds for calls without their own timeout; 0 means none
    property DefaultTimeout : Integer Read FDefaultTimeout Write FDefaultTimeout;
    // Called before all other installed handlers are called.
    Property OnServerNotification : TRPCNotificationEvent Read FOnServerNotification Write FOnServerNotification;
  end;

implementation

uses
  jsonparser;

resourcestring
  SErrNotJSONObject = 'Not a JSON object : %s';
  SErrNotConnected = 'Not connected to server';
  SErrNoTransportAvailable = 'Cannot send message without transport';
  SErrCallInProgress = 'Call %d still in progress';
  SErrExtractParams = 'Error extracting params after call';
  SErrUnexpectedResultType = 'Unexpected result type for %s: %s';
  SErrInvalidErrorObject = 'Invalid error object in response';
  SErrRequestTimeout = 'Request %s timed out';
  SErrRequestCancelled = 'Request %s cancelled';
  SErrMethodNotFound = 'Method not found: %s';
  SErrInvalidParams = 'Invalid params for %s';
  SWarnNoRequestFound = 'Got response without request %s';
  SWarnNoRequestFoundForError = 'Server reported error for unknown request %s. Error code: %d, message: %s ';
  SWarnWrongParams = 'Received message with wrong params: %s';
  SServerErrorReport = 'Server reported error for request %s. Error code: %d, message: %s ';
  SErrorDuringServerErrorReport = 'Error %s during handling of server error (Error code: %d, message: %s) for request %s: %s ';
  SErrDestreamingResponse = 'Exception %s while destreaming request %s result: %s (%s)';
  SErrSendingError = 'Error %s trying to send error response (code:%d, message: "%s") to server: %s';
  SErrSendingResponse = 'Error %s trying to send response to server for request %s: %s';
  SErrSendingNotification = 'Error %s trying to send notification %s to server: %s';
  SErrHandlingTimeout = 'Error %s while handling timeout of request %s: %s';
  SErrHandlingAbort = 'Error %s while aborting request %s: %s';

{ TRPCCall }

constructor TRPCCall.create(aClient: TRPCClientTool);

begin
  FClient:=aClient;
  FCurrentCall:=0;
end;


destructor TRPCCall.Destroy;

begin
  if (FClient<>Nil) and (FCurrentCall<>0) then
    FClient.RemoveCall(FCurrentCall);
  inherited Destroy;
end;


procedure TRPCCall.Reply(aData: TJSONObject);

begin
  if aData<>Nil then ;
  FCurrentCall:=0;
end;


procedure TRPCCall.ReplyData(aData: TJSONData);

var
  lType : String;

begin
  if aData is TJSONObject then
    Reply(TJSONObject(aData))
  else
    begin
    if Assigned(aData) then
      lType:=JSONTypeName(aData.JSONType)
    else
      lType:='missing';
    HandleError(TRPCError.Create(RPCErrInternalError,Format(SErrUnexpectedResultType,[MethodName,lType])));
    end;
end;


procedure TRPCCall.HandleError(aError: TRPCError);

begin
  FCurrentCall:=0;
end;


function TRPCCall.Call(aArguments: TJSONData): TRequestID;

var
  lTimeout : Integer;

begin
  if FCurrentCall<>0 then
    Raise ERPCClient.CreateFmt(SErrCallInProgress,[FCurrentCall]);
  lTimeout:=FTimeout;
  if lTimeout=0 then
    lTimeout:=FClient.DefaultTimeout;
  if lTimeout>0 then
    FDeadline:=GetTickCount64+QWord(lTimeout)
  else
    FDeadline:=0;
  FCurrentCall:=FClient.Request(Self,aArguments);
  Result:=FCurrentCall;
end;


{ TRPCClientCustomTransport }

procedure TRPCClientCustomTransport.SetConnected(AValue: Boolean);

begin
  if FConnected=AValue then Exit;
  if aValue then
    Connect
  else
    Disconnect;
end;


procedure TRPCClientCustomTransport.DoCloseSendChannel;

begin
  // Do nothing
end;


function TRPCClientCustomTransport.DoCheckDiagnostic(out aMsg: UTF8String): Boolean;

begin
  aMsg:='';
  Result:=False;
end;


destructor TRPCClientCustomTransport.Destroy;

begin
  Disconnect(True);
  inherited Destroy;
end;


function TRPCClientCustomTransport.HaveMessage: Boolean;

begin
  Result:=FLastMessage<>'';
  if Not Result then
    Result:=DoGetMessage(FLastMessage);
end;


function TRPCClientCustomTransport.GetMessage: TJSONObject;

var
  Msg : TJSONStringType;
  Data : TJSONData;

begin
  Result:=Nil;
  if not HaveMessage then
    exit;
  Msg:=FLastMessage;
  FLastMessage:='';
  Data:=GetJSON(Msg);
  if Data is TJSONObject then
    Result:=data as TJSONObject
  else
    begin
    Data.Free;
    raise EJSON.Create(Format(SErrNotJSONObject, [Msg]));
    end;
end;


procedure TRPCClientCustomTransport.Connect;

begin
  if FConnected then
    exit;
  DoConnect;
  FConnected:=True;
end;


procedure TRPCClientCustomTransport.DisConnect(SkipDiagnostics: Boolean);

begin
  if not FConnected then
    exit;
  FConnected:=False;
  if not SkipDiagnostics then
    While CheckDiagnostic do
      ;
  DoDisConnect;
end;


procedure TRPCClientCustomTransport.SendMessage(aMessage: TJSONObject);

begin
  if not Connected then
    Raise ERPCClient.Create(SErrNotConnected);
  DoSendMessage(aMessage.AsJSON);
end;


procedure TRPCClientCustomTransport.CloseSendChannel;

begin
  DoCloseSendChannel;
end;


function TRPCClientCustomTransport.CheckDiagnostic: Boolean;

var
  aMsg : UTF8string;

begin
  Result:=DoCheckDiagnostic(aMsg);
  if Result and Assigned(FOnDiagnostic) then
    FOnDiagnostic(Self,aMsg);
end;


{ TRPCClientTool }

procedure TRPCClientTool.SetTransport(AValue: TRPCClientCustomTransport);

begin
  if FTransport=AValue then Exit;
  if Assigned(FTransport) then
    FTransport.RemoveFreeNotification(Self);
  FTransport:=AValue;
  if Assigned(FTransport) then
    FTransport.FreeNotification(Self);
end;


function TRPCClientTool.ResponseID(const aID: TJSONStringType): TJSONData;

var
  lIdx : Integer;
  lIntVal : Int64;

begin
  lIdx:=FStringIDs.IndexOf(aID);
  if lIdx>=0 then
    begin
    FStringIDs.Delete(lIdx);
    Result:=TJSONString.Create(aID);
    end
  else if TryStrToInt64(aID,lIntVal) then
    Result:=TJSONInt64Number.Create(lIntVal)
  else
    Result:=TJSONString.Create(aID);
end;


function TRPCClientTool.GetRequestID: Integer;

begin
  Result:=InterlockedIncrement(FNextRequestID);
end;


function TRPCClientTool.FindCall(const aID: TRequestID): TRPCCall;

begin
  Result:=TRPCCall(FCalls.Items[IntToStr(aID)]);
end;


procedure TRPCClientTool.DoRequest(aRequest: TRPCCall; aRequestID : TRequestID; aArgs : TJSONData);

var
  Msg : TJSONObject;

begin
  Msg:=TJSONObject.Create([
    'jsonrpc','2.0',
    'id',aRequestID,
    'method',aRequest.MethodName
  ]);
  try
    if assigned(aArgs) then
      msg.add('params',aArgs);
    Transport.SendMessage(Msg);
  finally
    if assigned(aArgs) then
      if aArgs<>msg.Extract('params') then
        Raise ERPCClient.Create(SErrExtractParams);
    Msg.Free;
  end;
end;


procedure TRPCClientTool.Notification(AComponent: TComponent;
  Operation: TOperation);

begin
  inherited Notification(AComponent, Operation);
  if (Operation=opRemove) and (aComponent=FTransport) then
    FTransport:=Nil;
end;


constructor TRPCClientTool.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FCalls:=TFPObjectHashTable.Create(false);
  FStringIDs:=TStringList.Create;
  FClientVersion:='2025';
end;


destructor TRPCClientTool.Destroy;

begin
  AbortCalls(False);
  FreeAndNil(FStringIDs);
  FreeAndNil(FCalls);
  inherited Destroy;
end;


function TRPCClientTool.Request(aRequest: TRPCCall; aArguments: TJSONData
  ): TRequestID;

begin
  if not Assigned(Transport) then
    Raise ERPCClient.Create(SErrNoTransportAvailable);
  Transport.Connected:=True;
  Result:=GetRequestID;
  FCalls.Add(IntTostr(Result),aRequest);
  DoRequest(aRequest,Result,aArguments);
end;


procedure TRPCClientTool.DoCancelRequest(aID: TRequestID);

begin
  if aID=0 then ;
end;


function TRPCClientTool.DoServerError(const aID : TJSONStringType; aError : TJSONData) : Boolean;

var
  Err : TRPCError;
  aRequest : TRPCCall;

begin
  Result:=False;
  if aError is TJSONObject then
    Err.FromJSON(TJSONObject(aError))
  else
    Err:=TRPCError.Create(RPCErrInternalError,SErrInvalidErrorObject);
  if aID='' then
    aRequest:=Nil
  else
    aRequest:=FindCall(StrToIntDef(aID,0));
  if (aRequest=Nil) then
    begin
    RPCLog(rllWarning,SWarnNoRequestFoundForError,[aID,Err.Code,Err.Message]);
    Exit;
    end;
  try
    try
      RPCLog(rllError,SServerErrorReport,[aID,Err.Code,Err.Message]);
      aRequest.HandleError(Err);
      Result:=True;
    except
      On E : Exception do
        RPCLog(rllError,SErrorDuringServerErrorReport,[E.ClassName,Err.Code,Err.Message,aID,E.Message]);
    end;
  finally
    FCalls.Delete(aID);
    aRequest.FCurrentCall:=0;
    aRequest.Free;
  end;
end;


function TRPCClientTool.DoServerResponse(const aID : TJSONStringType; aResult : TJSONData) : Boolean;

var
  aRequest : TRPCCall;
  lJSON : String;

begin
  Result:=False;
  aRequest:=FindCall(StrToIntDef(aID,0));
  if (aRequest=Nil) then
    begin
    RPCLog(rllWarning,SWarnNoRequestFound,[aID]);
    Exit;
    end;
  try
    try
      aRequest.ReplyData(aResult);
      Result:=True;
    except
      On E : Exception do
        begin
        if Assigned(aResult) then
          lJSON:=aResult.AsJSON
        else
          lJSON:='';
        RPCLog(rllError,SErrDestreamingResponse,[E.ClassName,aID,E.Message,lJSON]);
        end;
    end;
  finally
    FCalls.Delete(aID);
    aRequest.FCurrentCall:=0;
    aRequest.Free;
  end;
end;


procedure TRPCClientTool.RemoveCall(ID: TRequestID);

begin
  FCalls.Delete(IntToStr(ID));
end;


function TRPCClientTool.DispatchIncomingNotification(const aMethod : String; aParams: TJSONObject): Boolean;

begin
  Result:=False;
  if Assigned(FOnServerNotification) then
    FOnServerNotification(Self,aMethod, aParams);
end;


procedure TRPCClientTool.SendError(aID : TJSONStringType; const aError : TRPCError);

Var
  Err,Msg : TJSONObject;

begin
  Msg:=Nil;
  try
    Err:=TJSONObject.Create;
    try
      aError.ToJSON(Err);
      Msg:=TJSONObject.Create;
      Msg.Add('jsonrpc','2.0');
      Msg.Add('id',ResponseID(aID));
      Msg.Add('error',Err);
      Err:=Nil;
      Transport.SendMessage(Msg);
    Finally
      Err.Free;
      Msg.Free;
    end;
  except
    on E : Exception do
      RPCLog(rllError,SErrSendingError,[E.ClassName,aError.Code,aError.Message,E.Message]);
  end;
end;


procedure TRPCClientTool.SendError(aID: TJSONStringType; aCode: Integer;
  const aMessage: String);

begin
  SendError(aID,TRPCError.Create(aCode,aMessage));
end;


procedure TRPCClientTool.SendResponse(aID: TJSONStringType; aResult: TJSONData);

var
  Msg: TJSONObject;

begin
  try
    Msg := TJSONObject.Create;
    try
      Msg.Add('jsonrpc', '2.0');
      Msg.Add('id', ResponseID(aID));
      if aResult=Nil then
        aResult:=TJSONNull.Create;
      Msg.Add('result', aResult);
      Transport.SendMessage(Msg);
    finally
      Msg.Free;
    end;
  except
    on E: Exception do
      RPCLog(rllError,SErrSendingResponse, [E.ClassName, aID, E.Message]);
  end;
end;


function TRPCClientTool.DispatchServerRequest(const aID: TJSONStringType;
  const aMethod: String; aParams: TJSONObject): Boolean;

begin
  Result := False;
end;


function TRPCClientTool.HandleServerMessage(J : TJSONObject) : Boolean;

var
  aMethod : String;
  aParams,aError,Data : TJSONData;
  aID : String;
  lEmpty : TJSONObject;

begin
  Result:=False;
  if J.Get('jsonrpc','')<>'2.0' then exit;
  aMethod:=J.Get('method','');
  Data:=J.Find('id');
  if Assigned(Data) and (Data.JSONType<>jtNull) then
    aID:=Data.AsString
  else
    aID:='';
  if (aMethod<>'') then
    begin
    if (aID<>'') and (Data.JSONType=jtString) then
      FStringIDs.Add(aID);
    aParams:=J.Find('params');
    if Assigned(aParams) and not (aParams is TJSONObject) then
      begin
      RPCLog(rllWarning,SWarnWrongParams,[aMethod]);
      if aID<>'' then
        SendError(aID,RPCErrInvalidParams,Format(SErrInvalidParams,[aMethod]));
      exit;
      end;
    lEmpty:=Nil;
    try
      if aParams=Nil then
        begin
        lEmpty:=TJSONObject.Create;
        aParams:=lEmpty;
        end;
      if aID<>'' then
        begin
        Result:=DispatchServerRequest(aID, aMethod, TJSONObject(aParams));
        if not Result then
          SendError(aID,RPCErrMethodNotFound,Format(SErrMethodNotFound,[aMethod]));
        end
      else
        Result:=DispatchIncomingNotification(aMethod, TJSONObject(aParams));
    finally
      lEmpty.Free;
    end;
    end
  else
    begin
    aError:=J.Find('error');
    Data:=J.Find('result');
    if aError<>Nil then
      Result:=DoServerError(aID,aError)
    else
      Result:=DoServerResponse(aID,Data);
    end;
end;


function TRPCClientTool.CheckMessages: integer;

var
  J : TJSONObject;

begin
  Result:=0;
  if not Assigned(Transport) then
    exit;
  While Transport.HaveMessage do
    begin
    J:=Transport.GetMessage;
    try
      Inc(Result);
      HandleServerMessage(J);
    finally
      J.Free;
    end;
    end;
  CheckTimeouts;
end;


procedure TRPCClientTool.CollectExpired(Item: TObject; const Key: string; var Continue: Boolean);

var
  lCall : TRPCCall absolute Item;

begin
  if Key='' then ;
  if FCollectAll or ((lCall.FDeadline<>0) and (GetTickCount64>=lCall.FDeadline)) then
    FExpired.Add(lCall);
  Continue:=True;
end;


function TRPCClientTool.CheckTimeouts: Integer;

var
  I : Integer;
  lCall : TRPCCall;
  lID : String;

begin
  Result:=0;
  FExpired:=TFPList.Create;
  try
    FCalls.Iterate(@CollectExpired);
    For I:=0 to FExpired.Count-1 do
      begin
      lCall:=TRPCCall(FExpired[I]);
      lID:=IntToStr(lCall.FCurrentCall);
      try
        try
          DoCancelRequest(lCall.FCurrentCall);
          lCall.HandleError(TRPCError.Create(RPCErrRequestTimeout,Format(SErrRequestTimeout,[lID])));
        except
          on E : Exception do
            RPCLog(rllError,SErrHandlingTimeout,[E.ClassName,lID,E.Message]);
        end;
      finally
        FCalls.Delete(lID);
        lCall.FCurrentCall:=0;
        lCall.Free;
      end;
      Inc(Result);
      end;
  finally
    FreeAndNil(FExpired);
  end;
end;


procedure TRPCClientTool.SendNotification(const aMethod: string; aParams: TJSONData);

var
  Msg : TJSONObject;

begin
  if not Assigned(Transport) then
    Raise ERPCClient.Create(SErrNoTransportAvailable);
  Msg:=TJSONObject.Create(['jsonrpc','2.0','method',aMethod]);
  try
    if Assigned(aParams) then
      Msg.Add('params',aParams);
    try
      Transport.SendMessage(Msg);
    except
      on E : Exception do
        begin
        RPCLog(rllError,SErrSendingNotification,[E.ClassName,aMethod,E.Message]);
        Raise;
        end;
    end;
  finally
    if Assigned(aParams) then
      Msg.Extract('params');
    Msg.Free;
  end;
end;


function TRPCClientTool.CancelCall(aCall: TRPCCall): Boolean;

var
  lID : TRequestID;

begin
  Result:=Assigned(aCall) and (aCall.FCurrentCall<>0) and (FindCall(aCall.FCurrentCall)=aCall);
  if not Result then
    exit;
  lID:=aCall.FCurrentCall;
  try
    DoCancelRequest(lID);
    aCall.HandleError(TRPCError.Create(RPCErrRequestCancelled,Format(SErrRequestCancelled,[IntToStr(lID)])));
  finally
    FCalls.Delete(IntToStr(lID));
    aCall.FCurrentCall:=0;
    aCall.Free;
  end;
end;


function TRPCClientTool.PendingCallCount: Integer;

begin
  Result:=FCalls.Count;
end;


procedure TRPCClientTool.AbortCalls(aNotify: Boolean);

var
  I : Integer;
  lCall : TRPCCall;
  lID : String;

begin
  if (FCalls=Nil) or (FCalls.Count=0) then
    exit;
  FExpired:=TFPList.Create;
  try
    FCollectAll:=True;
    try
      FCalls.Iterate(@CollectExpired);
    finally
      FCollectAll:=False;
    end;
    For I:=0 to FExpired.Count-1 do
      begin
      lCall:=TRPCCall(FExpired[I]);
      lID:=IntToStr(lCall.FCurrentCall);
      FCalls.Delete(lID);
      try
        if aNotify then
          try
            lCall.HandleError(TRPCError.Create(RPCErrRequestCancelled,Format(SErrRequestCancelled,[lID])));
          except
            on E : Exception do
              RPCLog(rllError,SErrHandlingAbort,[E.ClassName,lID,E.Message]);
          end;
      finally
        lCall.FCurrentCall:=0;
        lCall.Free;
      end;
      end;
  finally
    FreeAndNil(FExpired);
  end;
end;


end.
