{
  JSON-RPC 2.0 client basic types: error record, exception class,
  standard error codes and a pluggable log hook.
  Copyright (c) 2025 by Michael Van Canneyt michael@freepascal.org
}
unit rpc.types;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  SysUtils, fpjson;

const
  RPCErrParseError       = -32700;
  RPCErrInvalidRequest   = -32600;
  RPCErrMethodNotFound   = -32601;
  RPCErrInvalidParams    = -32602;
  RPCErrInternalError    = -32603;
  RPCErrRequestTimeout   = -32001;
  RPCErrRequestCancelled = -32800;

Type
  ERPCClient = Class(Exception);

  { TRPCError }

  TRPCError = Record
    Code : Integer;
    Message : TJSONStringType;
    // Error data as JSON text
    Data : TJSONStringType;
    // Read code, message and data from a JSON-RPC error object
    Procedure FromJSON(aJSON : TJSONObject);
    // Write code, message and data to a JSON-RPC error object
    Procedure ToJSON(aJSON : TJSONObject);
    // True if Code is zero
    Function IsSuccess : Boolean; Inline;
    // True if Code is not zero
    Function IsError : Boolean; Inline;
    // Return an error record with code zero
    class Function NoError: TRPCError; static;
    // Return an error record with the given code and message
    class Function Create(aCode : Integer; const aMessage : TJSONStringType) : TRPCError; static;
  end;

  TRPCLogLevel = (rllError, rllWarning, rllInfo, rllDebug);
  TRPCLogHandler = procedure(aLevel : TRPCLogLevel; const aMessage : string);

var
  // Receives all log messages of the JSON-RPC client units; Nil discards them.
  RPCLogHandler : TRPCLogHandler = Nil;

// Pass a message to RPCLogHandler
procedure RPCLog(aLevel : TRPCLogLevel; const aMessage : string);
// Format a message and pass it to RPCLogHandler
procedure RPCLog(aLevel : TRPCLogLevel; const aFmt : string; const aArgs : array of const);

implementation

procedure RPCLog(aLevel: TRPCLogLevel; const aMessage: string);

begin
  if Assigned(RPCLogHandler) then
    RPCLogHandler(aLevel,aMessage);
end;


procedure RPCLog(aLevel: TRPCLogLevel; const aFmt: string; const aArgs: array of const);

begin
  if Assigned(RPCLogHandler) then
    RPCLogHandler(aLevel,Format(aFmt,aArgs));
end;


{ TRPCError }

procedure TRPCError.FromJSON(aJSON: TJSONObject);

var
  lData : TJSONData;

begin
  lData:=aJSON.Find('code');
  if not assigned(lData) or (lData.JSONType=jtNull) then
    Code:=0
  else if lData.JSONType<>jtNumber then
    Raise EJSON.Create('Code is not a number')
  else
    Code:=aJSON.Get('code',0);
  lData:=aJSON.Find('message');
  if not assigned(lData) or (lData.JSONType=jtNull) then
    Message:=''
  else if lData.JSONType<>jtString then
    Raise EJSON.Create('Message is not a string')
  else
    Message:=aJSON.Get('message','');
  lData:=aJSON.Find('data');
  if Assigned(lData) then
    Data:=lData.AsJSON
  else
    Data:='';
end;


procedure TRPCError.ToJSON(aJSON: TJSONObject);

begin
  if not Assigned(aJSON) then
    Raise Exception.Create('Need JSON object');
  aJSON.Integers['code']:=Code;
  aJSON.Strings['message']:=Message;
  if Data<>'' then
    aJSON.Elements['data']:=GetJSON(Data);
end;


function TRPCError.IsSuccess: Boolean;

begin
  Result:=(Code=0)
end;


function TRPCError.IsError: Boolean;

begin
  Result:=Code<>0;
end;


class function TRPCError.NoError: TRPCError;

begin
  Result:=Default(TRPCError);
end;


class function TRPCError.Create(aCode: Integer; const aMessage: TJSONStringType): TRPCError;

begin
  Result:=Default(TRPCError);
  Result.Code:=aCode;
  Result.Message:=aMessage;
end;


end.
