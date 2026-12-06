{
    This file is part of the Free Component Library

    JSON-RPC client side process control transport
    Copyright (c) 2025 by Michael Van Canneyt michael@freepascal.org

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit rpc.client.process;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, rpc.clienttool, process;

Type

  { TRPCClientProcessTransport }

  TRPCClientProcessTransport = class(TRPCClientCustomTransport)
  private
    FArguments: TStrings;
    FCurrentDirectory: String;
    FEnvironment: TStrings;
    FExecutable: String;
    FProcess: TProcess;
    FExitCode : integer;
    FStopTimeout: Integer;
    function GetExitCode: Integer;
    function GetRunning: Boolean;
    procedure SetArguments(AValue: TStrings);
    procedure SetEnvironment(AValue: TStrings);
    procedure SetExecutable(AValue: String);
  Protected
    Procedure StartProcess(aProcess : TProcess); virtual;
    Procedure StopProcess(aProcess : TProcess); virtual;
    procedure DoConnect; override;
    procedure DoDisconnect; override;
    Property Process : TProcess Read FProcess;
  Public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // True while the server process runs
    Property Running : Boolean Read GetRunning;
    // Exit code of the server process, -1 if unknown
    Property ExitCode : Integer Read GetExitCode;
  Published
    // Server executable
    Property Executable : String Read FExecutable Write SetExecutable;
    // Command-line arguments of the server
    Property Arguments : TStrings Read FArguments Write SetArguments;
    // Working directory of the server; empty keeps the current directory
    Property CurrentDirectory : String Read FCurrentDirectory Write FCurrentDirectory;
    // Environment of the server as Name=Value lines; empty inherits the environment
    Property Environment : TStrings Read FEnvironment Write SetEnvironment;
    // Milliseconds to wait for the server to exit after closing its input; 0 terminates at once
    Property StopTimeout : Integer Read FStopTimeout Write FStopTimeout;
  end;


implementation


{ TRPCClientProcessTransport }

function TRPCClientProcessTransport.GetRunning: Boolean;

begin
  if Assigned(FProcess) then
    Result:=FProcess.Running
  else
    Result:=False;
end;


function TRPCClientProcessTransport.GetExitCode: Integer;

begin
  if Not Assigned(FProcess) then
    Result:=FExitCode
  else
    Result:=FProcess.ExitCode;
end;


procedure TRPCClientProcessTransport.SetArguments(AValue: TStrings);

begin
  if FArguments=AValue then Exit;
  FArguments.Assign(aValue);
end;


procedure TRPCClientProcessTransport.SetEnvironment(AValue: TStrings);

begin
  if FEnvironment=AValue then Exit;
  FEnvironment.Assign(aValue);
end;


procedure TRPCClientProcessTransport.SetExecutable(AValue: String);

begin
  if FExecutable=AValue then Exit;
  FExecutable:=AValue;
end;


procedure TRPCClientProcessTransport.StartProcess(aProcess: TProcess);

begin
  aProcess.Execute;
end;


procedure TRPCClientProcessTransport.StopProcess(aProcess: TProcess);

var
  lDeadline : QWord;

begin
  if (FStopTimeout>0) and aProcess.Running then
    begin
    try
      DoCloseSendChannel;
    except
      on E : Exception do ;
    end;
    lDeadline:=GetTickCount64+QWord(FStopTimeout);
    While aProcess.Running and (GetTickCount64<lDeadline) do
      Sleep(10);
    end;
  if aProcess.Running then
    aProcess.Terminate(0);
end;


procedure TRPCClientProcessTransport.DoConnect;

begin
  FProcess:=TProcess.Create(Self);
  FProcess.Executable:=Executable;
  FProcess.Parameters.Assign(Arguments);
  if FCurrentDirectory<>'' then
    FProcess.CurrentDirectory:=FCurrentDirectory;
  if FEnvironment.Count>0 then
    FProcess.Environment.Assign(FEnvironment);
  FExitCode:=-1;
  StartProcess(FProcess);
end;


procedure TRPCClientProcessTransport.DoDisconnect;

begin
  if not Assigned(FProcess) then
    exit;
  try
    StopProcess(FProcess);
    FExitCode:=FProcess.ExitCode;
  finally
    FreeAndNil(FProcess);
  end;
end;


constructor TRPCClientProcessTransport.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FArguments:=TStringList.Create;
  FEnvironment:=TStringList.Create;
end;


destructor TRPCClientProcessTransport.Destroy;

begin
  inherited Destroy;
  FreeAndNil(FEnvironment);
  FreeAndNil(FArguments);
end;


end.
