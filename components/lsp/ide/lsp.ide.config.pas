{
  Language server configuration of the IDE: server list and general settings, stored in lspclient.xml.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.config;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, LazConfigStorage;

Type

  { TLSPServerConfig }

  TLSPServerConfig = class
  private
    FArguments: TStrings;
    procedure SetArguments(aValue: TStrings);
  public
    Name : String;
    Enabled : Boolean;
    // File extensions with leading dot, separated by semicolons
    Extensions : String;
    LanguageID : String;
    Command : String;
    InitializationOptions : String;
    constructor Create;
    destructor Destroy; override;
    // Copy all settings from aSource
    procedure Assign(aSource : TLSPServerConfig);
    // True if aFileName has one of the configured extensions
    function HandlesFile(const aFileName : String) : Boolean;
    // Read settings from aStorage at aPath
    procedure Load(aStorage : TConfigStorage; const aPath : String);
    // Write settings to aStorage at aPath
    procedure Save(aStorage : TConfigStorage; const aPath : String);
    // Command-line arguments, one per line
    property Arguments : TStrings Read FArguments Write SetArguments;
  end;

  { TLSPConfig }

  TLSPConfig = class
  private
    FServers : TFPObjectList;
    function GetServer(aIndex : Integer): TLSPServerConfig;
    function GetServerCount: Integer;
  public
    // Milliseconds between the last edit and sending the changes
    SyncDelay : Integer;
    constructor Create;
    destructor Destroy; override;
    // Copy all settings from aSource
    procedure Assign(aSource : TLSPConfig);
    // Add a new server configuration
    function AddServer : TLSPServerConfig;
    // Remove and free the server configuration at aIndex
    procedure DeleteServer(aIndex : Integer);
    // Return the first enabled server that handles aFileName, Nil if none
    function FindServerForFile(const aFileName : String) : TLSPServerConfig;
    // Return the server with the given name, Nil if none
    function FindServer(const aName : String) : TLSPServerConfig;
    // Add the default clangd and pylsp entries
    procedure AddDefaults;
    // Read from the IDE configuration file
    procedure Load;
    // Write to the IDE configuration file
    procedure Save;
    // Server configurations
    property Servers[aIndex : Integer] : TLSPServerConfig Read GetServer;
    // Number of server configurations
    property ServerCount : Integer Read GetServerCount;
  end;

const
  LSPConfigFileName = 'lspclient.xml';
  DefaultSyncDelay = 400;

implementation

uses
  BaseIDEIntf;

const
  KeyVersion = 'Version';
  KeySyncDelay = 'General/SyncDelay';
  KeyServerCount = 'Servers/Count';
  KeyServer = 'Servers/Server%d/';
  ConfigVersion = 1;

{ TLSPServerConfig }

constructor TLSPServerConfig.Create;

begin
  FArguments:=TStringList.Create;
  Enabled:=True;
end;


destructor TLSPServerConfig.Destroy;

begin
  FreeAndNil(FArguments);
  inherited Destroy;
end;


procedure TLSPServerConfig.SetArguments(aValue: TStrings);

begin
  FArguments.Assign(aValue);
end;


procedure TLSPServerConfig.Assign(aSource: TLSPServerConfig);

begin
  Name:=aSource.Name;
  Enabled:=aSource.Enabled;
  Extensions:=aSource.Extensions;
  LanguageID:=aSource.LanguageID;
  Command:=aSource.Command;
  InitializationOptions:=aSource.InitializationOptions;
  FArguments.Assign(aSource.Arguments);
end;


function TLSPServerConfig.HandlesFile(const aFileName: String): Boolean;

var
  lExt,lItem : String;

begin
  Result:=False;
  lExt:=LowerCase(ExtractFileExt(aFileName));
  if lExt='' then
    exit;
  for lItem in Extensions.Split([';',',',' ']) do
    if (lItem<>'') and (LowerCase(Trim(lItem))=lExt) then
      exit(True);
end;


procedure TLSPServerConfig.Load(aStorage: TConfigStorage; const aPath: String);

begin
  Name:=aStorage.GetValue(aPath+'Name','');
  Enabled:=aStorage.GetValue(aPath+'Enabled',True);
  Extensions:=aStorage.GetValue(aPath+'Extensions','');
  LanguageID:=aStorage.GetValue(aPath+'LanguageID','');
  Command:=aStorage.GetValue(aPath+'Command','');
  InitializationOptions:=aStorage.GetValue(aPath+'InitializationOptions','');
  FArguments.Text:=aStorage.GetValue(aPath+'Arguments','');
end;


procedure TLSPServerConfig.Save(aStorage: TConfigStorage; const aPath: String);

begin
  aStorage.SetDeleteValue(aPath+'Name',Name,'');
  aStorage.SetDeleteValue(aPath+'Enabled',Enabled,True);
  aStorage.SetDeleteValue(aPath+'Extensions',Extensions,'');
  aStorage.SetDeleteValue(aPath+'LanguageID',LanguageID,'');
  aStorage.SetDeleteValue(aPath+'Command',Command,'');
  aStorage.SetDeleteValue(aPath+'InitializationOptions',InitializationOptions,'');
  aStorage.SetDeleteValue(aPath+'Arguments',FArguments.Text,'');
end;


{ TLSPConfig }

constructor TLSPConfig.Create;

begin
  FServers:=TFPObjectList.Create(True);
  SyncDelay:=DefaultSyncDelay;
end;


destructor TLSPConfig.Destroy;

begin
  FreeAndNil(FServers);
  inherited Destroy;
end;


function TLSPConfig.GetServer(aIndex: Integer): TLSPServerConfig;

begin
  Result:=TLSPServerConfig(FServers[aIndex]);
end;


function TLSPConfig.GetServerCount: Integer;

begin
  Result:=FServers.Count;
end;


procedure TLSPConfig.Assign(aSource: TLSPConfig);

var
  I : Integer;

begin
  SyncDelay:=aSource.SyncDelay;
  FServers.Clear;
  For I:=0 to aSource.ServerCount-1 do
    AddServer.Assign(aSource.Servers[I]);
end;


function TLSPConfig.AddServer: TLSPServerConfig;

begin
  Result:=TLSPServerConfig.Create;
  FServers.Add(Result);
end;


procedure TLSPConfig.DeleteServer(aIndex: Integer);

begin
  FServers.Delete(aIndex);
end;


function TLSPConfig.FindServerForFile(const aFileName: String): TLSPServerConfig;

var
  I : Integer;

begin
  For I:=0 to ServerCount-1 do
    begin
    Result:=Servers[I];
    if Result.Enabled and (Result.Command<>'') and Result.HandlesFile(aFileName) then
      exit;
    end;
  Result:=Nil;
end;


function TLSPConfig.FindServer(const aName: String): TLSPServerConfig;

var
  I : Integer;

begin
  For I:=0 to ServerCount-1 do
    begin
    Result:=Servers[I];
    if SameText(Result.Name,aName) then
      exit;
    end;
  Result:=Nil;
end;


procedure TLSPConfig.AddDefaults;

begin
  with AddServer do
    begin
    Name:='clangd';
    Extensions:='.c;.h;.cc;.cpp;.cxx;.hpp;.hh';
    Command:='clangd';
    end;
  with AddServer do
    begin
    Name:='pylsp';
    Extensions:='.py';
    LanguageID:='python';
    Command:='pylsp';
    end;
end;


procedure TLSPConfig.Load;

var
  lStorage : TConfigStorage;
  I,lCount : Integer;

begin
  FServers.Clear;
  lStorage:=GetIDEConfigStorage(LSPConfigFileName,True);
  try
    if lStorage.GetValue(KeyVersion,0)=0 then
      begin
      AddDefaults;
      exit;
      end;
    SyncDelay:=lStorage.GetValue(KeySyncDelay,DefaultSyncDelay);
    lCount:=lStorage.GetValue(KeyServerCount,0);
    For I:=0 to lCount-1 do
      AddServer.Load(lStorage,Format(KeyServer,[I]));
  finally
    lStorage.Free;
  end;
end;


procedure TLSPConfig.Save;

var
  lStorage : TConfigStorage;
  I : Integer;

begin
  lStorage:=GetIDEConfigStorage(LSPConfigFileName,False);
  try
    lStorage.Clear;
    lStorage.SetValue(KeyVersion,ConfigVersion);
    lStorage.SetDeleteValue(KeySyncDelay,SyncDelay,DefaultSyncDelay);
    lStorage.SetValue(KeyServerCount,ServerCount);
    For I:=0 to ServerCount-1 do
      Servers[I].Save(lStorage,Format(KeyServer,[I]));
    lStorage.WriteToDisk;
  finally
    lStorage.Free;
  end;
end;


end.
