{
  IDE options page for the language server list.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.optionsframe;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, Spin, Dialogs,
  IDEOptionsIntf, IDEOptEditorIntf, lsp.ide.config;

Type

  { TLSPOptionsFrame }

  TLSPOptionsFrame = class(TAbstractIDEOptionsEditor)
    btnAdd: TButton;
    btnDelete: TButton;
    cbEnabled: TCheckBox;
    edtCommand: TEdit;
    edtExtensions: TEdit;
    edtLanguageID: TEdit;
    edtName: TEdit;
    lblArguments: TLabel;
    lblCommand: TLabel;
    lblExtensions: TLabel;
    lblInitOptions: TLabel;
    lblLanguageID: TLabel;
    lblName: TLabel;
    lblSyncDelay: TLabel;
    lbServers: TListBox;
    memArguments: TMemo;
    memInitOptions: TMemo;
    pnlBottom: TPanel;
    pnlListButtons: TPanel;
    pnlLeft: TPanel;
    pnlRight: TPanel;
    seSyncDelay: TSpinEdit;
    procedure btnAddClick(Sender: TObject);
    procedure btnDeleteClick(Sender: TObject);
    procedure edtNameChange(Sender: TObject);
    procedure lbServersSelectionChange(Sender: TObject; User: boolean);
  private
    FConfig : TLSPConfig;
    FCurrent : Integer;
    FLoading : Boolean;
    procedure FillList;
    procedure StoreCurrent;
    procedure LoadCurrent;
  public
    constructor Create(aOwner : TComponent); override;
    destructor Destroy; override;
    function GetTitle : String; override;
    procedure Setup(ADialog : TAbstractOptionsEditorDialog); override;
    procedure ReadSettings(AOptions : TAbstractIDEOptions); override;
    procedure WriteSettings(AOptions : TAbstractIDEOptions); override;
    class function SupportedOptionsClass : TAbstractIDEOptionsClass; override;
  end;

implementation

uses
  fpjson, jsonparser, IDEMsgIntf, IDEExternToolIntf, lsp.ide.strings, lsp.ide.controller;

{$R *.lfm}

{ TLSPOptionsFrame }

constructor TLSPOptionsFrame.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FConfig:=TLSPConfig.Create;
  FCurrent:=-1;
end;


destructor TLSPOptionsFrame.Destroy;

begin
  FreeAndNil(FConfig);
  inherited Destroy;
end;


function TLSPOptionsFrame.GetTitle: String;

begin
  Result:=SLSPOptionsTitle;
end;


procedure TLSPOptionsFrame.Setup(ADialog: TAbstractOptionsEditorDialog);

begin
  if ADialog=Nil then ;
  btnAdd.Caption:=SLSPAddServer;
  btnDelete.Caption:=SLSPDeleteServer;
  cbEnabled.Caption:=SLSPServerEnabled;
  lblName.Caption:=SLSPServerName;
  lblExtensions.Caption:=SLSPServerExtensions;
  lblLanguageID.Caption:=SLSPServerLanguageID;
  lblCommand.Caption:=SLSPServerCommand;
  lblArguments.Caption:=SLSPServerArguments;
  lblInitOptions.Caption:=SLSPServerInitOptions;
  lblSyncDelay.Caption:=SLSPSyncDelay;
end;


procedure TLSPOptionsFrame.FillList;

var
  I : Integer;

begin
  lbServers.Items.BeginUpdate;
  try
    lbServers.Items.Clear;
    For I:=0 to FConfig.ServerCount-1 do
      lbServers.Items.Add(FConfig.Servers[I].Name);
  finally
    lbServers.Items.EndUpdate;
  end;
end;


procedure TLSPOptionsFrame.StoreCurrent;

var
  lServer : TLSPServerConfig;

begin
  if (FCurrent<0) or (FCurrent>=FConfig.ServerCount) then
    exit;
  lServer:=FConfig.Servers[FCurrent];
  lServer.Name:=Trim(edtName.Text);
  lServer.Enabled:=cbEnabled.Checked;
  lServer.Extensions:=Trim(edtExtensions.Text);
  lServer.LanguageID:=Trim(edtLanguageID.Text);
  lServer.Command:=Trim(edtCommand.Text);
  lServer.Arguments:=memArguments.Lines;
  lServer.InitializationOptions:=Trim(memInitOptions.Text);
end;


procedure TLSPOptionsFrame.LoadCurrent;

var
  lServer : TLSPServerConfig;
  lHave : Boolean;

begin
  FLoading:=True;
  try
    lHave:=(FCurrent>=0) and (FCurrent<FConfig.ServerCount);
    pnlRight.Enabled:=lHave;
    btnDelete.Enabled:=lHave;
    if not lHave then
      begin
      edtName.Text:='';
      cbEnabled.Checked:=False;
      edtExtensions.Text:='';
      edtLanguageID.Text:='';
      edtCommand.Text:='';
      memArguments.Clear;
      memInitOptions.Clear;
      exit;
      end;
    lServer:=FConfig.Servers[FCurrent];
    edtName.Text:=lServer.Name;
    cbEnabled.Checked:=lServer.Enabled;
    edtExtensions.Text:=lServer.Extensions;
    edtLanguageID.Text:=lServer.LanguageID;
    edtCommand.Text:=lServer.Command;
    memArguments.Lines.Assign(lServer.Arguments);
    memInitOptions.Text:=lServer.InitializationOptions;
  finally
    FLoading:=False;
  end;
end;


procedure TLSPOptionsFrame.lbServersSelectionChange(Sender: TObject; User: boolean);

begin
  if FLoading then
    exit;
  StoreCurrent;
  FCurrent:=lbServers.ItemIndex;
  LoadCurrent;
end;


procedure TLSPOptionsFrame.edtNameChange(Sender: TObject);

begin
  if FLoading or (FCurrent<0) or (FCurrent>=lbServers.Items.Count) then
    exit;
  lbServers.Items[FCurrent]:=edtName.Text;
end;


procedure TLSPOptionsFrame.btnAddClick(Sender: TObject);

var
  lServer : TLSPServerConfig;

begin
  StoreCurrent;
  lServer:=FConfig.AddServer;
  lServer.Name:=SLSPNewServer;
  FillList;
  FCurrent:=FConfig.ServerCount-1;
  FLoading:=True;
  try
    lbServers.ItemIndex:=FCurrent;
  finally
    FLoading:=False;
  end;
  LoadCurrent;
  edtName.SetFocus;
end;


procedure TLSPOptionsFrame.btnDeleteClick(Sender: TObject);

begin
  if (FCurrent<0) or (FCurrent>=FConfig.ServerCount) then
    exit;
  FConfig.DeleteServer(FCurrent);
  FillList;
  if FCurrent>=FConfig.ServerCount then
    FCurrent:=FConfig.ServerCount-1;
  FLoading:=True;
  try
    lbServers.ItemIndex:=FCurrent;
  finally
    FLoading:=False;
  end;
  LoadCurrent;
end;


procedure TLSPOptionsFrame.ReadSettings(AOptions: TAbstractIDEOptions);

begin
  if AOptions=Nil then ;
  if Assigned(LSPController) then
    FConfig.Assign(LSPController.Config);
  seSyncDelay.Value:=FConfig.SyncDelay;
  FillList;
  if FConfig.ServerCount>0 then
    FCurrent:=0
  else
    FCurrent:=-1;
  FLoading:=True;
  try
    lbServers.ItemIndex:=FCurrent;
  finally
    FLoading:=False;
  end;
  LoadCurrent;
end;


procedure TLSPOptionsFrame.WriteSettings(AOptions: TAbstractIDEOptions);

var
  I : Integer;
  lData : TJSONData;

begin
  if AOptions=Nil then ;
  StoreCurrent;
  FConfig.SyncDelay:=seSyncDelay.Value;
  For I:=0 to FConfig.ServerCount-1 do
    if FConfig.Servers[I].InitializationOptions<>'' then
      try
        lData:=GetJSON(FConfig.Servers[I].InitializationOptions);
        lData.Free;
      except
        on E : Exception do
          AddIDEMessage(mluWarning,Format(SLSPInvalidJSON,[FConfig.Servers[I].Name,E.Message]));
      end;
  if Assigned(LSPController) then
    LSPController.ApplyConfig(FConfig);
end;


class function TLSPOptionsFrame.SupportedOptionsClass: TAbstractIDEOptionsClass;

begin
  Result:=IDEEditorGroups.GetByIndex(GroupEnvironment)^.GroupClass;
end;


end.
