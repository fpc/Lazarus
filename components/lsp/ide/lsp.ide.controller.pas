{
  LSP client IDE controller: language servers, document sync, diagnostics and LSP editor commands.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.controller;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, ExtCtrls, Controls, Forms, Dialogs, Types, LCLType,
  LazLoggerBase, FileUtil, LazFileUtils, SynEdit, SynEditKeyCmds, SynEditTypes,
  SrcEditorIntf, LazIDEIntf, IDEMsgIntf, IDEExternToolIntf, IDECommands, IDEHelpIntf, MacroIntf, ProjectIntf,
  rpc.types, rpc.clienttool, lsp.types, lsp.transport, lsp.client.calls, lsp.document, lsp.client,
  lsp.ide.config, lsp.ide.markup;

Type
  TLSPIDEController = class;

  { TLSPServerInstance }

  // One running language server for one configuration and workspace root
  TLSPServerInstance = class
  private
    FController : TLSPIDEController;
    FConfig : TLSPServerConfig;
    FRootPath : String;
    FTransport : TLSPProcessTransport;
    FClient : TLSPClient;
    FFailed : Boolean;
  public
    // Create the client and transport for aConfig in aRootPath; does not start the server
    constructor Create(aController : TLSPIDEController; aConfig : TLSPServerConfig; const aRootPath : String);
    destructor Destroy; override;
    // Start the server process and send initialize; False if the process cannot be started
    function Start : Boolean;
    // Shut down and stop the server process
    procedure Stop;
    // True when the client completed initialize
    function Ready : Boolean;
    // Settings this server was started with
    property Config : TLSPServerConfig Read FConfig;
    // Workspace root sent to the server
    property RootPath : String Read FRootPath;
    // Protocol client
    property Client : TLSPClient Read FClient;
    // Process transport
    property Transport : TLSPProcessTransport Read FTransport;
    // True after the server could not be started or exited; it is not restarted automatically
    property Failed : Boolean Read FFailed Write FFailed;
  end;

  { TLSPDocInfo }

  // A source file open in the IDE and synchronized with a server
  TLSPDocInfo = class
  public
    FileName : String;
    URI : String;
    Server : TLSPServerInstance;
    Doc : TLSPDocument;
    Dirty : Boolean;
    LastChange : QWord;
    Diagnostics : TLSPDiagnosticArray;
  end;

  { TLSPIDEController }

  TLSPIDEController = class(TComponent)
  private
    FConfig : TLSPConfig;
    FServers : TFPObjectList;
    FDocs : TFPObjectList;
    FTimer : TTimer;
    FHint : THintWindowManager;
    FMessagesDirty : Boolean;
    FInCompletion : Boolean;
    FCompletionDone : Boolean;
    FCompletionList : TLSPCompletionList;
    procedure DoTimer(Sender : TObject);
    procedure DoDataAvailable(Sender : TObject);
    procedure DoEditorCreate(Sender : TObject);
    procedure DoEditorDestroy(Sender : TObject);
    procedure DoEditorTextChanged(Sender : TObject);
    function DoSaveEditorFile(Sender : TObject; aFile : TLazProjectFile; aSaveStep : TSaveEditorFileStep; aTargetFilename : string) : TModalResult;
    function DoProjectOpened(Sender : TObject; aProject : TLazProject) : TModalResult;
    function DoProjectClose(Sender : TObject; aProject : TLazProject) : TModalResult;
    procedure DoIDEClose(Sender : TObject);
    procedure DoServerStderr(Sender : TObject; const aOutput : UTF8String);
    procedure DoServerLog(Sender : TObject; aType : TLSPMessageType; const aMessage : String);
    procedure DoServerShowMessage(Sender : TObject; aType : TLSPMessageType; const aMessage : String);
    procedure DoServerDiagnostics(Sender : TObject; const aURI : String; aVersion : Integer; const aDiagnostics : TLSPDiagnosticArray);
    procedure DoServerInitialized(Sender : TLSPCall; const aResult : TLSPInitializeResult; const aError : TRPCError);
    procedure DoServerApplyEdit(Sender : TObject; const aLabel : String; const aEdit : TLSPWorkspaceEdit; var aApplied : Boolean; var aFailureReason : String);
    procedure DoDocGetText(Sender : TLSPDocument; out aText : String);
    procedure DoEditorCommand(Sender : TObject; AfterProcessing : boolean; var Handled : boolean;
      var Command : TSynEditorCommand; var AChar : TUTF8Char; Data : pointer; HandlerData : pointer);
    procedure DoLocationsReply(Sender : TLSPCall; const aLocations : TLSPLocationArray; const aError : TRPCError);
    procedure DoReferencesReply(Sender : TLSPCall; const aLocations : TLSPLocationArray; const aError : TRPCError);
    procedure DoRenameReply(Sender : TLSPCall; const aEdit : TLSPWorkspaceEdit; const aError : TRPCError);
    procedure DoFormatReply(Sender : TLSPCall; const aEdits : TLSPTextEditArray; const aError : TRPCError);
    procedure DoHoverReply(Sender : TLSPCall; const aHover : TLSPHover; aFound : Boolean; const aError : TRPCError);
    procedure DoSignatureReply(Sender : TLSPCall; const aHelp : TLSPSignatureHelp; const aError : TRPCError);
    procedure DoCompletionReply(Sender : TLSPCall; const aList : TLSPCompletionList; const aError : TRPCError);
    function FindServer(aConfig : TLSPServerConfig; const aRootPath : String) : TLSPServerInstance;
    function ServerForClient(aClient : TObject) : TLSPServerInstance;
    function GetServer(aConfig : TLSPServerConfig; const aRootPath : String) : TLSPServerInstance;
    function RootPathFor(const aFileName : String) : String;
    function FindDoc(const aFileName : String) : TLSPDocInfo;
    function FindDocByURI(const aURI : String) : TLSPDocInfo;
    procedure AttachEditor(aEditor : TSourceEditorInterface);
    procedure DetachFile(const aFileName : String);
    procedure AttachAllEditors;
    procedure StopAllServers;
    procedure CheckServers;
    procedure FlushDocs(aForce : Boolean);
    procedure UpdateMarkups(aInfo : TLSPDocInfo);
    procedure UpdateMessagesView;
    function EditorDoc(aEditor : TSourceEditorInterface; out aInfo : TLSPDocInfo) : Boolean;
    function CaretPosition(aEditor : TSourceEditorInterface; aInfo : TLSPDocInfo) : TLSPPosition;
    function ToLSPCol(aServer : TLSPServerInstance; const aLine : String; aByteX : Integer) : Integer;
    function ToEditorCol(aServer : TLSPServerInstance; const aLine : String; aChar : Integer) : Integer;
    function ToEditorPoint(aServer : TLSPServerInstance; aLines : TStrings; const aPos : TLSPPosition) : TPoint;
    procedure JumpToLocation(aServer : TLSPServerInstance; const aLocation : TLSPLocation);
    function ApplyTextEdits(aServer : TLSPServerInstance; aEditor : TSourceEditorInterface; const aEdits : TLSPTextEditArray) : Integer;
    function ApplyWorkspaceEdit(aServer : TLSPServerInstance; const aEdit : TLSPWorkspaceEdit; out aMessage : String) : Boolean;
    procedure ShowHintAtCaret(aEditor : TSourceEditorInterface; const aText : String);
    procedure ReportNoServer(aEditor : TSourceEditorInterface);
    procedure ReportError(const aError : TRPCError);
  public
    constructor Create(aOwner : TComponent); override;
    destructor Destroy; override;
    // Register IDE event handlers and attach the already open editors
    procedure Init;
    // Remove IDE event handlers and stop all servers
    procedure Done;
    // Replace the configuration, save it and restart the servers
    procedure ApplyConfig(aConfig : TLSPConfig);
    // Stop all servers and start them again for the open editors
    procedure RestartServers;
    // True if a ready server handles the file of aEditor
    function HandlesEditor(aEditor : TSourceEditorInterface) : Boolean;
    // Jump to the definition of the symbol at the caret of the active editor
    procedure GotoDefinition;
    // Jump to the declaration of the symbol at the caret of the active editor
    procedure GotoDeclaration;
    // List the references of the symbol at the caret in the Messages window
    procedure FindReferences;
    // Ask for a new name and rename the symbol at the caret in all files
    procedure RenameSymbol;
    // Format the active editor
    procedure FormatDocument;
    // Show hover information for the symbol at the caret
    procedure ShowHover;
    // Show the signature of the call at the caret
    procedure ShowSignature;
    // Request completion items at the caret of aEditor and wait up to aTimeout ms; False on timeout or error
    function GetCompletionItems(aEditor : TSourceEditorInterface; aTimeout : Integer; out aList : TLSPCompletionList; out aServer : TLSPServerInstance) : Boolean;
    // Convert an LSP position to a 1-based editor byte column and line using aEditor's text
    function LSPToEditorPos(aServer : TLSPServerInstance; aEditor : TSourceEditorInterface; const aPos : TLSPPosition) : TPoint;
    // Current configuration
    property Config : TLSPConfig Read FConfig;
  end;

var
  LSPController : TLSPIDEController = Nil;

// Execute handlers for the IDE commands
procedure LSPCmdGotoDefinition(Sender : TObject);
procedure LSPCmdGotoDeclaration(Sender : TObject);
procedure LSPCmdFindReferences(Sender : TObject);
procedure LSPCmdRename(Sender : TObject);
procedure LSPCmdFormat(Sender : TObject);
procedure LSPCmdHover(Sender : TObject);
procedure LSPCmdSignature(Sender : TObject);
procedure LSPCmdRestart(Sender : TObject);

implementation

uses
  lsp.ide.strings;

const
  TimerInterval = 100;
  StopTimeout = 1500;

procedure LSPCmdGotoDefinition(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.GotoDefinition;
end;


procedure LSPCmdGotoDeclaration(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.GotoDeclaration;
end;


procedure LSPCmdFindReferences(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.FindReferences;
end;


procedure LSPCmdRename(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.RenameSymbol;
end;


procedure LSPCmdFormat(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.FormatDocument;
end;


procedure LSPCmdHover(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.ShowHover;
end;


procedure LSPCmdSignature(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.ShowSignature;
end;


procedure LSPCmdRestart(Sender: TObject);

begin
  if Assigned(LSPController) then
    LSPController.RestartServers;
end;


// Return aText with Markdown code fences, rules and hard line break markers removed
function MarkdownToPlain(const aText : String) : String;

var
  lLines : TStringList;
  I : Integer;
  lLine : String;

begin
  lLines:=TStringList.Create;
  try
    lLines.Text:=aText;
    For I:=lLines.Count-1 downto 0 do
      begin
      lLine:=TrimRight(lLines[I]);
      if (Copy(lLine,1,3)='```') or (lLine='---') then
        lLines.Delete(I)
      else
        lLines[I]:=StringReplace(StringReplace(lLine,'`','',[rfReplaceAll]),'\_','_',[rfReplaceAll]);
      end;
    While (lLines.Count>0) and (Trim(lLines[lLines.Count-1])='') do
      lLines.Delete(lLines.Count-1);
    Result:=TrimRight(lLines.Text);
  finally
    lLines.Free;
  end;
end;


// Return the urgency of the Messages window for a diagnostic severity
function SeverityToUrgency(aSeverity : TLSPDiagnosticSeverity) : TMessageLineUrgency;

begin
  case aSeverity of
    dsError : Result:=mluError;
    dsWarning : Result:=mluWarning;
    dsInformation : Result:=mluNote;
  else
    Result:=mluHint;
  end;
end;


{ TLSPServerInstance }

constructor TLSPServerInstance.Create(aController: TLSPIDEController; aConfig: TLSPServerConfig; const aRootPath: String);

begin
  FController:=aController;
  FConfig:=TLSPServerConfig.Create;
  FConfig.Assign(aConfig);
  FRootPath:=aRootPath;
  FTransport:=TLSPProcessTransport.Create(Nil);
  FTransport.StopTimeout:=StopTimeout;
  FTransport.OnDiagnostic:=@aController.DoServerStderr;
  FTransport.OnDataAvailable:=@aController.DoDataAvailable;
  FClient:=TLSPClient.Create(Nil);
  FClient.Transport:=FTransport;
  FClient.RootPath:=aRootPath;
  FClient.ClientName:='Lazarus IDE';
  FClient.InitializationOptions:=aConfig.InitializationOptions;
  FClient.DefaultTimeout:=30000;
  FClient.OnLogMessage:=@aController.DoServerLog;
  FClient.OnShowMessage:=@aController.DoServerShowMessage;
  FClient.OnDiagnostics:=@aController.DoServerDiagnostics;
  FClient.OnInitialized:=@aController.DoServerInitialized;
  FClient.OnApplyEdit:=@aController.DoServerApplyEdit;
end;


destructor TLSPServerInstance.Destroy;

begin
  Stop;
  FreeAndNil(FClient);
  FreeAndNil(FTransport);
  FreeAndNil(FConfig);
  inherited Destroy;
end;


function TLSPServerInstance.Start: Boolean;

var
  lExe,lArg : String;
  lArgs : TStringList;
  I : Integer;

begin
  Result:=False;
  lExe:=FConfig.Command;
  IDEMacros.SubstituteMacros(lExe);
  if not FilenameIsAbsolute(lExe) then
    lExe:=FindDefaultExecutablePath(lExe);
  if (lExe='') or not FileExists(lExe) then
    begin
    FFailed:=True;
    AddIDEMessage(mluError,Format(SLSPServerStartFailed,[FConfig.Name,FConfig.Command]),'',0,0,SLSPMessagesView);
    exit;
    end;
  lArgs:=TStringList.Create;
  try
    For I:=0 to FConfig.Arguments.Count-1 do
      begin
      lArg:=FConfig.Arguments[I];
      if Trim(lArg)='' then
        continue;
      IDEMacros.SubstituteMacros(lArg);
      lArgs.Add(lArg);
      end;
    FTransport.Executable:=lExe;
    FTransport.Arguments:=lArgs;
  finally
    lArgs.Free;
  end;
  FTransport.CurrentDirectory:=FRootPath;
  try
    FClient.Start;
    Result:=True;
    DebugLn(['LSP: ',Format(SLSPServerStarted,[FConfig.Name,FRootPath])]);
  except
    on E : Exception do
      begin
      FFailed:=True;
      AddIDEMessage(mluError,Format(SLSPServerStartFailed,[FConfig.Name,E.Message]),'',0,0,SLSPMessagesView);
      end;
  end;
end;


procedure TLSPServerInstance.Stop;

begin
  if Assigned(FClient) and Assigned(FTransport) and FTransport.Connected then
    try
      FClient.Stop(StopTimeout);
    except
      on E : Exception do
        DebugLn(['LSP: error stopping ',FConfig.Name,': ',E.Message]);
    end;
end;


function TLSPServerInstance.Ready: Boolean;

begin
  Result:=Assigned(FClient) and (FClient.State=lcsReady);
end;


{ TLSPIDEController }

constructor TLSPIDEController.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FConfig:=TLSPConfig.Create;
  FServers:=TFPObjectList.Create(True);
  FDocs:=TFPObjectList.Create(True);
  FTimer:=TTimer.Create(Self);
  FTimer.Enabled:=False;
  FTimer.Interval:=TimerInterval;
  FTimer.OnTimer:=@DoTimer;
  FHint:=THintWindowManager.Create;
end;


destructor TLSPIDEController.Destroy;

begin
  Done;
  FreeAndNil(FHint);
  FreeAndNil(FDocs);
  FreeAndNil(FServers);
  FreeAndNil(FConfig);
  if LSPController=Self then
    LSPController:=Nil;
  inherited Destroy;
end;


procedure TLSPIDEController.Init;

begin
  FConfig.Load;
  SourceEditorManagerIntf.RegisterChangeEvent(semEditorCreate,@DoEditorCreate);
  SourceEditorManagerIntf.RegisterChangeEvent(semEditorCloned,@DoEditorCreate);
  SourceEditorManagerIntf.RegisterChangeEvent(semEditorDestroy,@DoEditorDestroy);
  SourceEditorManagerIntf.RegisterChangeEvent(semEditorTextChanged,@DoEditorTextChanged);
  LazarusIDE.AddHandlerOnSaveEditorFile(@DoSaveEditorFile);
  LazarusIDE.AddHandlerOnProjectOpened(@DoProjectOpened);
  LazarusIDE.AddHandlerOnProjectClose(@DoProjectClose);
  LazarusIDE.AddHandlerOnIDEClose(@DoIDEClose);
  FTimer.Enabled:=True;
  AttachAllEditors;
end;


procedure TLSPIDEController.Done;

begin
  if Assigned(FTimer) then
    FTimer.Enabled:=False;
  if Assigned(SourceEditorManagerIntf) then
    begin
    SourceEditorManagerIntf.UnRegisterChangeEvent(semEditorCreate,@DoEditorCreate);
    SourceEditorManagerIntf.UnRegisterChangeEvent(semEditorCloned,@DoEditorCreate);
    SourceEditorManagerIntf.UnRegisterChangeEvent(semEditorDestroy,@DoEditorDestroy);
    SourceEditorManagerIntf.UnRegisterChangeEvent(semEditorTextChanged,@DoEditorTextChanged);
    end;
  if Assigned(LazarusIDE) then
    begin
    LazarusIDE.RemoveHandlerOnSaveEditorFile(@DoSaveEditorFile);
    LazarusIDE.RemoveHandlerOnProjectOpened(@DoProjectOpened);
    LazarusIDE.RemoveHandlerOnProjectClose(@DoProjectClose);
    LazarusIDE.RemoveHandlerOnIDEClose(@DoIDEClose);
    end;
  StopAllServers;
end;


procedure TLSPIDEController.ApplyConfig(aConfig: TLSPConfig);

begin
  FConfig.Assign(aConfig);
  FConfig.Save;
  RestartServers;
end;


procedure TLSPIDEController.StopAllServers;

begin
  if Assigned(FDocs) then
    FDocs.Clear;
  if Assigned(FServers) then
    FServers.Clear;
end;


procedure TLSPIDEController.RestartServers;

begin
  StopAllServers;
  FMessagesDirty:=True;
  AttachAllEditors;
end;


procedure TLSPIDEController.AttachAllEditors;

var
  I : Integer;

begin
  if SourceEditorManagerIntf=Nil then
    exit;
  For I:=0 to SourceEditorManagerIntf.UniqueSourceEditorCount-1 do
    AttachEditor(SourceEditorManagerIntf.UniqueSourceEditors[I]);
end;


function TLSPIDEController.RootPathFor(const aFileName: String): String;

var
  lProject : TLazProject;

begin
  Result:='';
  lProject:=LazarusIDE.ActiveProject;
  if Assigned(lProject) and FilenameIsAbsolute(lProject.ProjectInfoFile) then
    Result:=ExtractFilePath(lProject.ProjectInfoFile);
  if Result='' then
    Result:=ExtractFilePath(aFileName);
end;


function TLSPIDEController.FindServer(aConfig: TLSPServerConfig; const aRootPath: String): TLSPServerInstance;

var
  I : Integer;

begin
  For I:=0 to FServers.Count-1 do
    begin
    Result:=TLSPServerInstance(FServers[I]);
    if SameText(Result.Config.Name,aConfig.Name) and (CompareFilenames(Result.RootPath,aRootPath)=0) then
      exit;
    end;
  Result:=Nil;
end;


function TLSPIDEController.ServerForClient(aClient: TObject): TLSPServerInstance;

var
  I : Integer;

begin
  For I:=0 to FServers.Count-1 do
    begin
    Result:=TLSPServerInstance(FServers[I]);
    if (Result.Client=aClient) or (Result.Transport=aClient) then
      exit;
    end;
  Result:=Nil;
end;


function TLSPIDEController.GetServer(aConfig: TLSPServerConfig; const aRootPath: String): TLSPServerInstance;

begin
  Result:=FindServer(aConfig,aRootPath);
  if Assigned(Result) then
    begin
    if Result.Failed then
      Result:=Nil;
    exit;
    end;
  Result:=TLSPServerInstance.Create(Self,aConfig,aRootPath);
  FServers.Add(Result);
  if not Result.Start then
    Result:=Nil;
end;


function TLSPIDEController.FindDoc(const aFileName: String): TLSPDocInfo;

var
  I : Integer;

begin
  For I:=0 to FDocs.Count-1 do
    begin
    Result:=TLSPDocInfo(FDocs[I]);
    if CompareFilenames(Result.FileName,aFileName)=0 then
      exit;
    end;
  Result:=Nil;
end;


function TLSPIDEController.FindDocByURI(const aURI: String): TLSPDocInfo;

var
  I : Integer;

begin
  For I:=0 to FDocs.Count-1 do
    begin
    Result:=TLSPDocInfo(FDocs[I]);
    if Result.URI=aURI then
      exit;
    end;
  Result:=FindDoc(LSPURIToFileName(aURI));
end;


procedure TLSPIDEController.AttachEditor(aEditor: TSourceEditorInterface);

var
  lConfig : TLSPServerConfig;
  lServer : TLSPServerInstance;
  lInfo : TLSPDocInfo;
  lFileName : String;

begin
  if aEditor=Nil then
    exit;
  lFileName:=aEditor.FileName;
  if (aEditor.EditorControl is TSynEdit) then
    begin
    TSynEdit(aEditor.EditorControl).UnregisterCommandHandler(@DoEditorCommand);
    TSynEdit(aEditor.EditorControl).RegisterCommandHandler(@DoEditorCommand,Nil,[hcfInit]);
    end;
  if (lFileName='') or not FilenameIsAbsolute(lFileName) then
    exit;
  if Assigned(FindDoc(lFileName)) then
    exit;
  lConfig:=FConfig.FindServerForFile(lFileName);
  if lConfig=Nil then
    exit;
  lServer:=GetServer(lConfig,RootPathFor(lFileName));
  if lServer=Nil then
    exit;
  lInfo:=TLSPDocInfo.Create;
  lInfo.FileName:=lFileName;
  lInfo.URI:=LSPFileNameToURI(lFileName);
  lInfo.Server:=lServer;
  if lConfig.LanguageID<>'' then
    lInfo.Doc:=lServer.Client.Documents.Add(lInfo.URI,lConfig.LanguageID)
  else
    lInfo.Doc:=lServer.Client.Documents.Add(lInfo.URI,LowerCase(Copy(ExtractFileExt(lFileName),2,MaxInt)));
  lInfo.Doc.OnGetText:=@DoDocGetText;
  lInfo.Doc.Data:=lInfo;
  FDocs.Add(lInfo);
  lInfo.Doc.Open('');
end;


procedure TLSPIDEController.DetachFile(const aFileName: String);

var
  lInfo : TLSPDocInfo;

begin
  lInfo:=FindDoc(aFileName);
  if lInfo=Nil then
    exit;
  if Assigned(lInfo.Server) and Assigned(lInfo.Server.Client) then
    lInfo.Server.Client.Documents.Remove(lInfo.URI);
  if Length(lInfo.Diagnostics)>0 then
    FMessagesDirty:=True;
  FDocs.Remove(lInfo);
end;


procedure TLSPIDEController.DoEditorCreate(Sender: TObject);

begin
  if Sender is TSourceEditorInterface then
    AttachEditor(TSourceEditorInterface(Sender));
end;


procedure TLSPIDEController.DoEditorDestroy(Sender: TObject);

var
  lFileName : String;
  lOther : TSourceEditorInterface;

begin
  if not (Sender is TSourceEditorInterface) then
    exit;
  lFileName:=TSourceEditorInterface(Sender).FileName;
  lOther:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(lFileName);
  if (lOther=Nil) or (lOther=Sender) then
    DetachFile(lFileName);
end;


procedure TLSPIDEController.DoEditorTextChanged(Sender: TObject);

var
  lInfo : TLSPDocInfo;

begin
  if not (Sender is TSourceEditorInterface) then
    exit;
  lInfo:=FindDoc(TSourceEditorInterface(Sender).FileName);
  if lInfo=Nil then
    exit;
  lInfo.Dirty:=True;
  lInfo.LastChange:=GetTickCount64;
end;


function TLSPIDEController.DoSaveEditorFile(Sender: TObject; aFile: TLazProjectFile; aSaveStep: TSaveEditorFileStep;
  aTargetFilename: string): TModalResult;

var
  lInfo : TLSPDocInfo;
  lEditor : TSourceEditorInterface;

begin
  Result:=mrOK;
  case aSaveStep of
    sefsAfterWrite:
      begin
      lInfo:=FindDoc(aTargetFilename);
      if Assigned(lInfo) then
        begin
        if lInfo.Dirty then
          begin
          lInfo.Doc.SetText('');
          lInfo.Dirty:=False;
          end;
        lInfo.Doc.Save;
        end;
      end;
    sefsSavedAs:
      begin
      DetachFile(aTargetFilename);
      if Assigned(aFile) then
        begin
        lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(aFile.Filename);
        AttachEditor(lEditor);
        end;
      end;
  else
    ;
  end;
end;


function TLSPIDEController.DoProjectOpened(Sender: TObject; aProject: TLazProject): TModalResult;

begin
  Result:=mrOK;
  RestartServers;
end;


function TLSPIDEController.DoProjectClose(Sender: TObject; aProject: TLazProject): TModalResult;

begin
  Result:=mrOK;
  StopAllServers;
  FMessagesDirty:=True;
end;


procedure TLSPIDEController.DoIDEClose(Sender: TObject);

begin
  FTimer.Enabled:=False;
  StopAllServers;
end;


procedure TLSPIDEController.DoDocGetText(Sender: TLSPDocument; out aText: String);

var
  lInfo : TLSPDocInfo;
  lEditor : TSourceEditorInterface;

begin
  aText:='';
  lInfo:=TLSPDocInfo(Sender.Data);
  if lInfo=Nil then
    exit;
  lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(lInfo.FileName);
  if Assigned(lEditor) then
    aText:=lEditor.SourceText
  else if FileExists(lInfo.FileName) then
    aText:=ReadFileToString(lInfo.FileName);
end;


procedure TLSPIDEController.DoDataAvailable(Sender: TObject);

var
  lServer : TLSPServerInstance;

begin
  lServer:=ServerForClient(Sender);
  if Assigned(lServer) then
    lServer.Client.CheckMessages;
end;


procedure TLSPIDEController.CheckServers;

var
  I : Integer;
  lServer : TLSPServerInstance;

begin
  For I:=0 to FServers.Count-1 do
    begin
    lServer:=TLSPServerInstance(FServers[I]);
    if not lServer.Transport.Connected then
      continue;
    lServer.Client.CheckMessages;
    While lServer.Transport.CheckDiagnostic do ;
    if lServer.Transport.EndOfOutput and not lServer.Transport.Running then
      begin
      AddIDEMessage(mluError,Format(SLSPServerExited,[lServer.Config.Name,lServer.Transport.ExitCode]),'',0,0,SLSPMessagesView);
      lServer.Failed:=True;
      lServer.Client.ConnectionLost;
      lServer.Transport.Disconnect(True);
      end;
    end;
end;


procedure TLSPIDEController.FlushDocs(aForce: Boolean);

var
  I : Integer;
  lInfo : TLSPDocInfo;
  lNow : QWord;

begin
  lNow:=GetTickCount64;
  For I:=0 to FDocs.Count-1 do
    begin
    lInfo:=TLSPDocInfo(FDocs[I]);
    if not lInfo.Dirty then
      continue;
    if not aForce and (lNow-lInfo.LastChange<QWord(FConfig.SyncDelay)) then
      continue;
    lInfo.Dirty:=False;
    lInfo.Doc.SetText('');
    if lInfo.Doc.IsOpen then
      lInfo.Doc.Flush;
    end;
end;


procedure TLSPIDEController.DoTimer(Sender: TObject);

begin
  try
    CheckServers;
    FlushDocs(False);
    if FMessagesDirty then
      UpdateMessagesView;
  except
    on E : Exception do
      DebugLn(['LSP: timer error ',E.ClassName,': ',E.Message]);
  end;
end;


procedure TLSPIDEController.DoServerStderr(Sender: TObject; const aOutput: UTF8String);

var
  lServer : TLSPServerInstance;

begin
  lServer:=ServerForClient(Sender);
  if Assigned(lServer) then
    DebugLn(['LSP[',lServer.Config.Name,']: ',aOutput])
  else
    DebugLn(['LSP: ',aOutput]);
end;


procedure TLSPIDEController.DoServerLog(Sender: TObject; aType: TLSPMessageType; const aMessage: String);

var
  lServer : TLSPServerInstance;

begin
  lServer:=ServerForClient(Sender);
  if Assigned(lServer) then
    DebugLn(['LSP[',lServer.Config.Name,'] log: ',aMessage]);
end;


procedure TLSPIDEController.DoServerShowMessage(Sender: TObject; aType: TLSPMessageType; const aMessage: String);

var
  lServer : TLSPServerInstance;
  lName : String;

begin
  lServer:=ServerForClient(Sender);
  if Assigned(lServer) then
    lName:=lServer.Config.Name
  else
    lName:='';
  case aType of
    lmtError : AddIDEMessage(mluError,Format(SLSPServerError,[lName,aMessage]),'',0,0,SLSPMessagesView);
    lmtWarning : AddIDEMessage(mluWarning,Format(SLSPServerError,[lName,aMessage]),'',0,0,SLSPMessagesView);
  else
    AddIDEMessage(mluNote,Format(SLSPServerError,[lName,aMessage]),'',0,0,SLSPMessagesView);
  end;
end;


procedure TLSPIDEController.DoServerInitialized(Sender: TLSPCall; const aResult: TLSPInitializeResult; const aError: TRPCError);

var
  lServer : TLSPServerInstance;

begin
  lServer:=ServerForClient(Sender.Client);
  if (lServer=Nil) or aError.IsSuccess then
    exit;
  lServer.Failed:=True;
  AddIDEMessage(mluError,Format(SLSPInitFailed,[lServer.Config.Name,aError.Message]),'',0,0,SLSPMessagesView);
end;


procedure TLSPIDEController.DoServerDiagnostics(Sender: TObject; const aURI: String; aVersion: Integer; const aDiagnostics: TLSPDiagnosticArray);

var
  lInfo : TLSPDocInfo;

begin
  lInfo:=FindDocByURI(aURI);
  if lInfo=Nil then
    exit;
  lInfo.Diagnostics:=aDiagnostics;
  UpdateMarkups(lInfo);
  FMessagesDirty:=True;
end;


procedure TLSPIDEController.DoServerApplyEdit(Sender: TObject; const aLabel: String; const aEdit: TLSPWorkspaceEdit;
  var aApplied: Boolean; var aFailureReason: String);

var
  lServer : TLSPServerInstance;

begin
  lServer:=ServerForClient(Sender);
  aApplied:=Assigned(lServer) and ApplyWorkspaceEdit(lServer,aEdit,aFailureReason);
end;


function TLSPIDEController.ToLSPCol(aServer: TLSPServerInstance; const aLine: String; aByteX: Integer): Integer;

begin
  if aServer.Client.PositionEncoding='utf-8' then
    Result:=aByteX-1
  else
    Result:=LSPUTF8ToUTF16Offset(aLine,aByteX-1);
end;


function TLSPIDEController.ToEditorCol(aServer: TLSPServerInstance; const aLine: String; aChar: Integer): Integer;

begin
  if aServer.Client.PositionEncoding='utf-8' then
    Result:=aChar+1
  else
    Result:=LSPUTF16ToUTF8Offset(aLine,aChar)+1;
end;


function TLSPIDEController.ToEditorPoint(aServer: TLSPServerInstance; aLines: TStrings; const aPos: TLSPPosition): TPoint;

var
  lLine : String;

begin
  Result.Y:=aPos.Line+1;
  if (aLines=Nil) or (aLines.Count=0) then
    begin
    Result.X:=aPos.Character+1;
    exit;
    end;
  if Result.Y>aLines.Count then
    begin
    Result.Y:=aLines.Count;
    Result.X:=Length(aLines[Result.Y-1])+1;
    exit;
    end;
  if Result.Y<1 then
    Result.Y:=1;
  lLine:=aLines[Result.Y-1];
  Result.X:=ToEditorCol(aServer,lLine,aPos.Character);
  if Result.X>Length(lLine)+1 then
    Result.X:=Length(lLine)+1;
end;


function TLSPIDEController.LSPToEditorPos(aServer: TLSPServerInstance; aEditor: TSourceEditorInterface; const aPos: TLSPPosition): TPoint;

begin
  Result:=ToEditorPoint(aServer,aEditor.Lines,aPos);
end;


function TLSPIDEController.CaretPosition(aEditor: TSourceEditorInterface; aInfo: TLSPDocInfo): TLSPPosition;

var
  lCaret : TPoint;
  lLine : String;

begin
  lCaret:=aEditor.CursorTextXY;
  if (lCaret.Y>=1) and (lCaret.Y<=aEditor.LineCount) then
    lLine:=aEditor.Lines[lCaret.Y-1]
  else
    lLine:='';
  Result:=TLSPPosition.Create(lCaret.Y-1,ToLSPCol(aInfo.Server,lLine,lCaret.X));
end;


procedure TLSPIDEController.UpdateMarkups(aInfo: TLSPDocInfo);

var
  lEditor : TSourceEditorInterface;
  lSpans : TLSPMarkSpanArray;
  lCount,I,lLine : Integer;
  lDiag : TLSPDiagnostic;
  lStart,lEnd : TPoint;
  lLines : TStrings;

  // Add a span for one editor line
  procedure AddSpan(aLine, aStartX, aEndX : Integer);

  var
    lLen : Integer;

  begin
    if (aLine<1) or (aLine>lLines.Count) then
      exit;
    lLen:=Length(lLines[aLine-1]);
    if aEndX<=aStartX then
      begin
      if aStartX>lLen then
        aStartX:=lLen;
      if aStartX<1 then
        aStartX:=1;
      aEndX:=aStartX+1;
      end;
    if lCount>=Length(lSpans) then
      SetLength(lSpans,lCount*2+4);
    lSpans[lCount].Line:=aLine;
    lSpans[lCount].StartX:=aStartX;
    lSpans[lCount].EndX:=aEndX;
    lSpans[lCount].Severity:=lDiag.Severity;
    lSpans[lCount].Message:=lDiag.Message;
    Inc(lCount);
  end;

begin
  For I:=0 to SourceEditorManagerIntf.SourceEditorCount-1 do
    begin
    lEditor:=SourceEditorManagerIntf.SourceEditors[I];
    if (CompareFilenames(lEditor.FileName,aInfo.FileName)<>0) or not (lEditor.EditorControl is TSynEdit) then
      continue;
    lLines:=lEditor.Lines;
    lSpans:=[];
    lCount:=0;
    for lDiag in aInfo.Diagnostics do
      begin
      lStart:=ToEditorPoint(aInfo.Server,lLines,lDiag.Range.StartPos);
      lEnd:=ToEditorPoint(aInfo.Server,lLines,lDiag.Range.EndPos);
      if lEnd.Y<=lStart.Y then
        AddSpan(lStart.Y,lStart.X,lEnd.X)
      else
        begin
        AddSpan(lStart.Y,lStart.X,Length(lLines[lStart.Y-1])+1);
        For lLine:=lStart.Y+1 to lEnd.Y-1 do
          AddSpan(lLine,1,Length(lLines[lLine-1])+1);
        if lEnd.X>1 then
          AddSpan(lEnd.Y,1,lEnd.X);
        end;
      end;
    SetLength(lSpans,lCount);
    GetDiagnosticMarkup(TSynEdit(lEditor.EditorControl)).SetSpans(lSpans);
    end;
end;


procedure TLSPIDEController.UpdateMessagesView;

var
  lView : TExtToolView;
  I : Integer;
  lInfo : TLSPDocInfo;
  lDiag : TLSPDiagnostic;
  lEditor : TSourceEditorInterface;
  lPos : TPoint;
  lMsg : String;

begin
  FMessagesDirty:=False;
  if IDEMessagesWindow=Nil then
    exit;
  lView:=IDEMessagesWindow.GetView(SLSPMessagesView,False);
  if Assigned(lView) then
    IDEMessagesWindow.DeleteView(lView);
  For I:=0 to FDocs.Count-1 do
    begin
    lInfo:=TLSPDocInfo(FDocs[I]);
    if Length(lInfo.Diagnostics)=0 then
      continue;
    lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(lInfo.FileName);
    for lDiag in lInfo.Diagnostics do
      begin
      if Assigned(lEditor) then
        lPos:=ToEditorPoint(lInfo.Server,lEditor.Lines,lDiag.Range.StartPos)
      else
        lPos:=Point(lDiag.Range.StartPos.Character+1,lDiag.Range.StartPos.Line+1);
      lMsg:=lDiag.Message;
      if lDiag.Source<>'' then
        lMsg:=lDiag.Source+': '+lMsg;
      IDEMessagesWindow.AddCustomMessage(SeverityToUrgency(lDiag.Severity),lMsg,lInfo.FileName,lPos.Y,lPos.X,SLSPMessagesView);
      end;
    end;
end;


function TLSPIDEController.EditorDoc(aEditor: TSourceEditorInterface; out aInfo: TLSPDocInfo): Boolean;

begin
  aInfo:=Nil;
  if Assigned(aEditor) then
    aInfo:=FindDoc(aEditor.FileName);
  Result:=Assigned(aInfo) and Assigned(aInfo.Server) and aInfo.Server.Ready;
  if Result then
    FlushDocs(True);
end;


function TLSPIDEController.HandlesEditor(aEditor: TSourceEditorInterface): Boolean;

var
  lInfo : TLSPDocInfo;

begin
  lInfo:=Nil;
  if Assigned(aEditor) then
    lInfo:=FindDoc(aEditor.FileName);
  Result:=Assigned(lInfo) and Assigned(lInfo.Server) and lInfo.Server.Ready;
end;


procedure TLSPIDEController.ReportNoServer(aEditor: TSourceEditorInterface);

var
  lName : String;

begin
  if Assigned(aEditor) then
    lName:=ExtractFileName(aEditor.FileName)
  else
    lName:='';
  AddIDEMessage(mluNote,Format(SLSPNoServer,[lName]),'',0,0,SLSPMessagesView);
end;


procedure TLSPIDEController.ReportError(const aError: TRPCError);

begin
  if aError.Code=RPCErrRequestCancelled then
    exit;
  AddIDEMessage(mluError,Format(SLSPRequestFailed,[aError.Message]),'',0,0,SLSPMessagesView);
end;


procedure TLSPIDEController.DoEditorCommand(Sender: TObject; AfterProcessing: boolean; var Handled: boolean;
  var Command: TSynEditorCommand; var AChar: TUTF8Char; Data: pointer; HandlerData: pointer);

var
  lEditor : TSourceEditorInterface;

begin
  if Handled or (Command<>ecFindDeclaration) then
    exit;
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if (lEditor=Nil) or (lEditor.EditorControl<>Sender) or not HandlesEditor(lEditor) then
    exit;
  Handled:=True;
  Command:=ecNone;
  GotoDefinition;
end;


procedure TLSPIDEController.JumpToLocation(aServer: TLSPServerInstance; const aLocation: TLSPLocation);

var
  lFileName : String;
  lEditor : TSourceEditorInterface;
  lPos : TPoint;

begin
  lFileName:=LSPURIToFileName(aLocation.URI);
  if lFileName='' then
    exit;
  if LazarusIDE.DoOpenEditorFile(lFileName,-1,-1,[ofOnlyIfExists,ofRegularFile,ofDoNotLoadResource,ofAddToRecent])<>mrOK then
    exit;
  lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(lFileName);
  if lEditor=Nil then
    exit;
  lPos:=ToEditorPoint(aServer,lEditor.Lines,aLocation.Range.StartPos);
  LazarusIDE.DoJumpToCodePosition(lEditor,lPos.X,lPos.Y,-1,-1,-1,[jfAddJumpPoint,jfFocusEditor]);
end;


procedure TLSPIDEController.DoLocationsReply(Sender: TLSPCall; const aLocations: TLSPLocationArray; const aError: TRPCError);

var
  lServer : TLSPServerInstance;

begin
  if aError.IsError then
    begin
    ReportError(aError);
    exit;
    end;
  lServer:=ServerForClient(Sender.Client);
  if lServer=Nil then
    exit;
  if Length(aLocations)=0 then
    AddIDEMessage(mluNote,SLSPNoResult,'',0,0,SLSPMessagesView)
  else
    JumpToLocation(lServer,aLocations[0]);
end;


procedure TLSPIDEController.GotoDefinition;

var
  lEditor : TSourceEditorInterface;
  lInfo : TLSPDocInfo;

begin
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if not EditorDoc(lEditor,lInfo) then
    begin
    ReportNoServer(lEditor);
    exit;
    end;
  lInfo.Server.Client.Definition(lInfo.URI,CaretPosition(lEditor,lInfo),@DoLocationsReply);
end;


procedure TLSPIDEController.GotoDeclaration;

var
  lEditor : TSourceEditorInterface;
  lInfo : TLSPDocInfo;

begin
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if not EditorDoc(lEditor,lInfo) then
    begin
    ReportNoServer(lEditor);
    exit;
    end;
  if lInfo.Server.Client.InitializeResult.Capabilities.Declaration then
    lInfo.Server.Client.Locations(TLSPDeclarationCall,lInfo.URI,CaretPosition(lEditor,lInfo),@DoLocationsReply)
  else
    lInfo.Server.Client.Definition(lInfo.URI,CaretPosition(lEditor,lInfo),@DoLocationsReply);
end;


procedure TLSPIDEController.DoReferencesReply(Sender: TLSPCall; const aLocations: TLSPLocationArray; const aError: TRPCError);

var
  lServer : TLSPServerInstance;
  lView : TExtToolView;
  lLoc : TLSPLocation;
  lFileName,lText : String;
  lEditor : TSourceEditorInterface;
  lLines : TStringList;
  lPos : TPoint;

begin
  if aError.IsError then
    begin
    ReportError(aError);
    exit;
    end;
  lServer:=ServerForClient(Sender.Client);
  if (lServer=Nil) or (IDEMessagesWindow=Nil) then
    exit;
  lView:=IDEMessagesWindow.GetView(SLSPReferencesView,False);
  if Assigned(lView) then
    IDEMessagesWindow.DeleteView(lView);
  IDEMessagesWindow.AddCustomMessage(mluImportant,Format(SLSPReferencesFound,[Length(aLocations)]),'',0,0,SLSPReferencesView);
  lLines:=TStringList.Create;
  try
    for lLoc in aLocations do
      begin
      lFileName:=LSPURIToFileName(lLoc.URI);
      lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(lFileName);
      lLines.Clear;
      if Assigned(lEditor) then
        lLines.Assign(lEditor.Lines)
      else if FileExists(lFileName) then
        lLines.LoadFromFile(lFileName);
      lPos:=ToEditorPoint(lServer,lLines,lLoc.Range.StartPos);
      if (lPos.Y>=1) and (lPos.Y<=lLines.Count) then
        lText:=Trim(lLines[lPos.Y-1])
      else
        lText:='';
      IDEMessagesWindow.AddCustomMessage(mluImportant,lText,lFileName,lPos.Y,lPos.X,SLSPReferencesView);
      end;
  finally
    lLines.Free;
  end;
end;


procedure TLSPIDEController.FindReferences;

var
  lEditor : TSourceEditorInterface;
  lInfo : TLSPDocInfo;

begin
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if not EditorDoc(lEditor,lInfo) then
    begin
    ReportNoServer(lEditor);
    exit;
    end;
  lInfo.Server.Client.References(lInfo.URI,CaretPosition(lEditor,lInfo),True,@DoReferencesReply);
end;


function TLSPIDEController.ApplyTextEdits(aServer: TLSPServerInstance; aEditor: TSourceEditorInterface; const aEdits: TLSPTextEditArray): Integer;

var
  lEdits : TLSPTextEditArray;
  I,J : Integer;
  lEdit : TLSPTextEdit;
  lStart,lEnd : TPoint;

  // True if edit A starts after edit B
  function After(const A, B : TLSPTextEdit) : Boolean;

  begin
    Result:=(A.Range.StartPos.Line>B.Range.StartPos.Line)
            or ((A.Range.StartPos.Line=B.Range.StartPos.Line) and (A.Range.StartPos.Character>B.Range.StartPos.Character));
  end;

begin
  Result:=0;
  lEdits:=Copy(aEdits);
  For I:=1 to Length(lEdits)-1 do
    begin
    lEdit:=lEdits[I];
    J:=I;
    While (J>0) and After(lEdit,lEdits[J-1]) do
      begin
      lEdits[J]:=lEdits[J-1];
      Dec(J);
      end;
    lEdits[J]:=lEdit;
    end;
  aEditor.BeginUndoBlock;
  try
    for lEdit in lEdits do
      begin
      lStart:=ToEditorPoint(aServer,aEditor.Lines,lEdit.Range.StartPos);
      lEnd:=ToEditorPoint(aServer,aEditor.Lines,lEdit.Range.EndPos);
      aEditor.ReplaceText(lStart,lEnd,StringReplace(lEdit.NewText,#13#10,#10,[rfReplaceAll]));
      Inc(Result);
      end;
  finally
    aEditor.EndUndoBlock;
  end;
end;


function TLSPIDEController.ApplyWorkspaceEdit(aServer: TLSPServerInstance; const aEdit: TLSPWorkspaceEdit; out aMessage: String): Boolean;

var
  lDocEdit : TLSPDocumentEdit;
  lFileName : String;
  lEditor : TSourceEditorInterface;
  lCount,lFiles : Integer;

begin
  Result:=True;
  aMessage:='';
  lCount:=0;
  lFiles:=0;
  for lDocEdit in aEdit.DocumentEdits do
    begin
    if Length(lDocEdit.Edits)=0 then
      continue;
    lFileName:=LSPURIToFileName(lDocEdit.URI);
    lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(lFileName);
    if (lEditor=Nil) and (lFileName<>'') then
      if LazarusIDE.DoOpenEditorFile(lFileName,-1,-1,[ofOnlyIfExists,ofRegularFile,ofDoNotLoadResource])=mrOK then
        lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(lFileName);
    if lEditor=Nil then
      begin
      Result:=False;
      aMessage:=Format(SLSPEditFileFailed,[lFileName]);
      AddIDEMessage(mluError,aMessage,'',0,0,SLSPMessagesView);
      continue;
      end;
    Inc(lCount,ApplyTextEdits(aServer,lEditor,lDocEdit.Edits));
    Inc(lFiles);
    end;
  if aEdit.SkippedFileOperations>0 then
    AddIDEMessage(mluWarning,Format(SLSPFileOpsSkipped,[aEdit.SkippedFileOperations]),'',0,0,SLSPMessagesView);
  AddIDEMessage(mluNote,Format(SLSPEditsApplied,[lCount,lFiles]),'',0,0,SLSPMessagesView);
end;


procedure TLSPIDEController.DoRenameReply(Sender: TLSPCall; const aEdit: TLSPWorkspaceEdit; const aError: TRPCError);

var
  lServer : TLSPServerInstance;
  lMsg : String;

begin
  if aError.IsError then
    begin
    ReportError(aError);
    exit;
    end;
  lServer:=ServerForClient(Sender.Client);
  if Assigned(lServer) then
    ApplyWorkspaceEdit(lServer,aEdit,lMsg);
end;


procedure TLSPIDEController.RenameSymbol;

var
  lEditor : TSourceEditorInterface;
  lInfo : TLSPDocInfo;
  lName : String;
  lPos : TLSPPosition;

begin
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if not EditorDoc(lEditor,lInfo) then
    begin
    ReportNoServer(lEditor);
    exit;
    end;
  lPos:=CaretPosition(lEditor,lInfo);
  lName:='';
  if lEditor.EditorControl is TSynEdit then
    lName:=TSynEdit(lEditor.EditorControl).GetWordAtRowCol(lEditor.CursorTextXY);
  if not InputQuery(SLSPRenameCaption,SLSPRenamePrompt,lName) or (Trim(lName)='') then
    exit;
  lInfo.Server.Client.Rename(lInfo.URI,lPos,Trim(lName),@DoRenameReply);
end;


procedure TLSPIDEController.DoFormatReply(Sender: TLSPCall; const aEdits: TLSPTextEditArray; const aError: TRPCError);

var
  lServer : TLSPServerInstance;
  lEditor : TSourceEditorInterface;

begin
  if aError.IsError then
    begin
    ReportError(aError);
    exit;
    end;
  lServer:=ServerForClient(Sender.Client);
  lEditor:=SourceEditorManagerIntf.SourceEditorIntfWithFilename(LSPURIToFileName(Sender.URI));
  if Assigned(lServer) and Assigned(lEditor) and (Length(aEdits)>0) then
    ApplyTextEdits(lServer,lEditor,aEdits);
end;


procedure TLSPIDEController.FormatDocument;

var
  lEditor : TSourceEditorInterface;
  lInfo : TLSPDocInfo;
  lTabWidth : Integer;
  lSpaces : Boolean;

begin
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if not EditorDoc(lEditor,lInfo) then
    begin
    ReportNoServer(lEditor);
    exit;
    end;
  lTabWidth:=2;
  lSpaces:=True;
  if lEditor.EditorControl is TSynEdit then
    begin
    lTabWidth:=TSynEdit(lEditor.EditorControl).TabWidth;
    lSpaces:=eoTabsToSpaces in TSynEdit(lEditor.EditorControl).Options;
    end;
  lInfo.Server.Client.Formatting(lInfo.URI,lTabWidth,lSpaces,@DoFormatReply);
end;


procedure TLSPIDEController.ShowHintAtCaret(aEditor: TSourceEditorInterface; const aText: String);

var
  lPoint : TPoint;

begin
  if (aEditor=Nil) or (aText='') then
    exit;
  lPoint:=aEditor.ScreenToPixelPosition(aEditor.CursorScreenXY);
  if aEditor.EditorControl is TSynEdit then
    Inc(lPoint.Y,TSynEdit(aEditor.EditorControl).LineHeight);
  lPoint:=aEditor.EditorControl.ClientToScreen(lPoint);
  FHint.HideHint;
  FHint.ShowHint(lPoint,aText,False);
end;


procedure TLSPIDEController.DoHoverReply(Sender: TLSPCall; const aHover: TLSPHover; aFound: Boolean; const aError: TRPCError);

var
  lEditor : TSourceEditorInterface;
  lText : String;

begin
  if aError.IsError then
    begin
    ReportError(aError);
    exit;
    end;
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if (lEditor=Nil) or (CompareFilenames(lEditor.FileName,LSPURIToFileName(Sender.URI))<>0) then
    exit;
  if aFound then
    begin
    lText:=aHover.Contents.Value;
    if aHover.Contents.Kind=mkMarkdown then
      lText:=MarkdownToPlain(lText);
    end
  else
    lText:='';
  if (lText='') and (lEditor.EditorControl is TSynEdit) then
    begin
    lText:=GetDiagnosticMarkup(TSynEdit(lEditor.EditorControl)).MessageAt(lEditor.CursorTextXY.Y,lEditor.CursorTextXY.X);
    if lText='' then
      lText:=SLSPNoResult;
    end;
  ShowHintAtCaret(lEditor,lText);
end;


procedure TLSPIDEController.ShowHover;

var
  lEditor : TSourceEditorInterface;
  lInfo : TLSPDocInfo;

begin
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if not EditorDoc(lEditor,lInfo) then
    begin
    ReportNoServer(lEditor);
    exit;
    end;
  lInfo.Server.Client.Hover(lInfo.URI,CaretPosition(lEditor,lInfo),@DoHoverReply);
end;


procedure TLSPIDEController.DoSignatureReply(Sender: TLSPCall; const aHelp: TLSPSignatureHelp; const aError: TRPCError);

var
  lEditor : TSourceEditorInterface;
  lText : String;
  lSig : TLSPSignatureInformation;
  lActive,I : Integer;

begin
  if aError.IsError then
    begin
    ReportError(aError);
    exit;
    end;
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if (lEditor=Nil) or (Length(aHelp.Signatures)=0) then
    exit;
  lText:='';
  For I:=0 to Length(aHelp.Signatures)-1 do
    begin
    lSig:=aHelp.Signatures[I];
    if lText<>'' then
      lText:=lText+LineEnding;
    if I=aHelp.ActiveSignature then
      lText:=lText+'> '
    else
      lText:=lText+'  ';
    lText:=lText+lSig.Caption;
    if I=aHelp.ActiveSignature then
      begin
      lActive:=lSig.ActiveParameter;
      if lActive<0 then
        lActive:=aHelp.ActiveParameter;
      if (lActive>=0) and (lActive<Length(lSig.Parameters)) then
        lText:=lText+'   ['+lSig.Parameters[lActive].Caption+']';
      end;
    end;
  ShowHintAtCaret(lEditor,lText);
end;


procedure TLSPIDEController.ShowSignature;

var
  lEditor : TSourceEditorInterface;
  lInfo : TLSPDocInfo;

begin
  lEditor:=SourceEditorManagerIntf.ActiveEditor;
  if not EditorDoc(lEditor,lInfo) then
    begin
    ReportNoServer(lEditor);
    exit;
    end;
  lInfo.Server.Client.SignatureHelp(lInfo.URI,CaretPosition(lEditor,lInfo),@DoSignatureReply);
end;


procedure TLSPIDEController.DoCompletionReply(Sender: TLSPCall; const aList: TLSPCompletionList; const aError: TRPCError);

begin
  if aError.IsSuccess then
    FCompletionList:=aList
  else
    FCompletionList:=Default(TLSPCompletionList);
  FCompletionDone:=True;
end;


function TLSPIDEController.GetCompletionItems(aEditor: TSourceEditorInterface; aTimeout: Integer; out aList: TLSPCompletionList;
  out aServer: TLSPServerInstance): Boolean;

var
  lInfo : TLSPDocInfo;
  lCall : TLSPCompletionCall;
  lDeadline : QWord;

begin
  Result:=False;
  aList:=Default(TLSPCompletionList);
  aServer:=Nil;
  if FInCompletion or not EditorDoc(aEditor,lInfo) then
    exit;
  if not lInfo.Server.Client.InitializeResult.Capabilities.Completion then
    exit;
  aServer:=lInfo.Server;
  FInCompletion:=True;
  try
    FCompletionDone:=False;
    FCompletionList:=Default(TLSPCompletionList);
    lCall:=lInfo.Server.Client.Completion(lInfo.URI,CaretPosition(aEditor,lInfo),@DoCompletionReply);
    if lCall=Nil then
      exit;
    lDeadline:=GetTickCount64+QWord(aTimeout);
    While not FCompletionDone and (GetTickCount64<lDeadline) and lInfo.Server.Transport.Running do
      begin
      lInfo.Server.Client.CheckMessages;
      if not FCompletionDone then
        Sleep(5);
      end;
    if not FCompletionDone then
      begin
      lInfo.Server.Client.CancelCall(lCall);
      exit;
      end;
    aList:=FCompletionList;
    Result:=True;
  finally
    FInCompletion:=False;
  end;
end;


end.
