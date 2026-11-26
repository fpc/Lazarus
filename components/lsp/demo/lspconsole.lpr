{
  Command-line LSP client: opens one file in a language server and runs one request.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
program lspconsole;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, SysUtils, CustApp, fpjson, rpc.types, lsp.types, lsp.transport, lsp.client.calls, lsp.document, lsp.client;

Type

  { TLSPConsoleApp }

  TLSPConsoleApp = class(TCustomApplication)
  private
    FTransport : TLSPProcessTransport;
    FClient : TLSPClient;
    FFileName : String;
    FURI : String;
    FLines : TStringList;
    FDone : Boolean;
    FVerbose : Boolean;
    FAction : String;
    procedure DoStderr(Sender : TObject; const aOutput : UTF8String);
    procedure DoServerLog(Sender : TObject; aType : TLSPMessageType; const aMessage : String);
    procedure DoDiagnostics(Sender : TObject; const aURI : String; aVersion : Integer; const aDiagnostics : TLSPDiagnosticArray);
    procedure DoHover(Sender : TLSPCall; const aHover : TLSPHover; aFound : Boolean; const aError : TRPCError);
    procedure DoLocations(Sender : TLSPCall; const aLocations : TLSPLocationArray; const aError : TRPCError);
    procedure DoCompletion(Sender : TLSPCall; const aList : TLSPCompletionList; const aError : TRPCError);
    procedure DoSymbols(Sender : TLSPCall; aSymbols : TLSPDocumentSymbolList; const aError : TRPCError);
    procedure DoEdits(Sender : TLSPCall; const aEdits : TLSPTextEditArray; const aError : TRPCError);
    procedure DoSignature(Sender : TLSPCall; const aHelp : TLSPSignatureHelp; const aError : TRPCError);
    procedure PrintSymbols(aList : TLSPDocumentSymbolList; const aIndent : String);
    function ReportError(const aError : TRPCError) : Boolean;
    function Wait(aSeconds : Integer) : Boolean;
    function ToLSPPosition(const aSpec : String) : TLSPPosition;
    function PosToText(const aPos : TLSPPosition) : String;
    function LanguageFor(const aFileName : String) : String;
    procedure Usage;
  protected
    procedure DoRun; override;
  public
    constructor Create(aOwner : TComponent); override;
    destructor Destroy; override;
  end;


{ TLSPConsoleApp }

constructor TLSPConsoleApp.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  StopOnException:=True;
  FLines:=TStringList.Create;
end;


destructor TLSPConsoleApp.Destroy;

begin
  FreeAndNil(FClient);
  FreeAndNil(FTransport);
  FreeAndNil(FLines);
  inherited Destroy;
end;


procedure TLSPConsoleApp.Usage;

begin
  WriteLn('Usage: lspconsole -f FILE [-a ACTION] [-p LINE:COL] [-l LANGUAGE] [-r ROOT] [-t SECONDS] [-v] -- SERVER [ARGS...]');
  WriteLn('  ACTION: diagnostics (default), hover, definition, declaration, references, completion, signature, symbols, format');
  WriteLn('  LINE:COL is 1-based; COL counts characters.');
  WriteLn('Example: lspconsole -f main.c -a hover -p 10:5 -- clangd');
end;


procedure TLSPConsoleApp.DoStderr(Sender: TObject; const aOutput: UTF8String);

begin
  if FVerbose then
    WriteLn(StdErr,'[server] ',aOutput);
end;


procedure TLSPConsoleApp.DoServerLog(Sender: TObject; aType: TLSPMessageType; const aMessage: String);

begin
  if FVerbose then
    WriteLn(StdErr,'[log ',Ord(aType),'] ',aMessage);
end;


function TLSPConsoleApp.PosToText(const aPos: TLSPPosition): String;

var
  lCol : Integer;
  lLine : String;

begin
  lCol:=aPos.Character;
  if aPos.Line<FLines.Count then
    begin
    lLine:=FLines[aPos.Line];
    if FClient.PositionEncoding='utf-16' then
      lCol:=LSPUTF16ToUTF8Offset(lLine,aPos.Character);
    lCol:=Length(UTF8Decode(Copy(lLine,1,lCol)));
    end;
  Result:=Format('%d:%d',[aPos.Line+1,lCol+1]);
end;


procedure TLSPConsoleApp.DoDiagnostics(Sender: TObject; const aURI: String; aVersion: Integer; const aDiagnostics: TLSPDiagnosticArray);

const
  SeverityNames : array[TLSPDiagnosticSeverity] of string = ('note','error','warning','info','hint');

var
  lDiag : TLSPDiagnostic;

begin
  if aURI<>FURI then
    exit;
  WriteLn(Length(aDiagnostics),' diagnostic(s):');
  for lDiag in aDiagnostics do
    WriteLn(Format('  %s:%s: %s: %s',[ExtractFileName(FFileName),PosToText(lDiag.Range.StartPos),SeverityNames[lDiag.Severity],lDiag.Message]));
  if FAction='diagnostics' then
    FDone:=True;
end;


function TLSPConsoleApp.ReportError(const aError: TRPCError): Boolean;

begin
  Result:=aError.IsError;
  if Result then
    WriteLn('Error ',aError.Code,': ',aError.Message);
  FDone:=True;
end;


procedure TLSPConsoleApp.DoHover(Sender: TLSPCall; const aHover: TLSPHover; aFound: Boolean; const aError: TRPCError);

begin
  if ReportError(aError) then
    exit;
  if aFound then
    WriteLn(aHover.Contents.Value)
  else
    WriteLn('No hover information.');
end;


procedure TLSPConsoleApp.DoLocations(Sender: TLSPCall; const aLocations: TLSPLocationArray; const aError: TRPCError);

var
  lLoc : TLSPLocation;
  lFile : String;

begin
  if ReportError(aError) then
    exit;
  WriteLn(Length(aLocations),' location(s):');
  for lLoc in aLocations do
    begin
    lFile:=LSPURIToFileName(lLoc.URI);
    if lFile='' then
      lFile:=lLoc.URI;
    if lLoc.URI=FURI then
      WriteLn(Format('  %s:%s',[lFile,PosToText(lLoc.Range.StartPos)]))
    else
      WriteLn(Format('  %s:%d:%d',[lFile,lLoc.Range.StartPos.Line+1,lLoc.Range.StartPos.Character+1]));
    end;
end;


procedure TLSPConsoleApp.DoCompletion(Sender: TLSPCall; const aList: TLSPCompletionList; const aError: TRPCError);

var
  I : Integer;

begin
  if ReportError(aError) then
    exit;
  WriteLn(Length(aList.Items),' item(s)',BoolToStr(aList.IsIncomplete,' (incomplete)',''),':');
  For I:=0 to Length(aList.Items)-1 do
    begin
    if I=50 then
      begin
      WriteLn('  ...');
      break;
      end;
    WriteLn(Format('  %-30s %s',[aList.Items[I].Caption,aList.Items[I].Detail]));
    end;
end;


procedure TLSPConsoleApp.PrintSymbols(aList: TLSPDocumentSymbolList; const aIndent: String);

var
  I : Integer;

begin
  For I:=0 to aList.Count-1 do
    begin
    WriteLn(Format('%s%s (kind %d) line %d',[aIndent,aList[I].Name,aList[I].Kind,aList[I].SelectionRange.StartPos.Line+1]));
    PrintSymbols(aList[I].Children,aIndent+'  ');
    end;
end;


procedure TLSPConsoleApp.DoSymbols(Sender: TLSPCall; aSymbols: TLSPDocumentSymbolList; const aError: TRPCError);

begin
  if ReportError(aError) then
    exit;
  PrintSymbols(aSymbols,'  ');
end;


procedure TLSPConsoleApp.DoEdits(Sender: TLSPCall; const aEdits: TLSPTextEditArray; const aError: TRPCError);

var
  lEdit : TLSPTextEdit;

begin
  if ReportError(aError) then
    exit;
  WriteLn(Length(aEdits),' edit(s):');
  for lEdit in aEdits do
    WriteLn(Format('  %s-%s -> %s',[PosToText(lEdit.Range.StartPos),PosToText(lEdit.Range.EndPos),StringReplace(lEdit.NewText,LineEnding,'\n',[rfReplaceAll])]));
end;


procedure TLSPConsoleApp.DoSignature(Sender: TLSPCall; const aHelp: TLSPSignatureHelp; const aError: TRPCError);

var
  lSig : TLSPSignatureInformation;

begin
  if ReportError(aError) then
    exit;
  WriteLn(Length(aHelp.Signatures),' signature(s), active parameter ',aHelp.ActiveParameter,':');
  for lSig in aHelp.Signatures do
    WriteLn('  ',lSig.Caption);
end;


function TLSPConsoleApp.Wait(aSeconds: Integer): Boolean;

var
  lDeadline : QWord;

begin
  lDeadline:=GetTickCount64+QWord(aSeconds)*1000;
  While not FDone and (GetTickCount64<lDeadline) do
    begin
    FClient.CheckMessages;
    While FTransport.CheckDiagnostic do ;
    if FTransport.EndOfOutput and not FTransport.Running then
      begin
      WriteLn('Server exited with code ',FTransport.ExitCode);
      break;
      end;
    Sleep(10);
    end;
  Result:=FDone;
end;


function TLSPConsoleApp.ToLSPPosition(const aSpec: String): TLSPPosition;

var
  P,lLine,lCol : Integer;
  lText : String;

begin
  P:=Pos(':',aSpec);
  lLine:=StrToIntDef(Copy(aSpec,1,P-1),1)-1;
  lCol:=StrToIntDef(Copy(aSpec,P+1,Length(aSpec)-P),1)-1;
  if (lLine>=0) and (lLine<FLines.Count) then
    lText:=FLines[lLine]
  else
    lText:='';
  lCol:=Length(UTF8Encode(Copy(UTF8Decode(lText),1,lCol)));
  if FClient.PositionEncoding='utf-16' then
    lCol:=LSPUTF8ToUTF16Offset(lText,lCol);
  Result:=TLSPPosition.Create(lLine,lCol);
end;


function TLSPConsoleApp.LanguageFor(const aFileName: String): String;

var
  lExt : String;

begin
  lExt:=LowerCase(ExtractFileExt(aFileName));
  case lExt of
    '.c','.h' : Result:='c';
    '.cc','.cpp','.cxx','.hpp','.hh' : Result:='cpp';
    '.py' : Result:='python';
    '.js' : Result:='javascript';
    '.ts' : Result:='typescript';
    '.pas','.pp','.lpr','.inc' : Result:='pascal';
    '.rs' : Result:='rust';
    '.go' : Result:='go';
  else
    Result:=Copy(lExt,2,Length(lExt)-1);
  end;
end;


procedure TLSPConsoleApp.DoRun;

var
  lServerArgs : TStringList;
  lAction,lLang : String;
  I,lSep,lTimeout : Integer;
  lPos : TLSPPosition;
  lDoc : TLSPDocument;
  lCall : TLSPCall;
  lDeadline : QWord;

begin
  lSep:=-1;
  For I:=1 to ParamCount do
    if ParamStr(I)='--' then
      begin
      lSep:=I;
      break;
      end;
  if HasOption('h','help') or not HasOption('f','file') or (lSep<0) or (lSep=ParamCount) then
    begin
    Usage;
    Terminate;
    exit;
    end;
  FVerbose:=HasOption('v','verbose');
  FFileName:=ExpandFileName(GetOptionValue('f','file'));
  FURI:=LSPFileNameToURI(FFileName);
  FLines.LoadFromFile(FFileName);
  lAction:=GetOptionValue('a','action');
  if lAction='' then
    lAction:='diagnostics';
  FAction:=lAction;
  lLang:=GetOptionValue('l','language');
  if lLang='' then
    lLang:=LanguageFor(FFileName);
  lTimeout:=StrToIntDef(GetOptionValue('t','timeout'),20);
  lServerArgs:=TStringList.Create;
  try
    For I:=lSep+2 to ParamCount do
      lServerArgs.Add(ParamStr(I));
    FTransport:=TLSPProcessTransport.Create(Self);
    FTransport.Executable:=ParamStr(lSep+1);
    FTransport.Arguments:=lServerArgs;
    FTransport.StopTimeout:=2000;
    FTransport.OnDiagnostic:=@DoStderr;
  finally
    lServerArgs.Free;
  end;
  FClient:=TLSPClient.Create(Self);
  FClient.Transport:=FTransport;
  if HasOption('r','root') then
    FClient.RootPath:=GetOptionValue('r','root')
  else
    FClient.RootPath:=ExtractFilePath(FFileName);
  FClient.DefaultTimeout:=lTimeout*1000;
  FClient.OnLogMessage:=@DoServerLog;
  FClient.OnDiagnostics:=@DoDiagnostics;
  try
    FClient.Start;
  except
    on E : Exception do
      begin
      WriteLn('Cannot start server: ',E.Message);
      Terminate;
      exit;
      end;
  end;
  lDeadline:=GetTickCount64+QWord(lTimeout)*1000;
  While (FClient.State=lcsInitializing) and FTransport.Running and (GetTickCount64<lDeadline) do
    begin
    FClient.CheckMessages;
    While FTransport.CheckDiagnostic do ;
    Sleep(10);
    end;
  if FClient.State<>lcsReady then
    begin
    WriteLn('Server did not initialize.');
    Terminate;
    exit;
    end;
  WriteLn('Server: ',FClient.InitializeResult.ServerInfo.Name,' ',FClient.InitializeResult.ServerInfo.Version,
          ', position encoding ',FClient.PositionEncoding);
  lDoc:=FClient.Documents.Add(FURI,lLang);
  lDoc.Open(FLines.Text);
  lPos:=ToLSPPosition(GetOptionValue('p','position'));
  lCall:=Nil;
  case lAction of
    'diagnostics' : ;
    'hover' : lCall:=FClient.Hover(FURI,lPos,@DoHover);
    'definition' : lCall:=FClient.Definition(FURI,lPos,@DoLocations);
    'declaration' : lCall:=FClient.Locations(TLSPDeclarationCall,FURI,lPos,@DoLocations);
    'references' : lCall:=FClient.References(FURI,lPos,True,@DoLocations);
    'completion' : lCall:=FClient.Completion(FURI,lPos,@DoCompletion);
    'signature' : lCall:=FClient.SignatureHelp(FURI,lPos,@DoSignature);
    'symbols' : lCall:=FClient.DocumentSymbols(FURI,@DoSymbols);
    'format' : lCall:=FClient.Formatting(FURI,2,True,@DoEdits);
  else
    WriteLn('Unknown action: ',lAction);
    Usage;
  end;
  if (lAction='diagnostics') or Assigned(lCall) then
    begin
    FDone:=False;
    if not Wait(lTimeout) then
      WriteLn('No result within ',lTimeout,' seconds.');
    end;
  FClient.Stop;
  Terminate;
end;


var
  Application : TLSPConsoleApp;

begin
  Application:=TLSPConsoleApp.Create(Nil);
  Application.Title:='LSP console client';
  Application.Run;
  Application.Free;
end.
