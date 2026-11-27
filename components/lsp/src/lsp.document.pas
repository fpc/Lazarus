{
  Language Server Protocol text document synchronization: didOpen, didChange, didSave, didClose.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.document;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, fpjson, rpc.clienttool, lsp.types;

Type
  TLSPDocument = class;
  TLSPDocumentList = class;

  TLSPGetTextEvent = procedure(Sender : TLSPDocument; out aText : String) of object;

  { TLSPDocument }

  // One text document known to the server. Changes are collected and sent by Flush.
  TLSPDocument = class
  private
    FList : TLSPDocumentList;
    FURI : String;
    FLanguageID : String;
    FVersion : Integer;
    FIsOpen : Boolean;
    FWantOpen : Boolean;
    FText : String;
    FChanges : TJSONArray;
    FFullChange : Boolean;
    FOnGetText : TLSPGetTextEvent;
    FData : TObject;
    function GetHasPendingChanges: Boolean;
    function CurrentText : String;
    procedure SendOpen;
    function DocumentID : TJSONObject;
  public
    // Create a document belonging to aList
    constructor Create(aList : TLSPDocumentList; const aURI, aLanguageID : String);
    destructor Destroy; override;
    // Announce the document with its text; sent at once if the server is ready, else when it becomes ready
    procedure Open(const aText : String);
    // Record an incremental change; aRange uses the negotiated position encoding
    procedure Change(const aRange : TLSPRange; const aText : String);
    // Record a replacement of the complete text
    procedure SetText(const aText : String);
    // Send collected changes as one didChange notification
    procedure Flush;
    // Flush and send didSave
    procedure Save;
    // Send didClose
    procedure Close;
    // Document URI
    property URI : String Read FURI;
    // Language identifier sent with didOpen
    property LanguageID : String Read FLanguageID;
    // Version of the last sent state
    property Version : Integer Read FVersion;
    // True after didOpen was sent and before didClose
    property IsOpen : Boolean Read FIsOpen;
    // True if changes wait for Flush
    property HasPendingChanges : Boolean Read GetHasPendingChanges;
    // Returns the current text; used for didOpen, full synchronization and didSave
    property OnGetText : TLSPGetTextEvent Read FOnGetText Write FOnGetText;
    // Free for use by the owner, not freed by the document
    property Data : TObject Read FData Write FData;
  end;

  { TLSPDocumentList }

  // Documents of one client. Owns its documents.
  TLSPDocumentList = class(TFPObjectList)
  private
    FClient : TRPCClientTool;
    FActive : Boolean;
    FSyncKind : TLSPTextDocumentSyncKind;
    FOpenClose : Boolean;
    FSaveNotify : Boolean;
    FSaveIncludeText : Boolean;
    function GetDocument(aIndex : Integer): TLSPDocument;
  protected
    procedure Notify(const aMethod : String; aParams : TJSONObject);
  public
    // Create a list sending notifications through aClient
    constructor Create(aClient : TRPCClientTool);
    // Return the document with the given URI, Nil if not present
    function Find(const aURI : String) : TLSPDocument;
    // Return the existing document with the given URI or add a new one
    function Add(const aURI, aLanguageID : String) : TLSPDocument; overload;
    // Close and free the document with the given URI
    procedure Remove(const aURI : String); overload;
    // Server is ready: apply its settings and send pending didOpen notifications
    procedure Activate(aSyncKind : TLSPTextDocumentSyncKind; aOpenClose, aSave, aSaveIncludeText : Boolean);
    // Server stopped: mark all documents as not open
    procedure Deactivate;
    // Flush the document with the given URI
    procedure Flush(const aURI : String);
    // Flush all documents
    procedure FlushAll;
    // Documents in the list
    property Documents[aIndex : Integer] : TLSPDocument Read GetDocument; default;
    // True while the server is ready
    property Active : Boolean Read FActive;
    // Synchronization kind announced by the server
    property SyncKind : TLSPTextDocumentSyncKind Read FSyncKind;
  end;

  TLSPShadowResult = (srChanged, srNoChange, srFailed);

  { TLSPTextShadow }

  // Copy of the text as the server knows it; converts line edits to LSP ranges
  TLSPTextShadow = class
  private
    FLines : TStringList;
    FValid : Boolean;
    FUTF8 : Boolean;
    function Col(const aLine : String; aByteOffset : Integer) : Integer;
  public
    constructor Create;
    destructor Destroy; override;
    // Replace the text; every line is followed by a line ending
    procedure SetText(const aText : String);
    // Mark the copy as unknown until the next SetText
    procedure Invalidate;
    // True if the copy has the same lines as aLines; with aIgnoreTrailingSpace, spaces and tabs at line ends are not compared
    function SameAs(aLines : TStrings; aIgnoreTrailingSpace : Boolean = False) : Boolean;
    {
      Apply one edit in the SynEdit edit-handler format; aLinePos and aBytePos are 1-based.
      aCount>0 inserts aText, aCount<0 deletes -aCount bytes, aLineBrkCnt>0 inserts and
      aLineBrkCnt<0 removes line breaks. Returns the range in the text before the edit and its new text.
    }
    function ApplyEdit(aLinePos, aBytePos, aCount, aLineBrkCnt : Integer; const aText : String;
      out aRange : TLSPRange; out aNewText : String) : TLSPShadowResult;
    // Lines of the copy
    property Lines : TStringList Read FLines;
    // False until SetText and after a failed edit
    property Valid : Boolean Read FValid;
    // True if ranges use UTF-8 byte offsets, else UTF-16 code units
    property UTF8 : Boolean Read FUTF8 Write FUTF8;
  end;


implementation

uses
  StrUtils;

{ TLSPDocument }

constructor TLSPDocument.Create(aList: TLSPDocumentList; const aURI, aLanguageID: String);

begin
  FList:=aList;
  FURI:=aURI;
  FLanguageID:=aLanguageID;
  FChanges:=TJSONArray.Create;
end;


destructor TLSPDocument.Destroy;

begin
  FreeAndNil(FChanges);
  inherited Destroy;
end;


function TLSPDocument.GetHasPendingChanges: Boolean;

begin
  Result:=FFullChange or (FChanges.Count>0);
end;


function TLSPDocument.CurrentText: String;

begin
  if Assigned(FOnGetText) then
    FOnGetText(Self,Result)
  else
    Result:=FText;
end;


function TLSPDocument.DocumentID: TJSONObject;

begin
  Result:=TJSONObject.Create(['uri',FURI,'version',FVersion]);
end;


procedure TLSPDocument.SendOpen;

var
  lParams : TJSONObject;

begin
  FChanges.Clear;
  FFullChange:=False;
  Inc(FVersion);
  if FList.FOpenClose then
    begin
    lParams:=TJSONObject.Create([
      'textDocument',TJSONObject.Create([
        'uri',FURI,
        'languageId',FLanguageID,
        'version',FVersion,
        'text',CurrentText
      ])
    ]);
    FList.Notify('textDocument/didOpen',lParams);
    end;
  FIsOpen:=True;
end;


procedure TLSPDocument.Open(const aText: String);

begin
  FText:=aText;
  FWantOpen:=True;
  if FList.Active and not FIsOpen then
    SendOpen;
end;


procedure TLSPDocument.Change(const aRange: TLSPRange; const aText: String);

begin
  if FFullChange then
    exit;
  if FList.SyncKind=tdsIncremental then
    FChanges.Add(TJSONObject.Create(['range',aRange.ToJSON,'text',aText]))
  else
    FFullChange:=True;
end;


procedure TLSPDocument.SetText(const aText: String);

begin
  FText:=aText;
  FChanges.Clear;
  FFullChange:=True;
end;


procedure TLSPDocument.Flush;

var
  lChanges : TJSONArray;

begin
  if not (FIsOpen and HasPendingChanges) then
    exit;
  if FList.SyncKind=tdsNone then
    begin
    FChanges.Clear;
    FFullChange:=False;
    exit;
    end;
  Inc(FVersion);
  if FFullChange then
    begin
    lChanges:=TJSONArray.Create([TJSONObject.Create(['text',CurrentText])]);
    FChanges.Clear;
    end
  else
    begin
    lChanges:=FChanges;
    FChanges:=TJSONArray.Create;
    end;
  FFullChange:=False;
  FList.Notify('textDocument/didChange',TJSONObject.Create(['textDocument',DocumentID,'contentChanges',lChanges]));
end;


procedure TLSPDocument.Save;

var
  lParams : TJSONObject;

begin
  if not FIsOpen then
    exit;
  Flush;
  if not FList.FSaveNotify then
    exit;
  lParams:=TJSONObject.Create(['textDocument',TJSONObject.Create(['uri',FURI])]);
  if FList.FSaveIncludeText then
    lParams.Add('text',CurrentText);
  FList.Notify('textDocument/didSave',lParams);
end;


procedure TLSPDocument.Close;

begin
  FWantOpen:=False;
  if not FIsOpen then
    exit;
  FIsOpen:=False;
  FChanges.Clear;
  FFullChange:=False;
  if FList.FOpenClose then
    FList.Notify('textDocument/didClose',TJSONObject.Create(['textDocument',TJSONObject.Create(['uri',FURI])]));
end;


{ TLSPDocumentList }

constructor TLSPDocumentList.Create(aClient: TRPCClientTool);

begin
  inherited Create(True);
  FClient:=aClient;
  FOpenClose:=True;
end;


function TLSPDocumentList.GetDocument(aIndex: Integer): TLSPDocument;

begin
  Result:=TLSPDocument(Items[aIndex]);
end;


procedure TLSPDocumentList.Notify(const aMethod: String; aParams: TJSONObject);

begin
  try
    FClient.SendNotification(aMethod,aParams);
  finally
    aParams.Free;
  end;
end;


function TLSPDocumentList.Find(const aURI: String): TLSPDocument;

var
  I : Integer;

begin
  For I:=0 to Count-1 do
    begin
    Result:=Documents[I];
    if Result.URI=aURI then
      exit;
    end;
  Result:=Nil;
end;


function TLSPDocumentList.Add(const aURI, aLanguageID: String): TLSPDocument;

begin
  Result:=Find(aURI);
  if Result=Nil then
    begin
    Result:=TLSPDocument.Create(Self,aURI,aLanguageID);
    inherited Add(Result);
    end;
end;


procedure TLSPDocumentList.Remove(const aURI: String);

var
  lDoc : TLSPDocument;

begin
  lDoc:=Find(aURI);
  if lDoc=Nil then
    exit;
  try
    if FActive then
      lDoc.Close;
  finally
    inherited Remove(lDoc);
  end;
end;


procedure TLSPDocumentList.Activate(aSyncKind: TLSPTextDocumentSyncKind; aOpenClose, aSave, aSaveIncludeText: Boolean);

var
  I : Integer;

begin
  FSyncKind:=aSyncKind;
  FOpenClose:=aOpenClose;
  FSaveNotify:=aSave;
  FSaveIncludeText:=aSaveIncludeText;
  FActive:=True;
  For I:=0 to Count-1 do
    if Documents[I].FWantOpen and not Documents[I].IsOpen then
      Documents[I].SendOpen;
end;


procedure TLSPDocumentList.Deactivate;

var
  I : Integer;

begin
  FActive:=False;
  For I:=0 to Count-1 do
    begin
    Documents[I].FIsOpen:=False;
    Documents[I].FChanges.Clear;
    Documents[I].FFullChange:=False;
    end;
end;


procedure TLSPDocumentList.Flush(const aURI: String);

var
  lDoc : TLSPDocument;

begin
  lDoc:=Find(aURI);
  if Assigned(lDoc) then
    lDoc.Flush;
end;


procedure TLSPDocumentList.FlushAll;

var
  I : Integer;

begin
  For I:=0 to Count-1 do
    Documents[I].Flush;
end;


{ TLSPTextShadow }

constructor TLSPTextShadow.Create;

begin
  FLines:=TStringList.Create;
  FUTF8:=True;
end;


destructor TLSPTextShadow.Destroy;

begin
  FreeAndNil(FLines);
  inherited Destroy;
end;


procedure TLSPTextShadow.SetText(const aText: String);

begin
  FLines.Text:=aText;
  FValid:=True;
end;


procedure TLSPTextShadow.Invalidate;

begin
  FValid:=False;
  FLines.Clear;
end;


function TLSPTextShadow.SameAs(aLines: TStrings; aIgnoreTrailingSpace: Boolean): Boolean;

var
  I : Integer;

begin
  Result:=FValid and Assigned(aLines) and (aLines.Count=FLines.Count);
  if not Result then
    exit;
  For I:=0 to FLines.Count-1 do
    if aIgnoreTrailingSpace then
      begin
      if TrimRightSet(aLines[I],[' ',#9])<>TrimRightSet(FLines[I],[' ',#9]) then
        exit(False);
      end
    else if aLines[I]<>FLines[I] then
      exit(False);
end;


function TLSPTextShadow.Col(const aLine: String; aByteOffset: Integer): Integer;

begin
  if FUTF8 then
    Result:=aByteOffset
  else
    Result:=LSPUTF8ToUTF16Offset(aLine,aByteOffset);
end;


function TLSPTextShadow.ApplyEdit(aLinePos, aBytePos, aCount, aLineBrkCnt: Integer; const aText: String;
  out aRange: TLSPRange; out aNewText: String): TLSPShadowResult;

var
  lIdx,lOffset,lLen,I : Integer;
  lLine : String;

  // Mark the copy invalid and report failure
  function Fail : TLSPShadowResult;

  begin
    Invalidate;
    Result:=srFailed;
  end;

begin
  aRange:=Default(TLSPRange);
  aNewText:='';
  if not FValid then
    exit(srFailed);
  lIdx:=aLinePos-1;
  lOffset:=aBytePos-1;
  if (lIdx<0) or (lOffset<0) or (lIdx>FLines.Count) then
    exit(Fail);
  Result:=srChanged;
  if (aLineBrkCnt=0) and (aCount=0) then
    exit(srNoChange);
  if aLineBrkCnt=0 then
    begin
    if lIdx=FLines.Count then
      exit(Fail);
    lLine:=FLines[lIdx];
    lLen:=Length(lLine);
    if aCount>0 then
      begin
      if lOffset>lLen then
        exit(Fail);
      aRange.StartPos:=TLSPPosition.Create(lIdx,Col(lLine,lOffset));
      aRange.EndPos:=aRange.StartPos;
      aNewText:=aText;
      FLines[lIdx]:=Copy(lLine,1,lOffset)+aText+Copy(lLine,lOffset+1,lLen);
      end
    else
      begin
      if lOffset>=lLen then
        exit(srNoChange);
      aCount:=-aCount;
      if lOffset+aCount>lLen then
        aCount:=lLen-lOffset;
      aRange.StartPos:=TLSPPosition.Create(lIdx,Col(lLine,lOffset));
      aRange.EndPos:=TLSPPosition.Create(lIdx,Col(lLine,lOffset+aCount));
      FLines[lIdx]:=Copy(lLine,1,lOffset)+Copy(lLine,lOffset+aCount+1,lLen);
      end;
    end
  else if aCount<>0 then
    exit(Fail)
  else if aLineBrkCnt>0 then
    begin
    if lOffset=0 then
      begin
      aRange.StartPos:=TLSPPosition.Create(lIdx,0);
      aRange.EndPos:=aRange.StartPos;
      aNewText:=StringOfChar(#10,aLineBrkCnt);
      For I:=1 to aLineBrkCnt do
        FLines.Insert(lIdx,'');
      end
    else
      begin
      if (aLineBrkCnt<>1) or (lIdx=FLines.Count) then
        exit(Fail);
      lLine:=FLines[lIdx];
      if lOffset>Length(lLine) then
        lOffset:=Length(lLine);
      aRange.StartPos:=TLSPPosition.Create(lIdx,Col(lLine,lOffset));
      aRange.EndPos:=aRange.StartPos;
      aNewText:=#10;
      FLines[lIdx]:=Copy(lLine,1,lOffset);
      FLines.Insert(lIdx+1,Copy(lLine,lOffset+1,Length(lLine)));
      end;
    end
  else
    begin
    aLineBrkCnt:=-aLineBrkCnt;
    if lOffset=0 then
      begin
      if lIdx+aLineBrkCnt>FLines.Count then
        exit(Fail);
      aRange.StartPos:=TLSPPosition.Create(lIdx,0);
      aRange.EndPos:=TLSPPosition.Create(lIdx+aLineBrkCnt,0);
      For I:=1 to aLineBrkCnt do
        FLines.Delete(lIdx);
      end
    else
      begin
      if (aLineBrkCnt<>1) or (lIdx+1>=FLines.Count) then
        exit(Fail);
      lLine:=FLines[lIdx];
      if Length(lLine)<>lOffset then
        exit(Fail);
      aRange.StartPos:=TLSPPosition.Create(lIdx,Col(lLine,lOffset));
      aRange.EndPos:=TLSPPosition.Create(lIdx+1,0);
      FLines[lIdx]:=lLine+FLines[lIdx+1];
      FLines.Delete(lIdx+1);
      end;
    end;
end;


end.
