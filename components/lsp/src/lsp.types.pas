{
  Language Server Protocol data types used by the client, with JSON conversion.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.types;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, Contnrs, fpjson;

Type
  TLSPTextDocumentSyncKind = (tdsNone, tdsFull, tdsIncremental);
  TLSPDiagnosticSeverity = (dsNone, dsError, dsWarning, dsInformation, dsHint);
  TLSPMarkupKind = (mkPlainText, mkMarkdown);
  TLSPInsertTextFormat = (itfPlainText, itfSnippet);

  { TLSPPosition }

  // Zero-based line and character offset; the character unit follows the negotiated position encoding.
  TLSPPosition = record
    Line : Integer;
    Character : Integer;
    // Read line and character from a Position object
    procedure FromJSON(aJSON : TJSONObject);
    // Return a new Position object
    function ToJSON : TJSONObject;
    // Return a position with the given line and character
    class function Create(aLine, aCharacter : Integer) : TLSPPosition; static;
  end;

  { TLSPRange }

  TLSPRange = record
    StartPos : TLSPPosition;
    EndPos : TLSPPosition;
    // Read start and end from a Range object
    procedure FromJSON(aJSON : TJSONObject);
    // Return a new Range object
    function ToJSON : TJSONObject;
    // Return a range with the given start and end
    class function Create(aStartLine, aStartChar, aEndLine, aEndChar : Integer) : TLSPRange; static;
  end;

  { TLSPLocation }

  TLSPLocation = record
    URI : String;
    Range : TLSPRange;
    // Read a Location or a LocationLink (target URI and selection range)
    procedure FromJSON(aJSON : TJSONObject);
  end;
  TLSPLocationArray = array of TLSPLocation;

  { TLSPTextEdit }

  TLSPTextEdit = record
    Range : TLSPRange;
    NewText : String;
    // Read a TextEdit, or the insert range of an InsertReplaceEdit
    procedure FromJSON(aJSON : TJSONObject);
  end;
  TLSPTextEditArray = array of TLSPTextEdit;

  { TLSPDocumentEdit }

  TLSPDocumentEdit = record
    URI : String;
    // Document version the edits apply to, -1 if not given
    Version : Integer;
    Edits : TLSPTextEditArray;
  end;
  TLSPDocumentEditArray = array of TLSPDocumentEdit;

  { TLSPWorkspaceEdit }

  TLSPWorkspaceEdit = record
    DocumentEdits : TLSPDocumentEditArray;
    // Number of create, rename or delete file operations that were skipped
    SkippedFileOperations : Integer;
    // Read the changes map and the text document edits of documentChanges
    procedure FromJSON(aJSON : TJSONObject);
  end;

  { TLSPDiagnostic }

  TLSPDiagnostic = record
    Range : TLSPRange;
    Severity : TLSPDiagnosticSeverity;
    Code : String;
    Source : String;
    Message : String;
    // Value of the data property as JSON text, empty if none
    Data : String;
    // Read a Diagnostic object
    procedure FromJSON(aJSON : TJSONObject);
    // Return a new Diagnostic object
    function ToJSON : TJSONObject;
  end;
  TLSPDiagnosticArray = array of TLSPDiagnostic;

  { TLSPMarkupContent }

  TLSPMarkupContent = record
    Kind : TLSPMarkupKind;
    Value : String;
    // Read MarkupContent, a MarkedString, an array of MarkedString or a plain string
    procedure FromJSON(aData : TJSONData);
  end;

  { TLSPHover }

  TLSPHover = record
    Contents : TLSPMarkupContent;
    HasRange : Boolean;
    Range : TLSPRange;
    // Read a Hover object
    procedure FromJSON(aJSON : TJSONObject);
  end;

  { TLSPCompletionItem }

  TLSPCompletionItem = record
    Caption : String;
    // CompletionItemKind value, 0 if not given
    Kind : Integer;
    Detail : String;
    Documentation : TLSPMarkupContent;
    SortText : String;
    FilterText : String;
    InsertText : String;
    InsertTextFormat : TLSPInsertTextFormat;
    HasTextEdit : Boolean;
    TextEdit : TLSPTextEdit;
    AdditionalTextEdits : TLSPTextEditArray;
    // Original item as JSON text, sent back for completionItem/resolve
    RawJSON : String;
    // Read a CompletionItem object
    procedure FromJSON(aJSON : TJSONObject);
    // Text to insert: the text edit text, else InsertText, else Caption
    function TextToInsert : String;
  end;
  TLSPCompletionItemArray = array of TLSPCompletionItem;

  { TLSPCompletionList }

  TLSPCompletionList = record
    IsIncomplete : Boolean;
    Items : TLSPCompletionItemArray;
    // Read a CompletionList, an array of CompletionItem or null
    procedure FromJSON(aData : TJSONData);
  end;

  { TLSPParameterInformation }

  TLSPParameterInformation = record
    Caption : String;
    Documentation : TLSPMarkupContent;
  end;
  TLSPParameterInformationArray = array of TLSPParameterInformation;

  { TLSPSignatureInformation }

  TLSPSignatureInformation = record
    Caption : String;
    Documentation : TLSPMarkupContent;
    Parameters : TLSPParameterInformationArray;
    // Active parameter of this signature, -1 if not given
    ActiveParameter : Integer;
    // Read a SignatureInformation object
    procedure FromJSON(aJSON : TJSONObject);
  end;
  TLSPSignatureInformationArray = array of TLSPSignatureInformation;

  { TLSPSignatureHelp }

  TLSPSignatureHelp = record
    Signatures : TLSPSignatureInformationArray;
    ActiveSignature : Integer;
    ActiveParameter : Integer;
    // Read a SignatureHelp object or null
    procedure FromJSON(aData : TJSONData);
  end;

  TLSPDocumentSymbolList = class;

  { TLSPDocumentSymbol }

  TLSPDocumentSymbol = class
  private
    FChildren : TLSPDocumentSymbolList;
  public
    Name : String;
    Detail : String;
    // SymbolKind value
    Kind : Integer;
    // Document of the symbol; empty for hierarchical document symbols
    URI : String;
    ContainerName : String;
    Range : TLSPRange;
    SelectionRange : TLSPRange;
    constructor Create;
    destructor Destroy; override;
    // Read a DocumentSymbol or a SymbolInformation object
    procedure FromJSON(aJSON : TJSONObject);
    // Nested symbols
    property Children : TLSPDocumentSymbolList Read FChildren;
  end;

  { TLSPDocumentSymbolList }

  TLSPDocumentSymbolList = class(TFPObjectList)
  private
    function GetSymbol(aIndex : Integer): TLSPDocumentSymbol;
  public
    // Add symbols from an array of DocumentSymbol or SymbolInformation; null adds nothing
    procedure AddFromJSON(aData : TJSONData);
    // Symbols in the list
    property Symbols[aIndex : Integer] : TLSPDocumentSymbol Read GetSymbol; default;
  end;

  { TLSPCommand }

  TLSPCommand = record
    Title : String;
    Command : String;
    // Arguments as JSON text, empty if none
    Arguments : String;
    // Read a Command object
    procedure FromJSON(aJSON : TJSONObject);
  end;

  { TLSPCodeAction }

  TLSPCodeAction = record
    Title : String;
    Kind : String;
    IsPreferred : Boolean;
    HasEdit : Boolean;
    Edit : TLSPWorkspaceEdit;
    HasCommand : Boolean;
    Command : TLSPCommand;
    // Read a CodeAction or a bare Command object
    procedure FromJSON(aJSON : TJSONObject);
  end;
  TLSPCodeActionArray = array of TLSPCodeAction;

  { TLSPServerCapabilities }

  TLSPServerCapabilities = record
    // utf-8, utf-16 or utf-32
    PositionEncoding : String;
    TextDocumentSync : TLSPTextDocumentSyncKind;
    OpenClose : Boolean;
    Save : Boolean;
    SaveIncludeText : Boolean;
    Completion : Boolean;
    CompletionResolve : Boolean;
    CompletionTriggerCharacters : TStringArray;
    Hover : Boolean;
    SignatureHelp : Boolean;
    SignatureTriggerCharacters : TStringArray;
    SignatureRetriggerCharacters : TStringArray;
    Declaration : Boolean;
    Definition : Boolean;
    TypeDefinition : Boolean;
    Implementation_ : Boolean;
    References : Boolean;
    DocumentSymbol : Boolean;
    CodeAction : Boolean;
    Formatting : Boolean;
    RangeFormatting : Boolean;
    Rename : Boolean;
    PrepareRename : Boolean;
    // Complete capabilities object as JSON text
    RawJSON : String;
    // Read a ServerCapabilities object
    procedure FromJSON(aJSON : TJSONObject);
  end;

  { TLSPServerInfo }

  TLSPServerInfo = record
    Name : String;
    Version : String;
  end;

  { TLSPInitializeResult }

  TLSPInitializeResult = record
    Capabilities : TLSPServerCapabilities;
    ServerInfo : TLSPServerInfo;
    // Read an InitializeResult object
    procedure FromJSON(aJSON : TJSONObject);
  end;

// Return the document URI for a local file name
function LSPFileNameToURI(const aFileName : String) : String;
// Return the local file name for a file URI; empty if the URI is not a file URI
function LSPURIToFileName(const aURI : String) : String;
// Convert a zero-based UTF-8 byte offset in aLine to a UTF-16 code unit offset
function LSPUTF8ToUTF16Offset(const aLine : String; aByteOffset : Integer) : Integer;
// Convert a zero-based UTF-16 code unit offset in aLine to a UTF-8 byte offset
function LSPUTF16ToUTF8Offset(const aLine : String; aUTF16Offset : Integer) : Integer;
// Read an array of TextEdit; null gives an empty array
function LSPTextEditsFromJSON(aData : TJSONData) : TLSPTextEditArray;
// Read a Location, an array of Location or LocationLink, or null
function LSPLocationsFromJSON(aData : TJSONData) : TLSPLocationArray;
// Read an array of Diagnostic
function LSPDiagnosticsFromJSON(aData : TJSONData) : TLSPDiagnosticArray;
// Read an array of CodeAction or Command; null gives an empty array
function LSPCodeActionsFromJSON(aData : TJSONData) : TLSPCodeActionArray;
// Return the JSON object member aName of aJSON, Nil if it is missing or not an object
function LSPGetObject(aJSON : TJSONObject; const aName : String) : TJSONObject;
// Return the JSON array member aName of aJSON, Nil if it is missing or not an array
function LSPGetArray(aJSON : TJSONObject; const aName : String) : TJSONArray;

implementation

uses
  URIParser, jsonparser;

function LSPGetObject(aJSON: TJSONObject; const aName: String): TJSONObject;

var
  lData : TJSONData;

begin
  Result:=Nil;
  if aJSON=Nil then
    exit;
  lData:=aJSON.Find(aName);
  if lData is TJSONObject then
    Result:=TJSONObject(lData);
end;


function LSPGetArray(aJSON: TJSONObject; const aName: String): TJSONArray;

var
  lData : TJSONData;

begin
  Result:=Nil;
  if aJSON=Nil then
    exit;
  lData:=aJSON.Find(aName);
  if lData is TJSONArray then
    Result:=TJSONArray(lData);
end;


// Return a string member, or the empty string if it is missing or not a string
function GetStr(aJSON: TJSONObject; const aName: String): String;

var
  lData : TJSONData;

begin
  Result:='';
  lData:=aJSON.Find(aName);
  if Assigned(lData) and (lData.JSONType in [jtString,jtNumber,jtBoolean]) then
    Result:=lData.AsString;
end;


// Return an integer member, or aDefault if it is missing or not a number
function GetInt(aJSON: TJSONObject; const aName: String; aDefault: Integer): Integer;

var
  lData : TJSONData;

begin
  Result:=aDefault;
  lData:=aJSON.Find(aName);
  if Assigned(lData) and (lData.JSONType=jtNumber) then
    Result:=lData.AsInteger;
end;


// True if a provider member is true or an options object
function GetProvider(aJSON: TJSONObject; const aName: String): Boolean;

var
  lData : TJSONData;

begin
  lData:=aJSON.Find(aName);
  if lData=Nil then
    Result:=False
  else if lData.JSONType=jtBoolean then
    Result:=lData.AsBoolean
  else
    Result:=lData.JSONType=jtObject;
end;


// Return the string elements of an array member
function GetStringArray(aJSON: TJSONObject; const aName: String): TStringArray;

var
  lArray : TJSONArray;
  I : Integer;

begin
  Result:=[];
  lArray:=LSPGetArray(aJSON,aName);
  if lArray=Nil then
    exit;
  SetLength(Result,lArray.Count);
  For I:=0 to lArray.Count-1 do
    Result[I]:=lArray[I].AsString;
end;


function LSPFileNameToURI(const aFileName: String): String;

begin
  Result:=FilenameToURI(ExpandFileName(aFileName));
end;


function LSPURIToFileName(const aURI: String): String;

begin
  if not URIToFilename(aURI,Result) then
    Result:='';
end;


function LSPUTF8ToUTF16Offset(const aLine: String; aByteOffset: Integer): Integer;

var
  I,lLen : Integer;
  B : Byte;

begin
  Result:=0;
  I:=1;
  lLen:=Length(aLine);
  if aByteOffset>lLen then
    begin
    Result:=aByteOffset-lLen;
    aByteOffset:=lLen;
    end;
  While I<=aByteOffset do
    begin
    B:=Ord(aLine[I]);
    if B<$80 then
      begin
      Inc(Result);
      Inc(I);
      end
    else if B<$E0 then
      begin
      Inc(Result);
      Inc(I,2);
      end
    else if B<$F0 then
      begin
      Inc(Result);
      Inc(I,3);
      end
    else
      begin
      Inc(Result,2);
      Inc(I,4);
      end;
    end;
end;


function LSPUTF16ToUTF8Offset(const aLine: String; aUTF16Offset: Integer): Integer;

var
  I,lLen,lUnits : Integer;
  B : Byte;

begin
  I:=1;
  lUnits:=0;
  lLen:=Length(aLine);
  While (I<=lLen) and (lUnits<aUTF16Offset) do
    begin
    B:=Ord(aLine[I]);
    if B<$80 then
      begin
      Inc(lUnits);
      Inc(I);
      end
    else if B<$E0 then
      begin
      Inc(lUnits);
      Inc(I,2);
      end
    else if B<$F0 then
      begin
      Inc(lUnits);
      Inc(I,3);
      end
    else
      begin
      Inc(lUnits,2);
      Inc(I,4);
      end;
    end;
  if I>lLen+1 then
    I:=lLen+1;
  Result:=I-1;
  if lUnits<aUTF16Offset then
    Inc(Result,aUTF16Offset-lUnits);
end;


function LSPTextEditsFromJSON(aData: TJSONData): TLSPTextEditArray;

var
  lArray : TJSONArray;
  I,lCount : Integer;

begin
  Result:=[];
  if not (aData is TJSONArray) then
    exit;
  lArray:=TJSONArray(aData);
  SetLength(Result,lArray.Count);
  lCount:=0;
  For I:=0 to lArray.Count-1 do
    if lArray[I] is TJSONObject then
      begin
      Result[lCount].FromJSON(TJSONObject(lArray[I]));
      Inc(lCount);
      end;
  SetLength(Result,lCount);
end;


function LSPLocationsFromJSON(aData: TJSONData): TLSPLocationArray;

var
  lArray : TJSONArray;
  I,lCount : Integer;

begin
  Result:=[];
  if aData is TJSONObject then
    begin
    SetLength(Result,1);
    Result[0].FromJSON(TJSONObject(aData));
    end
  else if aData is TJSONArray then
    begin
    lArray:=TJSONArray(aData);
    SetLength(Result,lArray.Count);
    lCount:=0;
    For I:=0 to lArray.Count-1 do
      if lArray[I] is TJSONObject then
        begin
        Result[lCount].FromJSON(TJSONObject(lArray[I]));
        Inc(lCount);
        end;
    SetLength(Result,lCount);
    end;
end;


function LSPDiagnosticsFromJSON(aData: TJSONData): TLSPDiagnosticArray;

var
  lArray : TJSONArray;
  I,lCount : Integer;

begin
  Result:=[];
  if not (aData is TJSONArray) then
    exit;
  lArray:=TJSONArray(aData);
  SetLength(Result,lArray.Count);
  lCount:=0;
  For I:=0 to lArray.Count-1 do
    if lArray[I] is TJSONObject then
      begin
      Result[lCount].FromJSON(TJSONObject(lArray[I]));
      Inc(lCount);
      end;
  SetLength(Result,lCount);
end;


function LSPCodeActionsFromJSON(aData: TJSONData): TLSPCodeActionArray;

var
  lArray : TJSONArray;
  I,lCount : Integer;

begin
  Result:=[];
  if not (aData is TJSONArray) then
    exit;
  lArray:=TJSONArray(aData);
  SetLength(Result,lArray.Count);
  lCount:=0;
  For I:=0 to lArray.Count-1 do
    if lArray[I] is TJSONObject then
      begin
      Result[lCount].FromJSON(TJSONObject(lArray[I]));
      Inc(lCount);
      end;
  SetLength(Result,lCount);
end;


{ TLSPPosition }

procedure TLSPPosition.FromJSON(aJSON: TJSONObject);

begin
  Line:=GetInt(aJSON,'line',0);
  Character:=GetInt(aJSON,'character',0);
end;


function TLSPPosition.ToJSON: TJSONObject;

begin
  Result:=TJSONObject.Create(['line',Line,'character',Character]);
end;


class function TLSPPosition.Create(aLine, aCharacter: Integer): TLSPPosition;

begin
  Result.Line:=aLine;
  Result.Character:=aCharacter;
end;


{ TLSPRange }

procedure TLSPRange.FromJSON(aJSON: TJSONObject);

var
  lObj : TJSONObject;

begin
  StartPos:=Default(TLSPPosition);
  EndPos:=Default(TLSPPosition);
  lObj:=LSPGetObject(aJSON,'start');
  if Assigned(lObj) then
    StartPos.FromJSON(lObj);
  lObj:=LSPGetObject(aJSON,'end');
  if Assigned(lObj) then
    EndPos.FromJSON(lObj);
end;


function TLSPRange.ToJSON: TJSONObject;

begin
  Result:=TJSONObject.Create(['start',StartPos.ToJSON,'end',EndPos.ToJSON]);
end;


class function TLSPRange.Create(aStartLine, aStartChar, aEndLine, aEndChar: Integer): TLSPRange;

begin
  Result.StartPos:=TLSPPosition.Create(aStartLine,aStartChar);
  Result.EndPos:=TLSPPosition.Create(aEndLine,aEndChar);
end;


{ TLSPLocation }

procedure TLSPLocation.FromJSON(aJSON: TJSONObject);

var
  lObj : TJSONObject;

begin
  Range:=Default(TLSPRange);
  if Assigned(aJSON.Find('targetUri')) then
    begin
    URI:=GetStr(aJSON,'targetUri');
    lObj:=LSPGetObject(aJSON,'targetSelectionRange');
    if lObj=Nil then
      lObj:=LSPGetObject(aJSON,'targetRange');
    end
  else
    begin
    URI:=GetStr(aJSON,'uri');
    lObj:=LSPGetObject(aJSON,'range');
    end;
  if Assigned(lObj) then
    Range.FromJSON(lObj);
end;


{ TLSPTextEdit }

procedure TLSPTextEdit.FromJSON(aJSON: TJSONObject);

var
  lObj : TJSONObject;

begin
  Range:=Default(TLSPRange);
  NewText:=GetStr(aJSON,'newText');
  lObj:=LSPGetObject(aJSON,'range');
  if lObj=Nil then
    lObj:=LSPGetObject(aJSON,'insert');
  if Assigned(lObj) then
    Range.FromJSON(lObj);
end;


{ TLSPWorkspaceEdit }

procedure TLSPWorkspaceEdit.FromJSON(aJSON: TJSONObject);

var
  lChanges,lDoc,lItem : TJSONObject;
  lArray : TJSONArray;
  I,lCount : Integer;

begin
  DocumentEdits:=[];
  SkippedFileOperations:=0;
  lArray:=LSPGetArray(aJSON,'documentChanges');
  if Assigned(lArray) then
    begin
    SetLength(DocumentEdits,lArray.Count);
    lCount:=0;
    For I:=0 to lArray.Count-1 do
      begin
      if not (lArray[I] is TJSONObject) then
        continue;
      lItem:=TJSONObject(lArray[I]);
      lDoc:=LSPGetObject(lItem,'textDocument');
      if (lDoc=Nil) or Assigned(lItem.Find('kind')) then
        begin
        Inc(SkippedFileOperations);
        continue;
        end;
      DocumentEdits[lCount].URI:=GetStr(lDoc,'uri');
      DocumentEdits[lCount].Version:=GetInt(lDoc,'version',-1);
      DocumentEdits[lCount].Edits:=LSPTextEditsFromJSON(lItem.Find('edits'));
      Inc(lCount);
      end;
    SetLength(DocumentEdits,lCount);
    exit;
    end;
  lChanges:=LSPGetObject(aJSON,'changes');
  if lChanges=Nil then
    exit;
  SetLength(DocumentEdits,lChanges.Count);
  For I:=0 to lChanges.Count-1 do
    begin
    DocumentEdits[I].URI:=lChanges.Names[I];
    DocumentEdits[I].Version:=-1;
    DocumentEdits[I].Edits:=LSPTextEditsFromJSON(lChanges.Items[I]);
    end;
end;


{ TLSPDiagnostic }

procedure TLSPDiagnostic.FromJSON(aJSON: TJSONObject);

var
  lObj : TJSONObject;
  lSeverity : Integer;
  lData : TJSONData;

begin
  Range:=Default(TLSPRange);
  lObj:=LSPGetObject(aJSON,'range');
  if Assigned(lObj) then
    Range.FromJSON(lObj);
  lSeverity:=GetInt(aJSON,'severity',0);
  if (lSeverity>=Ord(Low(TLSPDiagnosticSeverity))) and (lSeverity<=Ord(High(TLSPDiagnosticSeverity))) then
    Severity:=TLSPDiagnosticSeverity(lSeverity)
  else
    Severity:=dsNone;
  Code:=GetStr(aJSON,'code');
  Source:=GetStr(aJSON,'source');
  Message:=GetStr(aJSON,'message');
  lData:=aJSON.Find('data');
  if Assigned(lData) then
    Data:=lData.AsJSON
  else
    Data:='';
end;


function TLSPDiagnostic.ToJSON: TJSONObject;

begin
  Result:=TJSONObject.Create(['range',Range.ToJSON,'message',Message]);
  if Severity<>dsNone then
    Result.Add('severity',Ord(Severity));
  if Code<>'' then
    Result.Add('code',Code);
  if Source<>'' then
    Result.Add('source',Source);
  if Data<>'' then
    Result.Add('data',GetJSON(Data));
end;


{ TLSPMarkupContent }

procedure TLSPMarkupContent.FromJSON(aData: TJSONData);

var
  lObj : TJSONObject;
  lArray : TJSONArray;
  lPart : TLSPMarkupContent;
  I : Integer;

begin
  Kind:=mkPlainText;
  Value:='';
  if aData=Nil then
    exit;
  case aData.JSONType of
    jtString:
      begin
      Kind:=mkMarkdown;
      Value:=aData.AsString;
      end;
    jtObject:
      begin
      lObj:=TJSONObject(aData);
      if Assigned(lObj.Find('kind')) then
        begin
        if GetStr(lObj,'kind')='markdown' then
          Kind:=mkMarkdown;
        Value:=GetStr(lObj,'value');
        end
      else
        begin
        Kind:=mkMarkdown;
        Value:='```'+GetStr(lObj,'language')+LineEnding+GetStr(lObj,'value')+LineEnding+'```';
        end;
      end;
    jtArray:
      begin
      lArray:=TJSONArray(aData);
      Kind:=mkMarkdown;
      For I:=0 to lArray.Count-1 do
        begin
        lPart.FromJSON(lArray[I]);
        if lPart.Value='' then
          continue;
        if Value<>'' then
          Value:=Value+LineEnding+LineEnding;
        Value:=Value+lPart.Value;
        end;
      end;
  else
    ;
  end;
end;


{ TLSPHover }

procedure TLSPHover.FromJSON(aJSON: TJSONObject);

var
  lObj : TJSONObject;

begin
  Contents.FromJSON(aJSON.Find('contents'));
  lObj:=LSPGetObject(aJSON,'range');
  HasRange:=Assigned(lObj);
  Range:=Default(TLSPRange);
  if HasRange then
    Range.FromJSON(lObj);
end;


{ TLSPCompletionItem }

procedure TLSPCompletionItem.FromJSON(aJSON: TJSONObject);

var
  lObj : TJSONObject;

begin
  Caption:=GetStr(aJSON,'label');
  Kind:=GetInt(aJSON,'kind',0);
  Detail:=GetStr(aJSON,'detail');
  Documentation.FromJSON(aJSON.Find('documentation'));
  SortText:=GetStr(aJSON,'sortText');
  FilterText:=GetStr(aJSON,'filterText');
  InsertText:=GetStr(aJSON,'insertText');
  if GetInt(aJSON,'insertTextFormat',1)=2 then
    InsertTextFormat:=itfSnippet
  else
    InsertTextFormat:=itfPlainText;
  lObj:=LSPGetObject(aJSON,'textEdit');
  HasTextEdit:=Assigned(lObj);
  TextEdit:=Default(TLSPTextEdit);
  if HasTextEdit then
    TextEdit.FromJSON(lObj);
  AdditionalTextEdits:=LSPTextEditsFromJSON(aJSON.Find('additionalTextEdits'));
  RawJSON:=aJSON.AsJSON;
end;


function TLSPCompletionItem.TextToInsert: String;

begin
  if HasTextEdit then
    Result:=TextEdit.NewText
  else if InsertText<>'' then
    Result:=InsertText
  else
    Result:=Caption;
end;


{ TLSPCompletionList }

procedure TLSPCompletionList.FromJSON(aData: TJSONData);

var
  lArray : TJSONArray;
  I,lCount : Integer;

begin
  IsIncomplete:=False;
  Items:=[];
  lArray:=Nil;
  if aData is TJSONArray then
    lArray:=TJSONArray(aData)
  else if aData is TJSONObject then
    begin
    IsIncomplete:=TJSONObject(aData).Get('isIncomplete',False);
    lArray:=LSPGetArray(TJSONObject(aData),'items');
    end;
  if lArray=Nil then
    exit;
  SetLength(Items,lArray.Count);
  lCount:=0;
  For I:=0 to lArray.Count-1 do
    if lArray[I] is TJSONObject then
      begin
      Items[lCount].FromJSON(TJSONObject(lArray[I]));
      Inc(lCount);
      end;
  SetLength(Items,lCount);
end;


{ TLSPSignatureInformation }

procedure TLSPSignatureInformation.FromJSON(aJSON: TJSONObject);

var
  lArray,lOffsets : TJSONArray;
  lParam : TJSONObject;
  lLabel : TJSONData;
  I,lCount,lStart,lEnd : Integer;

begin
  Caption:=GetStr(aJSON,'label');
  Documentation.FromJSON(aJSON.Find('documentation'));
  ActiveParameter:=GetInt(aJSON,'activeParameter',-1);
  Parameters:=[];
  lArray:=LSPGetArray(aJSON,'parameters');
  if lArray=Nil then
    exit;
  SetLength(Parameters,lArray.Count);
  lCount:=0;
  For I:=0 to lArray.Count-1 do
    begin
    if not (lArray[I] is TJSONObject) then
      continue;
    lParam:=TJSONObject(lArray[I]);
    lLabel:=lParam.Find('label');
    Parameters[lCount].Caption:='';
    if lLabel is TJSONArray then
      begin
      lOffsets:=TJSONArray(lLabel);
      if lOffsets.Count=2 then
        begin
        lStart:=LSPUTF16ToUTF8Offset(Caption,lOffsets.Integers[0]);
        lEnd:=LSPUTF16ToUTF8Offset(Caption,lOffsets.Integers[1]);
        Parameters[lCount].Caption:=Copy(Caption,lStart+1,lEnd-lStart);
        end;
      end
    else if Assigned(lLabel) then
      Parameters[lCount].Caption:=lLabel.AsString;
    Parameters[lCount].Documentation.FromJSON(lParam.Find('documentation'));
    Inc(lCount);
    end;
  SetLength(Parameters,lCount);
end;


{ TLSPSignatureHelp }

procedure TLSPSignatureHelp.FromJSON(aData: TJSONData);

var
  lObj : TJSONObject;
  lArray : TJSONArray;
  I,lCount : Integer;

begin
  Signatures:=[];
  ActiveSignature:=0;
  ActiveParameter:=0;
  if not (aData is TJSONObject) then
    exit;
  lObj:=TJSONObject(aData);
  ActiveSignature:=GetInt(lObj,'activeSignature',0);
  ActiveParameter:=GetInt(lObj,'activeParameter',0);
  lArray:=LSPGetArray(lObj,'signatures');
  if lArray=Nil then
    exit;
  SetLength(Signatures,lArray.Count);
  lCount:=0;
  For I:=0 to lArray.Count-1 do
    if lArray[I] is TJSONObject then
      begin
      Signatures[lCount].FromJSON(TJSONObject(lArray[I]));
      Inc(lCount);
      end;
  SetLength(Signatures,lCount);
end;


{ TLSPDocumentSymbol }

constructor TLSPDocumentSymbol.Create;

begin
  FChildren:=TLSPDocumentSymbolList.Create(True);
end;


destructor TLSPDocumentSymbol.Destroy;

begin
  FreeAndNil(FChildren);
  inherited Destroy;
end;


procedure TLSPDocumentSymbol.FromJSON(aJSON: TJSONObject);

var
  lObj,lLoc : TJSONObject;

begin
  Name:=GetStr(aJSON,'name');
  Detail:=GetStr(aJSON,'detail');
  Kind:=GetInt(aJSON,'kind',0);
  ContainerName:=GetStr(aJSON,'containerName');
  Range:=Default(TLSPRange);
  SelectionRange:=Default(TLSPRange);
  lLoc:=LSPGetObject(aJSON,'location');
  if Assigned(lLoc) then
    begin
    URI:=GetStr(lLoc,'uri');
    lObj:=LSPGetObject(lLoc,'range');
    if Assigned(lObj) then
      Range.FromJSON(lObj);
    SelectionRange:=Range;
    end
  else
    begin
    lObj:=LSPGetObject(aJSON,'range');
    if Assigned(lObj) then
      Range.FromJSON(lObj);
    lObj:=LSPGetObject(aJSON,'selectionRange');
    if Assigned(lObj) then
      SelectionRange.FromJSON(lObj)
    else
      SelectionRange:=Range;
    end;
  FChildren.Clear;
  FChildren.AddFromJSON(aJSON.Find('children'));
end;


{ TLSPDocumentSymbolList }

function TLSPDocumentSymbolList.GetSymbol(aIndex: Integer): TLSPDocumentSymbol;

begin
  Result:=TLSPDocumentSymbol(Items[aIndex]);
end;


procedure TLSPDocumentSymbolList.AddFromJSON(aData: TJSONData);

var
  lArray : TJSONArray;
  lSymbol : TLSPDocumentSymbol;
  I : Integer;

begin
  if not (aData is TJSONArray) then
    exit;
  lArray:=TJSONArray(aData);
  For I:=0 to lArray.Count-1 do
    if lArray[I] is TJSONObject then
      begin
      lSymbol:=TLSPDocumentSymbol.Create;
      Add(lSymbol);
      lSymbol.FromJSON(TJSONObject(lArray[I]));
      end;
end;


{ TLSPCommand }

procedure TLSPCommand.FromJSON(aJSON: TJSONObject);

var
  lArgs : TJSONData;

begin
  Title:=GetStr(aJSON,'title');
  Command:=GetStr(aJSON,'command');
  lArgs:=aJSON.Find('arguments');
  if Assigned(lArgs) then
    Arguments:=lArgs.AsJSON
  else
    Arguments:='';
end;


{ TLSPCodeAction }

procedure TLSPCodeAction.FromJSON(aJSON: TJSONObject);

var
  lData : TJSONData;

begin
  Title:=GetStr(aJSON,'title');
  Kind:=GetStr(aJSON,'kind');
  IsPreferred:=aJSON.Get('isPreferred',False);
  Edit:=Default(TLSPWorkspaceEdit);
  Command:=Default(TLSPCommand);
  lData:=aJSON.Find('command');
  if lData is TJSONString then
    begin
    HasCommand:=True;
    Command.FromJSON(aJSON);
    HasEdit:=False;
    exit;
    end;
  HasCommand:=lData is TJSONObject;
  if HasCommand then
    Command.FromJSON(TJSONObject(lData));
  lData:=aJSON.Find('edit');
  HasEdit:=lData is TJSONObject;
  if HasEdit then
    Edit.FromJSON(TJSONObject(lData));
end;


{ TLSPServerCapabilities }

procedure TLSPServerCapabilities.FromJSON(aJSON: TJSONObject);

var
  lSync,lData : TJSONData;
  lObj : TJSONObject;
  lKind : Integer;

begin
  Self:=Default(TLSPServerCapabilities);
  RawJSON:=aJSON.AsJSON;
  PositionEncoding:=GetStr(aJSON,'positionEncoding');
  if PositionEncoding='' then
    PositionEncoding:='utf-16';
  lSync:=aJSON.Find('textDocumentSync');
  lKind:=0;
  if Assigned(lSync) and (lSync.JSONType=jtNumber) then
    begin
    lKind:=lSync.AsInteger;
    OpenClose:=lKind>0;
    end
  else if lSync is TJSONObject then
    begin
    lObj:=TJSONObject(lSync);
    lKind:=GetInt(lObj,'change',0);
    OpenClose:=lObj.Get('openClose',False);
    lData:=lObj.Find('save');
    if Assigned(lData) then
      begin
      if lData.JSONType=jtBoolean then
        Save:=lData.AsBoolean
      else if lData is TJSONObject then
        begin
        Save:=True;
        SaveIncludeText:=TJSONObject(lData).Get('includeText',False);
        end;
      end;
    end;
  if (lKind>=Ord(Low(TLSPTextDocumentSyncKind))) and (lKind<=Ord(High(TLSPTextDocumentSyncKind))) then
    TextDocumentSync:=TLSPTextDocumentSyncKind(lKind);
  Completion:=GetProvider(aJSON,'completionProvider');
  lObj:=LSPGetObject(aJSON,'completionProvider');
  if Assigned(lObj) then
    begin
    CompletionResolve:=lObj.Get('resolveProvider',False);
    CompletionTriggerCharacters:=GetStringArray(lObj,'triggerCharacters');
    end;
  Hover:=GetProvider(aJSON,'hoverProvider');
  SignatureHelp:=GetProvider(aJSON,'signatureHelpProvider');
  lObj:=LSPGetObject(aJSON,'signatureHelpProvider');
  if Assigned(lObj) then
    begin
    SignatureTriggerCharacters:=GetStringArray(lObj,'triggerCharacters');
    SignatureRetriggerCharacters:=GetStringArray(lObj,'retriggerCharacters');
    end;
  Declaration:=GetProvider(aJSON,'declarationProvider');
  Definition:=GetProvider(aJSON,'definitionProvider');
  TypeDefinition:=GetProvider(aJSON,'typeDefinitionProvider');
  Implementation_:=GetProvider(aJSON,'implementationProvider');
  References:=GetProvider(aJSON,'referencesProvider');
  DocumentSymbol:=GetProvider(aJSON,'documentSymbolProvider');
  CodeAction:=GetProvider(aJSON,'codeActionProvider');
  Formatting:=GetProvider(aJSON,'documentFormattingProvider');
  RangeFormatting:=GetProvider(aJSON,'documentRangeFormattingProvider');
  Rename:=GetProvider(aJSON,'renameProvider');
  lObj:=LSPGetObject(aJSON,'renameProvider');
  if Assigned(lObj) then
    PrepareRename:=lObj.Get('prepareProvider',False);
end;


{ TLSPInitializeResult }

procedure TLSPInitializeResult.FromJSON(aJSON: TJSONObject);

var
  lObj : TJSONObject;

begin
  Capabilities:=Default(TLSPServerCapabilities);
  ServerInfo:=Default(TLSPServerInfo);
  lObj:=LSPGetObject(aJSON,'capabilities');
  if Assigned(lObj) then
    Capabilities.FromJSON(lObj)
  else
    Capabilities.PositionEncoding:='utf-16';
  // clangd extension, used when the standard positionEncoding is absent
  if ((lObj=Nil) or (lObj.Find('positionEncoding')=Nil)) and (GetStr(aJSON,'offsetEncoding')<>'') then
    Capabilities.PositionEncoding:=GetStr(aJSON,'offsetEncoding');
  lObj:=LSPGetObject(aJSON,'serverInfo');
  if Assigned(lObj) then
    begin
    ServerInfo.Name:=GetStr(lObj,'name');
    ServerInfo.Version:=GetStr(lObj,'version');
    end;
end;


end.
