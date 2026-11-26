{
  Tests for LSP type conversion and position helpers.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.types.test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, jsonparser, lsp.types;

Type

  { TLSPTypesTest }

  TLSPTypesTest = class(TTestCase)
  private
    FJSON : TJSONData;
    function Parse(const aJSON : String) : TJSONData;
    function ParseObject(const aJSON : String) : TJSONObject;
  protected
    procedure TearDown; override;
  published
    procedure TestUTF8ToUTF16Offset;
    procedure TestUTF16ToUTF8Offset;
    procedure TestOffsetPastEndOfLine;
    procedure TestURIRoundTrip;
    procedure TestLocationsSingle;
    procedure TestLocationsArray;
    procedure TestLocationLinks;
    procedure TestLocationsNull;
    procedure TestMarkupContent;
    procedure TestMarkedString;
    procedure TestMarkedStringArray;
    procedure TestWorkspaceEditChanges;
    procedure TestWorkspaceEditDocumentChanges;
    procedure TestCompletionListObject;
    procedure TestCompletionArray;
    procedure TestCompletionTextToInsert;
    procedure TestSignatureHelpLabelOffsets;
    procedure TestDocumentSymbolsHierarchical;
    procedure TestSymbolInformation;
    procedure TestCodeActionAndCommand;
    procedure TestCapabilitiesNumericSync;
    procedure TestCapabilitiesObjectSync;
    procedure TestDiagnosticRoundTrip;
    procedure TestOffsetEncodingExtension;
  end;

implementation

function TLSPTypesTest.Parse(const aJSON: String): TJSONData;

begin
  FreeAndNil(FJSON);
  FJSON:=GetJSON(aJSON);
  Result:=FJSON;
end;


function TLSPTypesTest.ParseObject(const aJSON: String): TJSONObject;

begin
  Result:=Parse(aJSON) as TJSONObject;
end;


procedure TLSPTypesTest.TearDown;

begin
  FreeAndNil(FJSON);
end;


procedure TLSPTypesTest.TestUTF8ToUTF16Offset;

var
  lLine : String;

begin
  lLine:='a'#$C3#$A9'b'#$E2#$82#$AC'c'#$F0#$9F#$98#$80'd';
  AssertEquals('Start',0,LSPUTF8ToUTF16Offset(lLine,0));
  AssertEquals('After a',1,LSPUTF8ToUTF16Offset(lLine,1));
  AssertEquals('After 2-byte char',2,LSPUTF8ToUTF16Offset(lLine,3));
  AssertEquals('After b',3,LSPUTF8ToUTF16Offset(lLine,4));
  AssertEquals('After 3-byte char',4,LSPUTF8ToUTF16Offset(lLine,7));
  AssertEquals('After c',5,LSPUTF8ToUTF16Offset(lLine,8));
  AssertEquals('After 4-byte char counts 2 units',7,LSPUTF8ToUTF16Offset(lLine,12));
  AssertEquals('After d',8,LSPUTF8ToUTF16Offset(lLine,13));
end;


procedure TLSPTypesTest.TestUTF16ToUTF8Offset;

var
  lLine : String;

begin
  lLine:='a'#$C3#$A9'b'#$E2#$82#$AC'c'#$F0#$9F#$98#$80'd';
  AssertEquals('Start',0,LSPUTF16ToUTF8Offset(lLine,0));
  AssertEquals('After 2-byte char',3,LSPUTF16ToUTF8Offset(lLine,2));
  AssertEquals('After 3-byte char',7,LSPUTF16ToUTF8Offset(lLine,4));
  AssertEquals('After surrogate pair',12,LSPUTF16ToUTF8Offset(lLine,7));
  AssertEquals('End',13,LSPUTF16ToUTF8Offset(lLine,8));
end;


procedure TLSPTypesTest.TestOffsetPastEndOfLine;

begin
  AssertEquals('UTF-8 past end',5,LSPUTF8ToUTF16Offset('abc',5));
  AssertEquals('UTF-16 past end',5,LSPUTF16ToUTF8Offset('abc',5));
end;


procedure TLSPTypesTest.TestURIRoundTrip;

var
  lFile,lURI : String;

begin
  lFile:=IncludeTrailingPathDelimiter(GetTempDir)+'dir with space'+PathDelim+'a#b.c';
  lURI:=LSPFileNameToURI(lFile);
  AssertTrue('Starts with file://',Pos('file://',lURI)=1);
  AssertTrue('Space encoded',Pos('%20',lURI)>0);
  AssertEquals('Round trip',lFile,LSPURIToFileName(lURI));
  AssertEquals('Non-file URI','',LSPURIToFileName('untitled:Untitled-1'));
end;


procedure TLSPTypesTest.TestLocationsSingle;

var
  lLocs : TLSPLocationArray;

begin
  lLocs:=LSPLocationsFromJSON(Parse('{"uri":"file:///a.c","range":{"start":{"line":3,"character":4},"end":{"line":3,"character":9}}}'));
  AssertEquals('Count',1,Length(lLocs));
  AssertEquals('URI','file:///a.c',lLocs[0].URI);
  AssertEquals('Line',3,lLocs[0].Range.StartPos.Line);
  AssertEquals('End character',9,lLocs[0].Range.EndPos.Character);
end;


procedure TLSPTypesTest.TestLocationsArray;

var
  lLocs : TLSPLocationArray;

begin
  lLocs:=LSPLocationsFromJSON(Parse('[{"uri":"file:///a.c","range":{"start":{"line":1,"character":0},"end":{"line":1,"character":1}}},'+
                                     '{"uri":"file:///b.c","range":{"start":{"line":2,"character":0},"end":{"line":2,"character":1}}}]'));
  AssertEquals('Count',2,Length(lLocs));
  AssertEquals('Second URI','file:///b.c',lLocs[1].URI);
end;


procedure TLSPTypesTest.TestLocationLinks;

var
  lLocs : TLSPLocationArray;

begin
  lLocs:=LSPLocationsFromJSON(Parse('[{"targetUri":"file:///h.h",'+
    '"targetRange":{"start":{"line":10,"character":0},"end":{"line":20,"character":1}},'+
    '"targetSelectionRange":{"start":{"line":12,"character":5},"end":{"line":12,"character":8}}}]'));
  AssertEquals('Count',1,Length(lLocs));
  AssertEquals('Target URI','file:///h.h',lLocs[0].URI);
  AssertEquals('Selection range used',12,lLocs[0].Range.StartPos.Line);
  AssertEquals('Selection start character',5,lLocs[0].Range.StartPos.Character);
end;


procedure TLSPTypesTest.TestLocationsNull;

begin
  AssertEquals('Null gives no locations',0,Length(LSPLocationsFromJSON(Parse('null'))));
  AssertEquals('Nil gives no locations',0,Length(LSPLocationsFromJSON(Nil)));
end;


procedure TLSPTypesTest.TestMarkupContent;

var
  lContent : TLSPMarkupContent;

begin
  lContent.FromJSON(Parse('{"kind":"markdown","value":"**int** x"}'));
  AssertTrue('Markdown kind',lContent.Kind=mkMarkdown);
  AssertEquals('Value','**int** x',lContent.Value);
  lContent.FromJSON(Parse('{"kind":"plaintext","value":"int x"}'));
  AssertTrue('Plain text kind',lContent.Kind=mkPlainText);
end;


procedure TLSPTypesTest.TestMarkedString;

var
  lContent : TLSPMarkupContent;

begin
  lContent.FromJSON(Parse('{"language":"c","value":"int x;"}'));
  AssertTrue('Markdown kind',lContent.Kind=mkMarkdown);
  AssertEquals('Fenced code','```c'+LineEnding+'int x;'+LineEnding+'```',lContent.Value);
end;


procedure TLSPTypesTest.TestMarkedStringArray;

var
  lContent : TLSPMarkupContent;

begin
  lContent.FromJSON(Parse('["first",{"language":"py","value":"x=1"},""]'));
  AssertEquals('Parts joined','first'+LineEnding+LineEnding+'```py'+LineEnding+'x=1'+LineEnding+'```',lContent.Value);
end;


procedure TLSPTypesTest.TestWorkspaceEditChanges;

var
  lEdit : TLSPWorkspaceEdit;

begin
  lEdit.FromJSON(ParseObject('{"changes":{"file:///a.c":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":3}},"newText":"foo"}],'+
                              '"file:///b.c":[]}}'));
  AssertEquals('Two documents',2,Length(lEdit.DocumentEdits));
  AssertEquals('First URI','file:///a.c',lEdit.DocumentEdits[0].URI);
  AssertEquals('No version',-1,lEdit.DocumentEdits[0].Version);
  AssertEquals('One edit',1,Length(lEdit.DocumentEdits[0].Edits));
  AssertEquals('New text','foo',lEdit.DocumentEdits[0].Edits[0].NewText);
end;


procedure TLSPTypesTest.TestWorkspaceEditDocumentChanges;

var
  lEdit : TLSPWorkspaceEdit;

begin
  lEdit.FromJSON(ParseObject('{"documentChanges":['+
    '{"textDocument":{"uri":"file:///a.c","version":4},"edits":[{"range":{"start":{"line":1,"character":0},"end":{"line":1,"character":0}},"newText":"x"}]},'+
    '{"kind":"create","uri":"file:///new.c"}]}'));
  AssertEquals('One text document edit',1,Length(lEdit.DocumentEdits));
  AssertEquals('Version',4,lEdit.DocumentEdits[0].Version);
  AssertEquals('File operation skipped',1,lEdit.SkippedFileOperations);
end;


procedure TLSPTypesTest.TestCompletionListObject;

var
  lList : TLSPCompletionList;

begin
  lList.FromJSON(Parse('{"isIncomplete":true,"items":[{"label":"printf","kind":3,"detail":"int printf(const char *, ...)"}]}'));
  AssertTrue('Incomplete',lList.IsIncomplete);
  AssertEquals('One item',1,Length(lList.Items));
  AssertEquals('Label','printf',lList.Items[0].Caption);
  AssertEquals('Kind',3,lList.Items[0].Kind);
  AssertTrue('Raw JSON kept',Pos('printf',lList.Items[0].RawJSON)>0);
end;


procedure TLSPTypesTest.TestCompletionArray;

var
  lList : TLSPCompletionList;

begin
  lList.FromJSON(Parse('[{"label":"a"},{"label":"b"}]'));
  AssertFalse('Complete',lList.IsIncomplete);
  AssertEquals('Two items',2,Length(lList.Items));
  lList.FromJSON(Parse('null'));
  AssertEquals('Null gives no items',0,Length(lList.Items));
end;


procedure TLSPTypesTest.TestCompletionTextToInsert;

var
  lItem : TLSPCompletionItem;

begin
  lItem.FromJSON(ParseObject('{"label":"foo"}'));
  AssertEquals('Label used','foo',lItem.TextToInsert);
  lItem.FromJSON(ParseObject('{"label":"foo","insertText":"foo()"}'));
  AssertEquals('Insert text used','foo()',lItem.TextToInsert);
  lItem.FromJSON(ParseObject('{"label":"foo","insertText":"x","textEdit":{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":2}},"newText":"foobar"}}'));
  AssertEquals('Text edit used','foobar',lItem.TextToInsert);
  AssertTrue('Has text edit',lItem.HasTextEdit);
  lItem.FromJSON(ParseObject('{"label":"foo","textEdit":{"insert":{"start":{"line":0,"character":1},"end":{"line":0,"character":2}},'+
                             '"replace":{"start":{"line":0,"character":1},"end":{"line":0,"character":5}},"newText":"f"}}'));
  AssertEquals('InsertReplaceEdit uses insert range',2,lItem.TextEdit.Range.EndPos.Character);
end;


procedure TLSPTypesTest.TestSignatureHelpLabelOffsets;

var
  lHelp : TLSPSignatureHelp;

begin
  lHelp.FromJSON(Parse('{"activeSignature":0,"activeParameter":1,"signatures":[{"label":"int f(int a, char *b)",'+
                       '"parameters":[{"label":[6,11]},{"label":"char *b"}]}]}'));
  AssertEquals('One signature',1,Length(lHelp.Signatures));
  AssertEquals('Active parameter',1,lHelp.ActiveParameter);
  AssertEquals('Offset label','int a',lHelp.Signatures[0].Parameters[0].Caption);
  AssertEquals('String label','char *b',lHelp.Signatures[0].Parameters[1].Caption);
  AssertEquals('Signature active parameter not given',-1,lHelp.Signatures[0].ActiveParameter);
end;


procedure TLSPTypesTest.TestDocumentSymbolsHierarchical;

var
  lList : TLSPDocumentSymbolList;

begin
  lList:=TLSPDocumentSymbolList.Create(True);
  try
    lList.AddFromJSON(Parse('[{"name":"TFoo","kind":5,"range":{"start":{"line":1,"character":0},"end":{"line":9,"character":1}},'+
      '"selectionRange":{"start":{"line":1,"character":6},"end":{"line":1,"character":10}},'+
      '"children":[{"name":"Bar","kind":6,"range":{"start":{"line":2,"character":2},"end":{"line":2,"character":20}},'+
      '"selectionRange":{"start":{"line":2,"character":7},"end":{"line":2,"character":10}}}]}]'));
    AssertEquals('One top symbol',1,lList.Count);
    AssertEquals('Name','TFoo',lList[0].Name);
    AssertEquals('Selection start',6,lList[0].SelectionRange.StartPos.Character);
    AssertEquals('One child',1,lList[0].Children.Count);
    AssertEquals('Child name','Bar',lList[0].Children[0].Name);
  finally
    lList.Free;
  end;
end;


procedure TLSPTypesTest.TestSymbolInformation;

var
  lList : TLSPDocumentSymbolList;

begin
  lList:=TLSPDocumentSymbolList.Create(True);
  try
    lList.AddFromJSON(Parse('[{"name":"main","kind":12,"containerName":"","location":{"uri":"file:///a.c",'+
      '"range":{"start":{"line":4,"character":0},"end":{"line":8,"character":1}}}}]'));
    AssertEquals('One symbol',1,lList.Count);
    AssertEquals('URI from location','file:///a.c',lList[0].URI);
    AssertEquals('Range line',4,lList[0].Range.StartPos.Line);
    AssertEquals('Selection range equals range',4,lList[0].SelectionRange.StartPos.Line);
  finally
    lList.Free;
  end;
end;


procedure TLSPTypesTest.TestCodeActionAndCommand;

var
  lActions : TLSPCodeActionArray;

begin
  lActions:=LSPCodeActionsFromJSON(Parse('[{"title":"Fix it","kind":"quickfix","isPreferred":true,'+
    '"edit":{"changes":{"file:///a.c":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":0}},"newText":";"}]}}},'+
    '{"title":"Run","command":"do.it","arguments":[1,"x"]}]'));
  AssertEquals('Two actions',2,Length(lActions));
  AssertTrue('First has edit',lActions[0].HasEdit);
  AssertTrue('First preferred',lActions[0].IsPreferred);
  AssertFalse('First has no command',lActions[0].HasCommand);
  AssertTrue('Second is a command',lActions[1].HasCommand);
  AssertEquals('Command name','do.it',lActions[1].Command.Command);
  AssertEquals('Arguments JSON','[1, "x"]',lActions[1].Command.Arguments);
end;


procedure TLSPTypesTest.TestCapabilitiesNumericSync;

var
  lCaps : TLSPServerCapabilities;

begin
  lCaps.FromJSON(ParseObject('{"textDocumentSync":2,"hoverProvider":true,"definitionProvider":{},"referencesProvider":false}'));
  AssertTrue('Incremental sync',lCaps.TextDocumentSync=tdsIncremental);
  AssertTrue('Open/close implied',lCaps.OpenClose);
  AssertTrue('Hover',lCaps.Hover);
  AssertTrue('Definition from options object',lCaps.Definition);
  AssertFalse('References false',lCaps.References);
  AssertEquals('Default encoding','utf-16',lCaps.PositionEncoding);
end;


procedure TLSPTypesTest.TestCapabilitiesObjectSync;

var
  lCaps : TLSPServerCapabilities;

begin
  lCaps.FromJSON(ParseObject('{"positionEncoding":"utf-8","textDocumentSync":{"openClose":true,"change":1,"save":{"includeText":true}},'+
    '"completionProvider":{"resolveProvider":true,"triggerCharacters":[".","->"]},'+
    '"signatureHelpProvider":{"triggerCharacters":["("]},"renameProvider":{"prepareProvider":true}}'));
  AssertTrue('Full sync',lCaps.TextDocumentSync=tdsFull);
  AssertTrue('Save',lCaps.Save);
  AssertTrue('Save includes text',lCaps.SaveIncludeText);
  AssertEquals('Encoding','utf-8',lCaps.PositionEncoding);
  AssertTrue('Completion resolve',lCaps.CompletionResolve);
  AssertEquals('Trigger characters',2,Length(lCaps.CompletionTriggerCharacters));
  AssertEquals('Second trigger','->',lCaps.CompletionTriggerCharacters[1]);
  AssertEquals('Signature trigger','(',lCaps.SignatureTriggerCharacters[0]);
  AssertTrue('Rename',lCaps.Rename);
  AssertTrue('Prepare rename',lCaps.PrepareRename);
end;


procedure TLSPTypesTest.TestDiagnosticRoundTrip;

var
  lDiag,lCopy : TLSPDiagnostic;
  lObj : TJSONObject;

begin
  lDiag.FromJSON(ParseObject('{"range":{"start":{"line":2,"character":1},"end":{"line":2,"character":4}},"severity":1,"code":42,"source":"clang","message":"bad"}'));
  AssertTrue('Severity',lDiag.Severity=dsError);
  AssertEquals('Numeric code as text','42',lDiag.Code);
  lObj:=lDiag.ToJSON;
  try
    lCopy.FromJSON(lObj);
  finally
    lObj.Free;
  end;
  AssertEquals('Message','bad',lCopy.Message);
  AssertEquals('Source','clang',lCopy.Source);
  AssertEquals('Range end',4,lCopy.Range.EndPos.Character);
  AssertTrue('Severity kept',lCopy.Severity=dsError);
end;


procedure TLSPTypesTest.TestOffsetEncodingExtension;

var
  lResult : TLSPInitializeResult;

begin
  lResult.FromJSON(ParseObject('{"capabilities":{"hoverProvider":true},"offsetEncoding":"utf-8"}'));
  AssertEquals('offsetEncoding used without positionEncoding','utf-8',lResult.Capabilities.PositionEncoding);
  lResult.FromJSON(ParseObject('{"capabilities":{"positionEncoding":"utf-16"},"offsetEncoding":"utf-8"}'));
  AssertEquals('positionEncoding takes precedence','utf-16',lResult.Capabilities.PositionEncoding);
  lResult.FromJSON(ParseObject('{"capabilities":{}}'));
  AssertEquals('Default without either','utf-16',lResult.Capabilities.PositionEncoding);
end;


initialization
  RegisterTest(TLSPTypesTest);
end.
