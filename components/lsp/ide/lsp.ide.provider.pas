{
  Source editor language provider and formatter backed by the LSP client controller.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.provider;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, LCLType, SynEdit, SrcEditorIntf, lsp.ide.controller;

Type

  { TLSPLanguageProvider }

  // Hints, navigation, completion triggers, code context and symbols for files a language server handles
  TLSPLanguageProvider = class(TSourceEditorLanguageProvider)
  public
    destructor Destroy; override;
    // True if a ready language server handles the file of aSrcEdit
    function HandlesEditor(aSrcEdit : TSourceEditorInterface) : boolean; override;
    // True if aChar completes one of the completion trigger characters of the server
    function IsCompletionTrigger(aSrcEdit : TSourceEditorInterface; const aLine : string; aLogX : integer;
      const aChar : TUTF8Char) : boolean; override;
    // Request hover information, shown when the server replies
    function GetHint(aSrcEdit : TSourceEditorInterface; const aLogXY : TPoint; aAutoShown : boolean;
      out aBaseURL, aHint : string) : TSourceEditorProviderResult; override;
    // Jump to the definition of the symbol at aLogXY
    function FindDeclaration(aSrcEdit : TSourceEditorInterface; const aLogXY : TPoint) : TSourceEditorProviderResult; override;
    // List the references of the symbol at the caret, or rename it
    function FindReferences(aSrcEdit : TSourceEditorInterface; const aLogXY : TPoint;
      aRename : boolean) : TSourceEditorProviderResult; override;
    // True if there is an identifier at aLogXY
    function IsMouseLink(aSrcEdit : TSourceEditorInterface; const aLogXY : TPoint) : boolean; override;
    // True if aChar is a signature help trigger character of the server
    function IsCodeContextTrigger(aSrcEdit : TSourceEditorInterface; const aChar : TUTF8Char) : boolean; override;
    // Request the signature help at the caret, shown when the server replies
    function ShowCodeContext(aSrcEdit : TSourceEditorInterface; aManual : boolean) : TSourceEditorProviderResult; override;
    // The document symbols of the file
    function GetSymbols(aSrcEdit : TSourceEditorInterface; aSymbols : TSourceSymbolList) : TSourceEditorProviderResult; override;
  end;

  { TLSPFormatter }

  // Formats files whose language server supports document formatting
  TLSPFormatter = class(TSourceEditorFormatter)
  public
    destructor Destroy; override;
    // True if a ready language server handles the file and formats documents
    function HandlesEditor(aSrcEdit : TSourceEditorInterface) : boolean; override;
    // Request formatting of the whole document
    procedure FormatSource(aSrcEdit : TSourceEditorInterface; aSelectionOnly : boolean); override;
  end;

implementation

{ TLSPLanguageProvider }

destructor TLSPLanguageProvider.Destroy;

begin
  if Assigned(SourceEditorManagerIntf) then
    SourceEditorManagerIntf.UnregisterLanguageProvider(Self);
  inherited Destroy;
end;


function TLSPLanguageProvider.HandlesEditor(aSrcEdit: TSourceEditorInterface): boolean;

begin
  Result:=Assigned(LSPController) and LSPController.HandlesEditor(aSrcEdit);
end;


function TLSPLanguageProvider.IsCompletionTrigger(aSrcEdit: TSourceEditorInterface; const aLine: string; aLogX: integer;
  const aChar: TUTF8Char): boolean;

begin
  Result:=Assigned(LSPController) and LSPController.IsCompletionTrigger(aSrcEdit,aLine,aLogX,aChar);
end;


function TLSPLanguageProvider.GetHint(aSrcEdit: TSourceEditorInterface; const aLogXY: TPoint; aAutoShown: boolean;
  out aBaseURL, aHint: string): TSourceEditorProviderResult;

begin
  aBaseURL:='';
  aHint:='';
  if Assigned(LSPController) and LSPController.RequestHover(aSrcEdit,aLogXY,aAutoShown) then
    Result:=sprPending
  else
    Result:=sprHandled;
end;


function TLSPLanguageProvider.FindDeclaration(aSrcEdit: TSourceEditorInterface; const aLogXY: TPoint): TSourceEditorProviderResult;

begin
  Result:=sprNotHandled;
  if LSPController=Nil then
    exit;
  aSrcEdit.CursorTextXY:=aLogXY;
  LSPController.GotoDefinitionIn(aSrcEdit);
  Result:=sprHandled;
end;


function TLSPLanguageProvider.FindReferences(aSrcEdit: TSourceEditorInterface; const aLogXY: TPoint;
  aRename: boolean): TSourceEditorProviderResult;

begin
  Result:=sprNotHandled;
  if LSPController=Nil then
    exit;
  aSrcEdit.CursorTextXY:=aLogXY;
  if aRename then
    LSPController.RenameSymbol(aSrcEdit)
  else
    LSPController.FindReferences(aSrcEdit);
  Result:=sprHandled;
end;


function TLSPLanguageProvider.IsMouseLink(aSrcEdit: TSourceEditorInterface; const aLogXY: TPoint): boolean;

var
  lWord : String;

begin
  Result:=False;
  if not (aSrcEdit.EditorControl is TSynEdit) then
    exit;
  lWord:=TSynEdit(aSrcEdit.EditorControl).GetWordAtRowCol(aLogXY);
  Result:=(lWord<>'') and (lWord[1] in ['A'..'Z','a'..'z','_']);
end;


function TLSPLanguageProvider.IsCodeContextTrigger(aSrcEdit: TSourceEditorInterface; const aChar: TUTF8Char): boolean;

begin
  Result:=Assigned(LSPController) and LSPController.IsSignatureTrigger(aSrcEdit,aChar);
end;


function TLSPLanguageProvider.ShowCodeContext(aSrcEdit: TSourceEditorInterface; aManual: boolean): TSourceEditorProviderResult;

begin
  if Assigned(LSPController) and LSPController.RequestSignature(aSrcEdit) then
    Result:=sprPending
  else
    Result:=sprHandled;
end;


function TLSPLanguageProvider.GetSymbols(aSrcEdit: TSourceEditorInterface; aSymbols: TSourceSymbolList): TSourceEditorProviderResult;

begin
  if Assigned(LSPController) then
    Result:=LSPController.GetSymbols(aSrcEdit,aSymbols)
  else
    Result:=sprNotHandled;
end;


{ TLSPFormatter }

destructor TLSPFormatter.Destroy;

begin
  if Assigned(SourceEditorManagerIntf) then
    SourceEditorManagerIntf.UnregisterFormatter(Self);
  inherited Destroy;
end;


function TLSPFormatter.HandlesEditor(aSrcEdit: TSourceEditorInterface): boolean;

begin
  Result:=Assigned(LSPController) and LSPController.CanFormat(aSrcEdit);
end;


procedure TLSPFormatter.FormatSource(aSrcEdit: TSourceEditorInterface; aSelectionOnly: boolean);

begin
  if Assigned(LSPController) then
    LSPController.FormatEditor(aSrcEdit);
end;


end.
