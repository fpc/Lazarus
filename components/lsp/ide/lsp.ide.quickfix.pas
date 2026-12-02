{
  Quick fixes for LSP diagnostics in the Messages window, taken from the server's code actions.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.quickfix;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, IDEMsgIntf, IDEExternToolIntf, lsp.types, lsp.ide.controller;

Type

  { TLSPQuickFix }

  // Offers the code actions of the server for the selected LSP diagnostic
  TLSPQuickFix = class(TMsgQuickFix)
  private
    FFileName : String;
    FActions : TLSPCodeActionArray;
  public
    // Request the code actions of the first LSP diagnostic among the selected lines and add a menu item per action
    procedure CreateMenuItems(Fixes : TMsgQuickFixes); override;
    // Apply the code action of the chosen menu item
    procedure QuickFix(Fixes : TMsgQuickFixes; Msg : TMessageLine); override;
    // True: LSP diagnostics provide their own source range
    class function HasMultiMarker : Boolean; override;
    // The source range of the LSP diagnostic of Msg, Nil for other messages
    function GetMultiMarkers(Msg : TMessageLine) : TMsgMarkArray; override;
  end;

implementation

const
  CodeActionTimeout = 1500;

procedure TLSPQuickFix.CreateMenuItems(Fixes: TMsgQuickFixes);

var
  I,J : Integer;
  lMsg : TMessageLine;
  lActions : TLSPCodeActionArray;

begin
  FActions:=[];
  FFileName:='';
  if LSPController=Nil then
    exit;
  For I:=0 to Fixes.LineCount-1 do
    begin
    lMsg:=Fixes.Lines[I];
    if (lMsg.SubTool<>SubToolLSP) or not LSPController.GetCodeActions(lMsg,CodeActionTimeout,lActions) then
      continue;
    FFileName:=lMsg.GetFullFilename;
    FActions:=lActions;
    For J:=0 to Length(FActions)-1 do
      Fixes.AddMenuItem(Self,lMsg,FActions[J].Title,J);
    exit;
    end;
end;


procedure TLSPQuickFix.QuickFix(Fixes: TMsgQuickFixes; Msg: TMessageLine);

var
  lIdx : Integer;

begin
  if (LSPController=Nil) or (Fixes.CurrentCommand=Nil) then
    exit;
  lIdx:=Fixes.CurrentCommand.Tag;
  if (lIdx<0) or (lIdx>=Length(FActions)) then
    exit;
  LSPController.ExecuteCodeAction(FFileName,FActions[lIdx]);
end;


class function TLSPQuickFix.HasMultiMarker: Boolean;

begin
  Result:=True;
end;


function TLSPQuickFix.GetMultiMarkers(Msg: TMessageLine): TMsgMarkArray;

var
  lMark : TMsgMark;

begin
  Result:=Nil;
  if Assigned(LSPController) and LSPController.GetDiagnosticMark(Msg,lMark) then
    Result:=[lMark];
end;


end.
