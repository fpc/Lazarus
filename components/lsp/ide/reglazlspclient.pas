{
  Registration of the LSP client IDE integration: controller, language provider, formatter, commands,
  completion plugin, quick fixes and options page.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit reglazlspclient;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, LCLType, IDECommands, MenuIntf, IDEOptionsIntf, IDEOptEditorIntf, LazIDEIntf,
  SrcEditorIntf, IDEMsgIntf,
  lsp.ide.strings, lsp.ide.controller, lsp.ide.completion, lsp.ide.optionsframe, lsp.ide.quickfix, lsp.ide.provider;

var
  LSPOptionsFrameID : Integer = 3100;

// Register the package in the IDE
procedure Register;

implementation

// Register an IDE command and add it to the given menus
function AddCommand(aCategory : TIDECommandCategory; const aName, aCaption : String; aProc : TNotifyProcedure;
  aEditorMenu, aSourceMenu : TIDEMenuSection) : TIDECommand;

begin
  Result:=RegisterIDECommand(aCategory,aName,aCaption,CleanIDEShortCut,CleanIDEShortCut,Nil,aProc);
  RegisterIDEMenuCommand(aEditorMenu,'Editor'+aName,aCaption,Nil,Nil,Result);
  RegisterIDEMenuCommand(aSourceMenu,'Source'+aName,aCaption,Nil,Nil,Result);
end;


// Register the LSP command category, its commands and menu entries
procedure RegisterCommands;

var
  lCategory : TIDECommandCategory;
  lEditorMenu,lSourceMenu : TIDEMenuSection;

begin
  lCategory:=RegisterIDECommandCategory(Nil,'LSPClient',SLSPCommandCategory);
  lCategory.Scope:=IDECmdScopeSrcEditOnly;
  lEditorMenu:=RegisterIDESubMenu(SrcEditMenuSectionFirstStatic,'LSPEditorMenu',SLSPMenuCaption);
  lSourceMenu:=RegisterIDESubMenu(itmSourceTools,'LSPSourceMenu',SLSPMenuCaption);
  AddCommand(lCategory,'LSPGotoDeclaration',SLSPCmdDeclaration,@LSPCmdGotoDeclaration,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPRestart',SLSPCmdRestart,@LSPCmdRestart,lEditorMenu,lSourceMenu);
end;


procedure Register;

begin
  LSPController:=TLSPIDEController.Create(LazarusIDE.OwningComponent);
  RegisterCommands;
  RegisterIDEMsgQuickFix(TLSPQuickFix.Create);
  SourceEditorManagerIntf.RegisterCompletionPlugin(TLSPCompletionPlugin.Create(LSPController));
  SourceEditorManagerIntf.RegisterLanguageProvider(TLSPLanguageProvider.Create(LSPController));
  SourceEditorManagerIntf.RegisterFormatter(TLSPFormatter.Create(LSPController));
  LSPOptionsFrameID:=RegisterIDEOptionsEditor(GroupEnvironment,TLSPOptionsFrame,LSPOptionsFrameID)^.Index;
  LSPController.Init;
end;


end.
