{
  Registration of the LSP client IDE integration: controller, commands, menus, completion plugin and options page.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit reglazlspclient;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, LCLType, Forms, LazLoggerBase, IDECommands, MenuIntf, IDEOptionsIntf, IDEOptEditorIntf, LazIDEIntf,
  SrcEditorIntf, IDEWindowIntf, IDEMsgIntf,
  lsp.ide.strings, lsp.ide.controller, lsp.ide.completion, lsp.ide.optionsframe, lsp.ide.quickfix, lsp.ide.outline;

var
  LSPOptionsFrameID : Integer = 3100;

// Register the package in the IDE
procedure Register;

implementation

const
  OutlineFormName = 'LSPOutline';

var
  OutlineFormCreator : TIDEWindowCreator;

// Show the outline window
procedure ShowOutlineForm(Sender : TObject);

begin
  IDEWindowCreators.ShowForm(OutlineFormCreator.FormName,True);
end;


// Create the outline window for the IDE window manager
procedure CreateOutlineForm(Sender : TObject; aFormName : string; var aForm : TCustomForm; DoDisableAutoSizing : boolean);

begin
  if CompareText(aFormName,OutlineFormName)<>0 then
    begin
    DebugLn(['LSP: CreateOutlineForm: unexpected form name ',aFormName]);
    exit;
    end;
  IDEWindowCreators.CreateForm(aForm,TLSPOutlineForm,DoDisableAutoSizing,LazarusIDE.OwningComponent);
  aForm.Name:=aFormName;
  LSPOutlineForm:=aForm as TLSPOutlineForm;
end;


// Register the outline window, its command and its View menu entry
procedure RegisterOutlineWindow;

var
  lCategory : TIDECommandCategory;
  lCommand : TIDECommand;

begin
  lCategory:=IDECommandList.FindCategoryByName(CommandCategoryViewName);
  lCommand:=RegisterIDECommand(lCategory,'LSPViewOutline',SLSPOutlineCaption,CleanIDEShortCut,CleanIDEShortCut,Nil,@ShowOutlineForm);
  RegisterIDEMenuCommand(itmViewMainWindows,'LSPViewOutline',SLSPOutlineCaption,Nil,Nil,lCommand);
  OutlineFormCreator:=IDEWindowCreators.Add(OutlineFormName,@CreateOutlineForm,Nil,'70%','10%','95%','80%');
end;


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
  AddCommand(lCategory,'LSPGotoDefinition',SLSPCmdDefinition,@LSPCmdGotoDefinition,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPGotoDeclaration',SLSPCmdDeclaration,@LSPCmdGotoDeclaration,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPFindReferences',SLSPCmdReferences,@LSPCmdFindReferences,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPRename',SLSPCmdRename,@LSPCmdRename,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPFormat',SLSPCmdFormat,@LSPCmdFormat,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPHover',SLSPCmdHover,@LSPCmdHover,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPSignature',SLSPCmdSignature,@LSPCmdSignature,lEditorMenu,lSourceMenu);
  AddCommand(lCategory,'LSPRestart',SLSPCmdRestart,@LSPCmdRestart,lEditorMenu,lSourceMenu);
end;


procedure Register;

begin
  LSPController:=TLSPIDEController.Create(LazarusIDE.OwningComponent);
  RegisterCommands;
  RegisterOutlineWindow;
  RegisterIDEMsgQuickFix(TLSPQuickFix.Create);
  SourceEditorManagerIntf.RegisterCompletionPlugin(TLSPCompletionPlugin.Create(LSPController));
  LSPOptionsFrameID:=RegisterIDEOptionsEditor(GroupEnvironment,TLSPOptionsFrame,LSPOptionsFrameID)^.Index;
  LSPController.Init;
end;


end.
