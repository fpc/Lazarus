{
  Dockable IDE window showing the document symbols of the active editor as reported by its language server.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.outline;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, ComCtrls, Menus, LCLType, LazFileUtils,
  lsp.types, lsp.ide.controller, lsp.ide.strings;

Type

  { TLSPOutlineItem }

  // Position stored in a tree node
  TLSPOutlineItem = class
  public
    FileName : String;
    Pos : TLSPPosition;
  end;

  { TLSPOutlineForm }

  TLSPOutlineForm = class(TForm)
  private
    FTree : TTreeView;
    FPopup : TPopupMenu;
    FFileName : String;
    procedure DoSymbols(const aFileName : String; aSymbols : TLSPDocumentSymbolList);
    procedure DoTreeMouseUp(Sender : TObject; Button : TMouseButton; Shift : TShiftState; X, Y : Integer);
    procedure DoTreeKeyDown(Sender : TObject; var Key : Word; Shift : TShiftState);
    procedure DoTreeDeletion(Sender : TObject; Node : TTreeNode);
    procedure DoRefresh(Sender : TObject);
    procedure DoExpandAll(Sender : TObject);
    procedure DoCollapseAll(Sender : TObject);
    procedure AddMenuItem(const aCaption : String; aOnClick : TNotifyEvent);
    procedure AddSymbols(aParent : TTreeNode; aSymbols : TLSPDocumentSymbolList; const aFileName : String);
    function SameStructure(aNodes : TTreeNodes; aSymbols : TLSPDocumentSymbolList) : Boolean;
    procedure UpdatePositions(aNode : TTreeNode; aSymbols : TLSPDocumentSymbolList);
    procedure ShowMessageNode(const aText : String);
    procedure JumpToSelected;
  protected
    procedure DoShow; override;
    procedure DoHide; override;
  public
    constructor Create(aOwner : TComponent); override;
    destructor Destroy; override;
  end;

var
  LSPOutlineForm : TLSPOutlineForm = Nil;

// Return the tree node caption for a document symbol
function LSPSymbolCaption(aSymbol : TLSPDocumentSymbol) : String;

implementation

const
  SymbolKindNames : array[1..26] of String = (
    'file', 'module', 'namespace', 'package', 'class', 'method', 'property', 'field', 'constructor', 'enum',
    'interface', 'function', 'variable', 'constant', 'string', 'number', 'boolean', 'array', 'object', 'key',
    'null', 'enum member', 'struct', 'event', 'operator', 'type parameter');

function LSPSymbolCaption(aSymbol: TLSPDocumentSymbol): String;

begin
  Result:=aSymbol.Name;
  if (aSymbol.Kind>=Low(SymbolKindNames)) and (aSymbol.Kind<=High(SymbolKindNames)) then
    Result:=SymbolKindNames[aSymbol.Kind]+' '+Result;
  if aSymbol.Detail<>'' then
    Result:=Result+' : '+aSymbol.Detail;
end;


// Return the position to jump to for a symbol
function SymbolPos(aSymbol : TLSPDocumentSymbol) : TLSPPosition;

begin
  if aSymbol.URI='' then
    Result:=aSymbol.SelectionRange.StartPos
  else
    Result:=aSymbol.Range.StartPos;
end;


{ TLSPOutlineForm }

constructor TLSPOutlineForm.Create(aOwner: TComponent);

begin
  inherited CreateNew(aOwner);
  Caption:=SLSPOutlineCaption;
  Width:=300;
  Height:=500;
  FPopup:=TPopupMenu.Create(Self);
  AddMenuItem(SLSPOutlineRefresh,@DoRefresh);
  AddMenuItem(SLSPOutlineExpandAll,@DoExpandAll);
  AddMenuItem(SLSPOutlineCollapseAll,@DoCollapseAll);
  FTree:=TTreeView.Create(Self);
  FTree.Parent:=Self;
  FTree.Align:=alClient;
  FTree.ReadOnly:=True;
  FTree.HideSelection:=False;
  FTree.RowSelect:=True;
  FTree.PopupMenu:=FPopup;
  FTree.OnMouseUp:=@DoTreeMouseUp;
  FTree.OnKeyDown:=@DoTreeKeyDown;
  FTree.OnDeletion:=@DoTreeDeletion;
end;


destructor TLSPOutlineForm.Destroy;

begin
  if Assigned(LSPController) and (LSPController.OnSymbols=@DoSymbols) then
    LSPController.OnSymbols:=Nil;
  if LSPOutlineForm=Self then
    LSPOutlineForm:=Nil;
  inherited Destroy;
end;


procedure TLSPOutlineForm.AddMenuItem(const aCaption: String; aOnClick: TNotifyEvent);

var
  lItem : TMenuItem;

begin
  lItem:=TMenuItem.Create(FPopup);
  lItem.Caption:=aCaption;
  lItem.OnClick:=aOnClick;
  FPopup.Items.Add(lItem);
end;


procedure TLSPOutlineForm.DoShow;

begin
  inherited DoShow;
  if Assigned(LSPController) then
    begin
    LSPController.OnSymbols:=@DoSymbols;
    LSPController.RefreshSymbols;
    end;
end;


procedure TLSPOutlineForm.DoHide;

begin
  if Assigned(LSPController) and (LSPController.OnSymbols=@DoSymbols) then
    LSPController.OnSymbols:=Nil;
  inherited DoHide;
end;


procedure TLSPOutlineForm.ShowMessageNode(const aText: String);

begin
  FTree.Items.BeginUpdate;
  try
    FTree.Items.Clear;
    FTree.Items.Add(Nil,aText);
  finally
    FTree.Items.EndUpdate;
  end;
end;


procedure TLSPOutlineForm.AddSymbols(aParent: TTreeNode; aSymbols: TLSPDocumentSymbolList; const aFileName: String);

var
  I : Integer;
  lSymbol : TLSPDocumentSymbol;
  lItem : TLSPOutlineItem;
  lNode : TTreeNode;

begin
  For I:=0 to aSymbols.Count-1 do
    begin
    lSymbol:=aSymbols[I];
    lItem:=TLSPOutlineItem.Create;
    if lSymbol.URI<>'' then
      lItem.FileName:=LSPURIToFileName(lSymbol.URI)
    else
      lItem.FileName:=aFileName;
    lItem.Pos:=SymbolPos(lSymbol);
    lNode:=FTree.Items.AddChildObject(aParent,LSPSymbolCaption(lSymbol),lItem);
    AddSymbols(lNode,lSymbol.Children,aFileName);
    end;
end;


function TLSPOutlineForm.SameStructure(aNodes: TTreeNodes; aSymbols: TLSPDocumentSymbolList): Boolean;

  // True if the children of aNode have the captions of aList, recursively
  function Same(aNode : TTreeNode; aList : TLSPDocumentSymbolList) : Boolean;

  var
    I : Integer;

  begin
    Result:=False;
    For I:=0 to aList.Count-1 do
      begin
      if (aNode=Nil) or (aNode.Text<>LSPSymbolCaption(aList[I])) or (aNode.Data=Nil) then
        exit;
      if not Same(aNode.GetFirstChild,aList[I].Children) then
        exit;
      aNode:=aNode.GetNextSibling;
      end;
    Result:=aNode=Nil;
  end;

begin
  Result:=Same(aNodes.GetFirstNode,aSymbols);
end;


procedure TLSPOutlineForm.UpdatePositions(aNode: TTreeNode; aSymbols: TLSPDocumentSymbolList);

var
  I : Integer;

begin
  For I:=0 to aSymbols.Count-1 do
    begin
    TLSPOutlineItem(aNode.Data).Pos:=SymbolPos(aSymbols[I]);
    UpdatePositions(aNode.GetFirstChild,aSymbols[I].Children);
    aNode:=aNode.GetNextSibling;
    end;
end;


procedure TLSPOutlineForm.DoSymbols(const aFileName: String; aSymbols: TLSPDocumentSymbolList);

begin
  if aSymbols=Nil then
    begin
    FFileName:='';
    Caption:=SLSPOutlineCaption;
    ShowMessageNode(SLSPOutlineNoServer);
    exit;
    end;
  Caption:=SLSPOutlineCaption+' - '+ExtractFileName(aFileName);
  if aSymbols.Count=0 then
    begin
    FFileName:=aFileName;
    ShowMessageNode(SLSPOutlineNoSymbols);
    exit;
    end;
  if (CompareFilenames(FFileName,aFileName)=0) and SameStructure(FTree.Items,aSymbols) then
    begin
    UpdatePositions(FTree.Items.GetFirstNode,aSymbols);
    exit;
    end;
  FFileName:=aFileName;
  FTree.Items.BeginUpdate;
  try
    FTree.Items.Clear;
    AddSymbols(Nil,aSymbols,aFileName);
    FTree.FullExpand;
  finally
    FTree.Items.EndUpdate;
  end;
end;


procedure TLSPOutlineForm.DoTreeDeletion(Sender: TObject; Node: TTreeNode);

begin
  TObject(Node.Data).Free;
  Node.Data:=Nil;
end;


procedure TLSPOutlineForm.JumpToSelected;

var
  lItem : TLSPOutlineItem;

begin
  if (FTree.Selected=Nil) or (FTree.Selected.Data=Nil) or (LSPController=Nil) then
    exit;
  lItem:=TLSPOutlineItem(FTree.Selected.Data);
  LSPController.JumpToPosition(lItem.FileName,lItem.Pos);
end;


procedure TLSPOutlineForm.DoTreeMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);

begin
  if (Button=mbLeft) and (Shift*[ssShift,ssCtrl,ssAlt]=[]) and (FTree.GetHitTestInfoAt(X,Y)*[htOnItem,htOnLabel,htOnIcon]<>[]) then
    JumpToSelected;
end;


procedure TLSPOutlineForm.DoTreeKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);

begin
  if (Key=VK_RETURN) and (Shift=[]) then
    begin
    JumpToSelected;
    Key:=0;
    end;
end;


procedure TLSPOutlineForm.DoRefresh(Sender: TObject);

begin
  FFileName:='';
  if Assigned(LSPController) then
    LSPController.RefreshSymbols;
end;


procedure TLSPOutlineForm.DoExpandAll(Sender: TObject);

begin
  FTree.FullExpand;
end;


procedure TLSPOutlineForm.DoCollapseAll(Sender: TObject);

begin
  FTree.FullCollapse;
end;


end.
