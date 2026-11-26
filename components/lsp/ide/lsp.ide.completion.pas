{
  Source editor completion plugin filling the identifier completion box from a language server.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.completion;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Graphics, LCLType, SrcEditorIntf, lsp.types, lsp.ide.controller;

Type

  { TLSPCompletionPlugin }

  TLSPCompletionPlugin = class(TSourceEditorCompletionPlugin)
  private
    FEditor : TSourceEditorInterface;
    FServer : TLSPServerInstance;
    FItems : TLSPCompletionItemArray;
    FFiltered : TStringList;
    FPrefix : String;
    FSelected : Integer;
    procedure Filter(const aPrefix : String);
    function SelectedItem(out aItem : TLSPCompletionItem) : Boolean;
  public
    constructor Create(aOwner : TComponent); override;
    destructor Destroy; override;
    procedure Init(SrcEdit : TSourceEditorInterface; JumpToError : boolean; var Handled, Abort : boolean;
      var Prefix : string; var BoxX, BoxY : integer); override;
    function Collect(List : TStrings) : boolean; override;
    procedure Cancel; override;
    procedure Complete(var Value : string; SourceValue : string; var SourceStart, SourceEnd : TPoint;
      KeyChar : TUTF8Char; Shift : TShiftState); override;
    procedure IndexChanged(Position : integer); override;
    procedure PrefixChanged(const NewPrefix : string; var NewIndex : integer; var s : TStrings); override;
    procedure CompletePrefix(var Prefix : string); override;
    function HasCustomPaint : boolean; override;
    procedure PaintItem(const AKey : string; ACanvas : TCanvas; X, Y : integer; ItemSelected : boolean; Index : integer); override;
    function MeasureItem(const AKey : string; ACanvas : TCanvas; ItemSelected : boolean; Index : integer) : TPoint; override;
  end;

implementation

const
  CompletionTimeout = 2000;
  KindColumn = 'type parameter ';
  KindNames : array[1..25] of string = (
    'text','method','function','constructor','field','variable','class','interface','module','property',
    'unit','value','enum','keyword','snippet','color','file','reference','folder','enum member',
    'constant','struct','event','operator','type parameter');

// Return the display name of a CompletionItemKind
function KindName(aKind : Integer) : String;

begin
  if (aKind>=Low(KindNames)) and (aKind<=High(KindNames)) then
    Result:=KindNames[aKind]
  else
    Result:='';
end;


{ TLSPCompletionPlugin }

constructor TLSPCompletionPlugin.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FFiltered:=TStringList.Create;
end;


destructor TLSPCompletionPlugin.Destroy;

begin
  FreeAndNil(FFiltered);
  inherited Destroy;
end;


procedure TLSPCompletionPlugin.Filter(const aPrefix: String);

var
  I : Integer;
  lText,lPrefix : String;

begin
  FPrefix:=aPrefix;
  lPrefix:=LowerCase(Trim(aPrefix));
  FFiltered.Clear;
  For I:=0 to Length(FItems)-1 do
    begin
    lText:=FItems[I].FilterText;
    if lText='' then
      lText:=FItems[I].Caption;
    if (lPrefix='') or (Pos(lPrefix,LowerCase(Trim(lText)))=1) then
      FFiltered.AddObject(Trim(FItems[I].Caption),TObject(PtrInt(I)));
    end;
  FSelected:=0;
end;


function TLSPCompletionPlugin.SelectedItem(out aItem: TLSPCompletionItem): Boolean;

var
  lIdx : Integer;

begin
  Result:=(FSelected>=0) and (FSelected<FFiltered.Count);
  if not Result then
    exit;
  lIdx:=PtrInt(FFiltered.Objects[FSelected]);
  Result:=(lIdx>=0) and (lIdx<Length(FItems));
  if Result then
    aItem:=FItems[lIdx];
end;


procedure TLSPCompletionPlugin.Init(SrcEdit: TSourceEditorInterface; JumpToError: boolean; var Handled, Abort: boolean;
  var Prefix: string; var BoxX, BoxY: integer);

var
  lList : TLSPCompletionList;

begin
  if (LSPController=Nil) or not LSPController.HandlesEditor(SrcEdit) then
    exit;
  Handled:=True;
  FEditor:=SrcEdit;
  FItems:=[];
  if not LSPController.GetCompletionItems(SrcEdit,CompletionTimeout,lList,FServer) then
    begin
    Abort:=True;
    exit;
    end;
  FItems:=lList.Items;
  Filter(Prefix);
  if FFiltered.Count=0 then
    Abort:=True;
end;


function TLSPCompletionPlugin.Collect(List: TStrings): boolean;

begin
  List.Assign(FFiltered);
  Result:=True;
end;


procedure TLSPCompletionPlugin.Cancel;

begin
  FEditor:=Nil;
  FServer:=Nil;
  FItems:=[];
  FFiltered.Clear;
end;


procedure TLSPCompletionPlugin.Complete(var Value: string; SourceValue: string; var SourceStart, SourceEnd: TPoint;
  KeyChar: TUTF8Char; Shift: TShiftState);

var
  lItem : TLSPCompletionItem;
  lStart,lEnd : TPoint;

begin
  if not SelectedItem(lItem) then
    exit;
  Value:=lItem.TextToInsert;
  if lItem.HasTextEdit and Assigned(FEditor) and Assigned(FServer)
     and (lItem.TextEdit.Range.StartPos.Line=lItem.TextEdit.Range.EndPos.Line) then
    begin
    lStart:=LSPController.LSPToEditorPos(FServer,FEditor,lItem.TextEdit.Range.StartPos);
    lEnd:=LSPController.LSPToEditorPos(FServer,FEditor,lItem.TextEdit.Range.EndPos);
    if (lStart.Y=SourceStart.Y) and (lEnd.X>=SourceEnd.X) then
      begin
      SourceStart:=lStart;
      SourceEnd:=Point(lEnd.X,lEnd.Y);
      end;
    end;
end;


procedure TLSPCompletionPlugin.IndexChanged(Position: integer);

begin
  FSelected:=Position;
end;


procedure TLSPCompletionPlugin.PrefixChanged(const NewPrefix: string; var NewIndex: integer; var s: TStrings);

begin
  Filter(NewPrefix);
  NewIndex:=0;
  s.Assign(FFiltered);
end;


procedure TLSPCompletionPlugin.CompletePrefix(var Prefix: string);

var
  lCommon,lText : String;
  I,J : Integer;

begin
  if FFiltered.Count=0 then
    exit;
  lCommon:=FFiltered[0];
  For I:=1 to FFiltered.Count-1 do
    begin
    lText:=FFiltered[I];
    J:=0;
    While (J<Length(lCommon)) and (J<Length(lText)) and (lCommon[J+1]=lText[J+1]) do
      Inc(J);
    SetLength(lCommon,J);
    end;
  if Length(lCommon)>Length(Prefix) then
    Prefix:=lCommon;
  Filter(Prefix);
end;


function TLSPCompletionPlugin.HasCustomPaint: boolean;

begin
  Result:=True;
end;


procedure TLSPCompletionPlugin.PaintItem(const AKey: string; ACanvas: TCanvas; X, Y: integer; ItemSelected: boolean; Index: integer);

var
  lIdx,lX : Integer;
  lKind,lDetail : String;
  lColor : TColor;

begin
  lKind:='';
  lDetail:='';
  if (Index>=0) and (Index<FFiltered.Count) then
    begin
    lIdx:=PtrInt(FFiltered.Objects[Index]);
    if (lIdx>=0) and (lIdx<Length(FItems)) then
      begin
      lKind:=KindName(FItems[lIdx].Kind);
      lDetail:=FItems[lIdx].Detail;
      end;
    end;
  if ItemSelected then
    lColor:=clHighlightText
  else
    lColor:=clWindowText;
  ACanvas.Font.Color:=lColor;
  lX:=X+2;
  if lKind<>'' then
    begin
    if not ItemSelected then
      ACanvas.Font.Color:=clGrayText;
    ACanvas.TextOut(lX,Y,lKind);
    ACanvas.Font.Color:=lColor;
    end;
  Inc(lX,ACanvas.TextWidth(KindColumn));
  ACanvas.Font.Style:=[fsBold];
  ACanvas.TextOut(lX,Y,AKey);
  Inc(lX,ACanvas.TextWidth(AKey));
  ACanvas.Font.Style:=[];
  if lDetail<>'' then
    ACanvas.TextOut(lX+ACanvas.TextWidth('  '),Y,lDetail);
end;


function TLSPCompletionPlugin.MeasureItem(const AKey: string; ACanvas: TCanvas; ItemSelected: boolean; Index: integer): TPoint;

var
  lIdx : Integer;
  lDetail : String;

begin
  lDetail:='';
  if (Index>=0) and (Index<FFiltered.Count) then
    begin
    lIdx:=PtrInt(FFiltered.Objects[Index]);
    if (lIdx>=0) and (lIdx<Length(FItems)) then
      lDetail:=FItems[lIdx].Detail;
    end;
  ACanvas.Font.Style:=[fsBold];
  Result.X:=ACanvas.TextWidth(AKey);
  ACanvas.Font.Style:=[];
  Result.X:=Result.X+ACanvas.TextWidth(KindColumn+'  '+lDetail)+8;
  Result.Y:=ACanvas.TextHeight('Wg');
end;


end.
