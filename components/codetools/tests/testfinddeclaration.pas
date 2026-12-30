{
 Test with:
   ./testcodetools --suite=TTestFindDeclaration
   ./testcodetools --suite=TestFindDeclaration_Basic
   ./testcodetools --suite=TestFindDeclaration_ClassOf
   ./testcodetools --suite=TestFindDeclaration_With
   ./testcodetools --suite=TestFindDeclaration_NestedClasses
   ./testcodetools --suite=TestFindDeclaration_ClassHelper
   ./testcodetools --suite=TestFindDeclaration_TypeHelper
   ./testcodetools --suite=TestFindDeclaration_ObjCClass
   ./testcodetools --suite=TestFindDeclaration_ObjCCategory
   ./testcodetools --suite=TestFindDeclaration_Generics
   ./testcodetools --suite=TestFindDeclaration_FileAtCursor
   ./testcodetools --suite=TestFindDeclaration_InComment
   ./testcodetools --suite=TestFindReferences_InComment
   ./testcodetools --suite=TestFindDeclarationPathAt_Basic
   ./testcodetools --suite=TestFindDeclarationPathAt_Generics
   ./testcodetools --suite=TestFindDeclarationPathAt_UnitPrefix
   ./testcodetools --suite=TestFindDeclarationPathAt_Flags

 FPC tests:
   ./testcodetools --suite=TestFindDeclaration_FPCTests
   ./testcodetools --suite=TestFindDeclaration_FPCTests --filemask=t*.pp
   ./testcodetools --suite=TestFindDeclaration_FPCTests --filemask=tchlp41.pp
 Laz tests:
   ./testcodetools --suite=TestFindDeclaration_LazTests
   ./testcodetools --suite=TestFindDeclaration_LazTests --filemask=t*.pp
   ./testcodetools --suite=TestFindDeclaration_LazTests --filemask=tdefaultproperty1.pp
}

(* Expectation in test-files

  {%identcomplincludekeywords:on}
    Enables CodeToolBoss.IdentComplIncludeKeywords

  {SELECT:TESTS=TEST(|TEST)*}
    Each "{" comment starting with a..z is a test instruction, or a list of test instructions separated by |

  SELECT can be one of the following tests:

    {completion:TESTS}
      TEST=([+-]POS=)?ENTRY(;ENTRY)*
      Tests: CodeToolBoss.GatherIdentifiers

      Each TEST can start with an optional POS (integer positive/negative)
      The POS specifies the relative source-pos from the start of the identifier before the comment.
      ("start of the identifier": identifier does NOT include any "&" for this pos)

      Each ENTRY can start with a ! to test for a non-present completion

    {declaration:TEST
     declaration!:TEST
       TEST=[unitname/]nested.declaration.path[:linenumber]
      Tests: CodeToolBoss.FindDeclaration
      Also runs {completion:*} unless followed by !

    {guesstype:
      Tests: CodeToolBoss.GuessTypeOfIdentifier

    {vartype:
      Tests: CodeToolBoss.CompletCode - what will be inserted for a new var

    {anytype:
      Tests: guesstype and vartype / both for the same expectation

    {findrefs:XYLIST
      XYLIST=x,y;x,y;...
      Tests: CodeToolBoss.FindReferences

      An exact list of all the location that codetool will find.
      if XYLIST starts with "C," then comments are searched too.

    {#ID} {#=ID} {#/ID}
    {@ID} {@!ID}
    Test FindDeclaration:
      FindDeclaration for the identifier in front of {@ID} should return the
      identifier in front of {#ID}
      - For each ID there must be exactly ONE {#ID}
      - For each ID there can be many {@ID}
      @! This is declared by something else. FindDeclaratin must return a location different to ID
         Can be used to ensure FindRefs is not returning a location
      #= For *FindRefs*: All find-results are marked with {@}.
         If any unmarked location is found then this is an error.
      #/ Ignore this marker and references to it. Alternative with exact spaces: { TODO: #ID}

*)
unit TestFindDeclaration;

{$i runtestscodetools.inc}

{off $define VerboseFindDeclarationTests}

interface

uses
  Classes, SysUtils, StrUtils, contnrs,
  // FPCUnit
  TestRegistry,
  // LazUtils
  LazLoggerBase, LazFileUtils,
  // CodeTools
  CodeToolManager, ExprEval, CodeCache, BasicCodeTools, FileProcs,
  CustomCodeTool, CodeTree, FindDeclarationTool, KeywordFuncLists,
  IdentCompletionTool, DefineTemplates, DirectoryCacher, CTUnitGraph, SourceLog,
  // (project)
  TestPascalParser, TestGlobals;

const
  MarkDecl = '#'; // a declaration, must be unique
  MarkRef = '@'; // a reference to a declaration
  fmparam = '--filemask=';

type

  { TFDMarker }

  TFDMarker = class
  public
    Name: string;
    Kind: char;
    NameStartPos, NameEndPos: integer; // identifier in front of comment
    CleanPos: integer; // comment end
    InvMarker, ExactMarker: boolean; // Has a declaration somewhere else / MUST NOT return ID as declaration
    RefPosList, RefPosList2: TStringList;
    destructor Destroy; override;
    procedure AddRefPos(x,y: integer);
    procedure StartRefPosTest;
    procedure EndRefPosTest;
    function RefPosCount: integer;
    function MarkRefPosAsFound(x,y: integer): boolean;
    function NotFoundRefPosCount: integer;
    function NotFoundRefPos(Idx: Integer): String;
  end;

  { TCustomTestFindDeclaration }

  TCustomTestFindDeclaration = class(TCustomTestPascalParser)
  private
    FMainCode: TCodeBuffer;
    FMarkers: TObjectList;// list of TFDMarker
    FMainTool: TCodeTool;
    FTestBufferAdded: string;
    FTestBufferAddedPos: integer;
    function GetMarkers(Index: integer): TFDMarker;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    function MarkerCount: integer;
    property Markers[Index: integer]: TFDMarker read GetMarkers;
    function AddMarker(const aName: string; Kind: char; CleanPos: integer;
      NameStartPos, NameEndPos: integer;
      InvMarker: boolean = False;
      ExactMarker: boolean = False
      ): TFDMarker;
    function IndexOfMarker(const aName: string; Kind: char): integer;
    procedure ParseSimpleMarkers(aCode: TCodeBuffer);
    function FindMarker(const aName: string; Kind: char): TFDMarker;
    procedure CheckReferenceMarkers;
    procedure OnBufferChanged(Sender: TSourceLog; SrcLogEntry: TSourceLogEntry);
    function NodeAsPath(Tool: TFindDeclarationTool; Node: TCodeTreeNode): string;
    procedure CheckDeclarationPath(const MarkerName, aPath, ExpectedPath: string;
      Flags: TFindSmartFlags = []; ExpectedDesc: TCodeTreeNodeDesc = ctnNone;
      ExpectedGenParams: integer = -1);
    procedure CheckFindDeclarationInComment(const SearchText: string;
      IdentOffset: integer; const ExpectedPath: string;
      Flags: TFindSmartFlags = DefaultFindSmartFlags+[fsfSearchInComments]);
    procedure FindDeclarations(Filename: string; ExpandFile: boolean = true);
    procedure FindDeclarations(aCode: TCodeBuffer);
    procedure TestFiles(Directory: string; ADefaultFileMask: String = '');
    property MainCode: TCodeBuffer read FMainCode;
    property MainTool: TCodeTool read FMainTool;
  end;

  { TTestFindDeclaration }

  TTestFindDeclaration = class(TCustomTestFindDeclaration)
  published
    procedure TestFindDeclaration_Program;
    procedure TestFindDeclaration_Basic;
    procedure TestFindDeclaration_UnitIntfBeforeImplUses;
    // todo: test impl uses unit name hides unit intf identifier
    procedure TestFindDeclaration_Proc_BaseTypes;
    procedure TestFindDeclaration_ProcNested;
    procedure TestFindDeclaration_ExceptOnDotted;
    procedure TestFindDeclaration_DereferencedProperty;

    // function Result variable
    procedure TestFindDeclaration_ResultType;
    procedure TestFindDeclaration_ResultField;
    procedure TestFindDeclaration_ResultLocalVar;
    procedure TestFindDeclaration_With;
    procedure TestFindDeclaration_WithResult; // todo
    procedure TestFindDeclaration_DelphiNoImplResultType; // todo

    // method Self variable
    procedure TestFindDeclaration_WithSelfFPC;
    procedure TestFindDeclaration_WithSelfDelphi; // todo

    procedure TestFindDeclaration_ClassOf;

    // nested classes
    procedure TestFindDeclaration_NestedClass_Dot;
    procedure TestFindDeclaration_NestedClasses;
    procedure TestFindDeclaration_NestedAliasClass;
    procedure TestFindDeclaration_NestedClassAsAncestor;

    // helpers
    procedure TestFindDeclaration_ClassHelper;
    procedure TestFindDeclaration_TypeHelper;

    procedure TestFindDeclaration_Proc_ArgSet;
    procedure TestFindDeclaration_ForIn;
    procedure TestFindDeclaration_FileAtCursor;
    procedure TestFindDeclaration_Arrays;
    procedure TestFindDeclaration_ArrayMultiDimDot;
    procedure TestFindDeclaration_GuessType;
    procedure TestFindDeclaration_GuessType_Set;
    procedure TestFindDeclaration_GuessType_ShiftOperators;
    procedure TestFindDeclaration_GuessType_ShiftOperatorsDelphi;
    procedure TestFindDeclaration_NameOf;
    procedure TestFindDeclaration_IsConstValue;
    procedure TestFindDeclaration_IsNot;
    procedure TestFindDeclaration_IsNotDelphi;
    procedure TestFindDeclaration_NotIn;
    procedure TestFindDeclaration_IfExpr;
    procedure TestFindDeclaration_CaseExpr;
    procedure TestFindDeclaration_TryExpr;
    procedure TestFindDeclaration_TypeOf_Var;
    procedure TestFindDeclaration_TypeOf_AliasAndTypeAlias;
    procedure TestFindDeclaration_TypeOf_Derived;
    procedure TestFindDeclaration_TypeOf_ArgResultProperty;
    procedure TestFindDeclaration_TypeOf_Const;
    procedure TestFindDeclaration_TypeOf_FuncResult;
    procedure TestFindDeclaration_TypeOf_PostfixOperand;
    procedure TestFindDeclaration_TypeOf_TypeCast;
    procedure TestFindDeclaration_TypeOf_TypeCastParenthesized;
    procedure TestFindDeclaration_RecordComposition;
    procedure TestFindDeclaration_ConstRecordNested;
    procedure TestFindDeclaration_Attributes;
    procedure TestFindDeclaration_BracketOpen;
    procedure TestFindDeclaration_AnonymProc;
    procedure TestFindDeclaration_AnonymProc_ExprDot;
    procedure TestFindDeclaration_VarArgsOfType;
    procedure TestFindDeclaration_ProcRef;
    procedure TestFindDeclaration_PointerForwardVsUses;
    procedure TestFindDeclaration_AutoDeref;
    procedure TestFindDeclaration_Variant;
    procedure TestFindDeclaration_InComment;
    procedure TestFindReferences_InComment;
    procedure TestFindDeclaration_InlineVar_Scope;
    procedure TestFindDeclaration_InlineVar_InferredType;
    procedure TestFindDeclaration_InlineVar_For;
    procedure TestFindDeclaration_InlineVar_ForIn;
    procedure TestFindDeclaration_InlineVar_ForIn_Operator;
    procedure TestFindDeclaration_InlineVar_ForIn_Generic;
    procedure TestFindDeclaration_InlineVar_ArrayConstructor;
    procedure TestFindDeclaration_InlineVar_SmartHint;
    procedure TestFindReferences_InlineVar;
    procedure TestFindDeclaration_InlineConst_Scope;
    procedure TestFindDeclaration_InlineConst_InferredType;
    procedure TestFindReferences_InlineConst;

    // darwin objc
    procedure TestFindDeclaration_ObjCClass;
    procedure TestFindDeclaration_ObjCCategory;
    procedure TestFindDeclaration_CBlocks;

    // find overloads
    procedure TestFindDeclaration_Overloads;

    // generics
    procedure TestFindDeclaration_GenericFunction;
    procedure TestFindDeclaration_Generics_Enumerator;
    procedure TestFindDeclaration_Generics;
    procedure TestFindDeclaration_Generics_GuessType;
    procedure TestFindDeclaration_Generics_GuessType2;
    procedure TestFindDeclaration_Generics_FindDeclaration;
    procedure TestFindDeclaration_GenericsObjFpc_ClassAncestor;
    procedure TestFindDeclaration_GenericsDelphi_InterfaceAncestor;
    procedure TestFindDeclaration_GenericsDelphi_FuncParam;
    procedure TestFindDeclaration_GenericsDelphi_PublicProcType;
    procedure TestFindDeclaration_GenericsDelphi_MultiGenParams;
    procedure TestFindDeclaration_GenericsDelphi_MethodConstraints;
    procedure TestFindDeclaration_GenericsDelphi_WithGenMethod;
    procedure TestFindDeclaration_GenericsObjFpc_WithGenMethod;

    // FindDeclarationPathAt
    procedure TestFindDeclarationPathAt_Basic;
    procedure TestFindDeclarationPathAt_Generics;
    procedure TestFindDeclarationPathAt_UnitPrefix;
    procedure TestFindDeclarationPathAt_Flags;

    // Context-based-keyword identifiers
    procedure TestFindDeclaration_ContextBasedKeywordIdentifier;
    
    // ampersands
    procedure TestFindDeclaration_Ampersand;
    procedure TestFindDeclaration_Ampersand_UnitName;
    procedure TestFindDeclaration_AmpersandArray;

    // unit/include search
    procedure TestFindDeclaration_UnitSearch_CurrentDir;
    procedure TestFindDeclaration_UnitSearch_StarStar;
    procedure TestFindDeclaration_IncludeSearch_MixedLowerUpper;
    procedure TestFindDeclaration_IncludeSearch_FirstUnitDir;
    procedure TestFindDeclaration_IncludeSearch_DefaultExt;
    procedure TestFindDeclaration_IncludeSearch_FileWithPath;
    procedure TestFindDeclaration_IncludeSearch_DirectiveWithPath;
    procedure TestFindDeclaration_IncludeSearch_Quotes;
    procedure TestFindDeclaration_IncludeSearch_StarStar;
    procedure TestFindDeclaration_FindFPCSrcNameSpacedUnits;

    // unit namespaces and dotted unitnames
    procedure TestFindDeclaration_NS_Program;
    procedure TestFindDeclaration_NS_ProgLocalVsUses;
    procedure TestFindDeclaration_NS_UnitIntfVsUses;
    procedure TestFindDeclaration_NS_UnitImplVsIntfUses;
    procedure TestFindDeclaration_NS_UnitImplVsImplUses;
    procedure TestDirectoyCache_NS_FN_DottedUses;
    procedure TestFindDeclaration_NS_FN_DottedUses;
    procedure TestFindDeclaration_NS_MultiDottedUses;
    procedure TestFindDeclaration_NS_MultiDottedPrg;
    procedure TestFindDeclaration_NS_UsesClause;
    procedure TestGatherIdentifier_NS_MultiDottedUses;

    // directives
    procedure TestFindDeclaration_Directive_OperatorIn;

    // test all files in directories:
    procedure TestFindDeclaration_FPCTests;
    procedure TestFindDeclaration_LazTests;
    procedure TestFindDeclaration_LazTestsBugs;
  end;

implementation

{ TFDMarker }

destructor TFDMarker.Destroy;
begin
  inherited Destroy;
  RefPosList.Free;
  RefPosList2.Free;
end;

procedure TFDMarker.AddRefPos(x, y: integer);
begin
  if RefPosList = nil then
    RefPosList := TStringList.Create;
  RefPosList.Add(Format('%d,%d', [Y, X]));
end;

procedure TFDMarker.StartRefPosTest;
begin
  RefPosList2.Free;
  RefPosList2 := TStringList.Create;
  if RefPosList <> nil then
    RefPosList2.Assign(RefPosList);
  RefPosList2.Sorted := True;
end;

procedure TFDMarker.EndRefPosTest;
begin
  while (RefPosList2.Count > 0) and (RefPosList2[0][1] = '-') do
    RefPosList2.Delete(0); // remove InvMarker entries
end;

function TFDMarker.MarkRefPosAsFound(x, y: integer): boolean;
var
  i: Integer;
begin
  i := RefPosList2.IndexOf(Format('%d,%d', [Y, X]));
  Result := i >= 0;
  if Result then
    RefPosList2.Delete(i);
end;

function TFDMarker.NotFoundRefPosCount: integer;
begin
  Result := RefPosList2.Count;
end;

function TFDMarker.NotFoundRefPos(Idx: Integer): String;
begin
  Result := RefPosList2[Idx];
end;

function TFDMarker.RefPosCount: integer;
begin
  Result := 0;
  if RefPosList <> nil then
    Result := RefPosList.Count;
end;

{ TCustomTestFindDeclaration }

procedure TCustomTestFindDeclaration.CheckReferenceMarkers;
var
  i, FoundTopLine, FoundCleanPos, BlockTopLine, BlockBottomLine, j: Integer;
  Marker, DeclMarker: TFDMarker;
  CursorPos, FoundCursorPos: TCodeXYPosition;
  FoundTool: TFindDeclarationTool;
  ListOfPCodeXYPosition: TFPList;
  Cache: TFindIdentifierReferenceCache;
  s:string;
begin
  for i:=0 to MarkerCount-1 do begin
    Marker:=Markers[i];
    if Marker.Kind=MarkRef then begin
      DeclMarker:=FindMarker(Marker.Name,MarkDecl);
      if (DeclMarker=nil) or (DeclMarker.NameStartPos = -1) then
        Fail('ref has no decl marker. ref "'+Marker.Name+'" at '+MainTool.CleanPosToStr(Marker.CleanPos));
      if (DeclMarker.NameStartPos < 0) then
        continue;
      if not MainTool.CleanPosToCaret(Marker.NameStartPos,CursorPos) then
        Fail('failed CleanPosToCaret. ref "'+Marker.Name+'"');

      // test FindDeclaration
      if not CodeToolBoss.FindDeclaration(CursorPos.Code,CursorPos.X,CursorPos.Y,
        FoundCursorPos.Code,FoundCursorPos.X,FoundCursorPos.Y,FoundTopLine,
        BlockTopLine,BlockBottomLine)
      then begin
        WriteSource(CursorPos);
        Fail('find declaration failed at '+MainTool.CleanPosToStr(Marker.NameStartPos,true)+': '+CodeToolBoss.ErrorMessage);
      end else begin
        FoundTool:=CodeToolBoss.GetCodeToolForSource(FoundCursorPos.Code,true,true) as TFindDeclarationTool;
        if FoundTool<>MainTool then begin
          WriteSource(CursorPos);
          Fail('find declaration at '+MainTool.CleanPosToStr(Marker.NameStartPos,true)
            +' returned wrong tool "'+FoundTool.MainFilename+'" instead of "'+MainTool.MainFilename+'"');
        end;
        MainTool.CaretToCleanPos(FoundCursorPos,FoundCleanPos);
        if (FoundCleanPos<DeclMarker.NameStartPos)
        or (FoundCleanPos>DeclMarker.NameEndPos) then begin
          WriteSource(CursorPos);
          Fail('find declaration at '+MainTool.CleanPosToStr(Marker.NameStartPos,true)
            +' returned wrong position "'+MainTool.CleanPosToStr(FoundCleanPos)+'"'
            +' instead of "'+MainTool.CleanPosToStr(DeclMarker.NameStartPos)+'"');
        end;
      end;
    end
    else
    if (Marker.Kind=MarkDecl) and (Marker.NameStartPos >= 0) then begin
      ListOfPCodeXYPosition:=nil;
      Cache:=nil;
      MainTool.CleanPosToCaret(Marker.NameStartPos,CursorPos);
      if not CodeToolBoss.FindReferences(
        FMainCode,CursorPos.X,CursorPos.Y,
        FMainCode{TODO: iterate multiple files}, True {SkipComments},
        ListOfPCodeXYPosition, Cache)
      then
        AssertTrue('FindReferences failed at '+MainTool.CleanPosToStr(Marker.NameStartPos,true)+format(' %d / %d,%d', [Marker.NameStartPos, CursorPos.X,CursorPos.Y]), False);


      Marker.StartRefPosTest;
      if ListOfPCodeXYPosition <> nil then begin
        for j:=0 to ListOfPCodeXYPosition.Count-1 do begin
          if not Marker.MarkRefPosAsFound(PCodeXYPosition(ListOfPCodeXYPosition[j])^.X, PCodeXYPosition(ListOfPCodeXYPosition[j])^.Y) then begin
            if Marker.ExactMarker then begin
              WriteSource(CursorPos);
              Fail('FindRefs: Returned unknown position. Bad ref at '+MainTool.CleanPosToStr(Marker.CleanPos, True)+' '+format('%d,%d',[CursorPos.X,CursorPos.Y])+' for marker "'+Marker.Name+'"');
            end;
          end;
          if Marker.MarkRefPosAsFound(-PCodeXYPosition(ListOfPCodeXYPosition[j])^.X, -PCodeXYPosition(ListOfPCodeXYPosition[j])^.Y) then begin
            WriteSource(CursorPos);
            Fail('FindRefs: Returned position explicitly excluded from refs. Bad ref at '+MainTool.CleanPosToStr(Marker.CleanPos, True)+' '+format('%d,%d',[CursorPos.X,CursorPos.Y])+' for marker "'+Marker.Name+'"');
          end;
        end;
      end;
      Marker.EndRefPosTest;
      if Marker.NotFoundRefPosCount > 0 then begin
        WriteSource(CursorPos);
        s := '';
        for j := 0 to Marker.NotFoundRefPosCount-1 do
          s := s + ' / ' + Marker.NotFoundRefPos(j);
        Fail('FindRefs: Did not find ref at '+MainTool.CleanPosToStr(Marker.CleanPos, True)+' '+format('%d,%d',[CursorPos.X,CursorPos.Y])+' for marker '+s);
      end;

      if ListOfPCodeXYPosition <> nil then
        CodeToolBoss.FreeListOfPCodeXYPosition(ListOfPCodeXYPosition);
      Cache.Free;
    end;
  end;
end;

procedure TCustomTestFindDeclaration.FindDeclarations(Filename: string;
  ExpandFile: boolean);
var
  aCode: TCodeBuffer;
begin
  if ExpandFile then
    Filename:=TrimAndExpandFilename(Filename);
  {$IFDEF VerboseFindDeclarationTests}
  debugln(['TTestFindDeclaration.FindDeclarations File=',Filename]);
  {$ENDIF}
  aCode:=CodeToolBoss.LoadFile(Filename,true,false);
  if aCode=nil then
    raise Exception.Create('unable to load '+Filename);
  FindDeclarations(aCode);
end;

type
TFindDeclarationToolHelper = class helper for TFindDeclarationTool
    procedure ClearNodeCaches;
  end;
procedure TFindDeclarationToolHelper.ClearNodeCaches;
begin
  inherited ClearNodeCaches;
end;

procedure TCustomTestFindDeclaration.OnBufferChanged(Sender: TSourceLog;
  SrcLogEntry: TSourceLogEntry);
var
  s: String;
begin
  if SrcLogEntry = nil then begin
    writeln('NO LOG');
    exit;
  end;

  case SrcLogEntry.Operation of
    sleoInsert:
      begin
        FTestBufferAddedPos := SrcLogEntry.Position;
        s := Trim(SrcLogEntry.Txt);
        if (Length(s) >= 3) and
           (StrLIComp(pchar(s), pchar('var'), 3) = 0) and
           ( (Length(s) = 3) or (s[4] in [#9..#32]) )
        then
          Delete(s,1,4);
        s := Trim(s);
        if FTestBufferAdded <> '' then
          s := ' ' + s;
        FTestBufferAdded := FTestBufferAdded + s;
      end;
    sleoDelete: ;
    sleoMove: ;
  end;

end;

function TCustomTestFindDeclaration.NodeAsPath(Tool: TFindDeclarationTool;
  Node: TCodeTreeNode): string;

  procedure PrependPath(Prefix: string; var Path: string);
  begin
    if Path<>'' then Path:='.'+Path;
    Path:=Prefix+Path;
  end;

var
  aName: String;
begin
  Result:='';
  while Node<>nil do begin
    case Node.Desc of
    ctnTypeDefinition,ctnVarDefinition,ctnConstDefinition,ctnGenericParameter:
      PrependPath(GetIdentifier(@Tool.Src[Node.StartPos]),Result);
    ctnGenericType:
      PrependPath(GetIdentifier(@Tool.Src[Node.FirstChild.StartPos]),Result);
    ctnInterface,ctnUnit,ctnSrcName:
      PrependPath(Tool.GetSourceName(false),Result);
    ctnProcedure:
      begin
      aName:=Tool.ExtractProcName(Node,[]);
      if aName='' then
        aName:='$ano';
      PrependPath(aName,Result);
      end;
    ctnProperty:
      PrependPath(Tool.ExtractPropName(Node,false),Result);
    ctnUseUnit:
      PrependPath(Tool.ExtractUsedUnitName(Node),Result);
    ctnUseUnitNamespace,ctnUseUnitClearName:
      begin
        PrependPath(GetIdentifier(@Tool.Src[Node.StartPos]),Result);
        if Node.PriorBrother<>nil then begin
          Node:=Node.PriorBrother;
          continue;
        end else begin
          PrependPath(Tool.GetSourceName(false),Result); // prepend src name to distinguish uses from unit
          break;
        end;
      end;
    //else debugln(['NodeAsPath ',Node.DescAsString]);
    end;
    Node:=Node.Parent;
  end;
  //debugln(['NodeAsPath ',Result]);
end;

procedure TCustomTestFindDeclaration.CheckDeclarationPath(const MarkerName,
  aPath, ExpectedPath: string; Flags: TFindSmartFlags;
  ExpectedDesc: TCodeTreeNodeDesc; ExpectedGenParams: integer);
// Test TFindDeclarationTool.FindDeclarationPathAt.
// The search starts at the node of the marker {#MarkerName}.
// An empty ExpectedPath means: expect CleanFindContext.
// ExpectedDesc<>ctnNone additionally checks the node type, needed where
// NodeAsPath is ambiguous, e.g. for enum values.
// ExpectedGenParams>=0 additionally checks the number of generic parameters,
// needed because NodeAsPath does not show them.
// Note: call ParseSimpleMarkers before.
var
  Marker: TFDMarker;
  StartNode: TCodeTreeNode;
  Context: TFindContext;
  FoundPath: String;
  i: integer;
begin
  Marker:=FindMarker(MarkerName,'#');
  if Marker=nil then begin
    WriteSource(1,MainTool);
    Fail('Marker {'+MarkDecl+MarkerName+'} missing');
  end;
  StartNode:=MainTool.BuildSubTreeAndFindDeepestNodeAtPos(Marker.CleanPos,true);
  Context:=MainTool.FindDeclarationPathAt(StartNode,aPath,Flags);
  if Context.Node=nil then
    FoundPath:=''
  else
    FoundPath:=NodeAsPath(Context.Tool,Context.Node);
  if LowerCase(FoundPath)<>LowerCase(ExpectedPath) then begin
    WriteSource(Marker.CleanPos,MainTool);
    Fail('FindDeclarationPathAt at '+MainTool.CleanPosToStr(Marker.CleanPos,true)
      +' Path="'+aPath+'" expected "'+ExpectedPath+'", but found "'+FoundPath+'"');
  end;
  if (ExpectedDesc<>ctnNone) and (Context.Node<>nil)
  and (Context.Node.Desc<>ExpectedDesc) then begin
    WriteSource(Marker.CleanPos,MainTool);
    Fail('FindDeclarationPathAt at '+MainTool.CleanPosToStr(Marker.CleanPos,true)
      +' Path="'+aPath+'" expected node '+NodeDescriptionAsString(ExpectedDesc)
      +', but found '+Context.Node.DescAsString);
  end;
  if (ExpectedGenParams>=0) and (Context.Node<>nil) then begin
    i:=Context.Tool.GetNodeGenericParamCount(Context.Node);
    if i<>ExpectedGenParams then begin
      WriteSource(Marker.CleanPos,MainTool);
      Fail('FindDeclarationPathAt at '+MainTool.CleanPosToStr(Marker.CleanPos,true)
        +' Path="'+aPath+'" expected '+IntToStr(ExpectedGenParams)
        +' generic parameters, but found '+IntToStr(i));
    end;
  end;
end;

procedure TCustomTestFindDeclaration.CheckFindDeclarationInComment(
  const SearchText: string; IdentOffset: integer; const ExpectedPath: string;
  Flags: TFindSmartFlags);
// Test CodeToolBoss.FindDeclaration at an identifier in a comment or in
// disabled code, which can not be marked with the {declaration:} markers.
// SearchText must be unique in Code, the cursor is placed at
// SearchText start + IdentOffset.
// An empty ExpectedPath means: expect failure.
var
  Src, FoundPath: String;
  p, X, Y, NewX, NewY, NewTopLine, BlockTopLine, BlockBottomLine,
    FoundCleanPos: Integer;
  NewCode: TCodeBuffer;
  FoundTool: TFindDeclarationTool;
  FoundNode: TCodeTreeNode;
begin
  Src:=Code.Source;
  p:=Pos(SearchText,Src);
  if p<1 then
    Fail('CheckFindDeclarationInComment missing "'+SearchText+'"');
  if PosEx(SearchText,Src,p+1)>0 then
    Fail('CheckFindDeclarationInComment not unique "'+SearchText+'"');
  Code.AbsoluteToLineCol(p+IdentOffset,Y,X);
  FoundPath:='';
  if CodeToolBoss.FindDeclaration(Code,X,Y,NewCode,NewX,NewY,NewTopLine,
    BlockTopLine,BlockBottomLine,Flags)
  then begin
    FoundTool:=CodeToolBoss.GetCodeToolForSource(NewCode,true,true) as TFindDeclarationTool;
    FoundTool.CaretToCleanPos(CodeXYPosition(NewX,NewY,NewCode),FoundCleanPos);
    FoundNode:=FoundTool.FindDeepestNodeAtPos(FoundCleanPos,true);
    FoundPath:=NodeAsPath(FoundTool,FoundNode);
  end;
  if LowerCase(FoundPath)<>LowerCase(ExpectedPath) then begin
    WriteSource(CodeXYPosition(X,Y,Code));
    Fail('FindDeclaration at '+IntToStr(Y)+','+IntToStr(X)
      +' "'+copy(Src,p,IdentOffset)+'|'+copy(Src,p+IdentOffset,length(SearchText)-IdentOffset)+'"'
      +' expected "'+ExpectedPath+'", but found "'+FoundPath+'"'
      +' Error="'+CodeToolBoss.ErrorMessage+'"');
  end;
end;

procedure TCustomTestFindDeclaration.FindDeclarations(aCode: TCodeBuffer);
var
  CommentP: Integer;
  p, aTop: Integer;
  Src, ExpectedPath, FoundPath: String;
  PathPos: Integer;
  CursorPos, FoundCursorPos, AmdPos: TCodeXYPosition;
  FoundTopLine: integer;
  FoundTool: TFindDeclarationTool;
  FoundCleanPos: Integer;
  FoundNode: TCodeTreeNode;
  NameStartPos, i, j, l, el, IdentifierStartPos, IdentifierEndPos,
    BlockTopLine, BlockBottomLine, CommentEnd, StartOffs, TestLoop, CommentEnd2: Integer;
  Marker, ExpectedType, NewType, ExpectedCompletion, ExpectedTerm,
    ExpectedCompletionPart, ExpectedTermPart, ExpectedTermPartEx, s: String;
  k:char;
  IdentItem: TIdentifierListItem;
  ItsAKeyword, IsSubIdentifier, ExpInvert, ExpComment, InvMarker, ExactMarker,
    DoCheckNode, SameIdent: boolean;
  ExistingDefinition: TFindContext;
  ListOfPFindContext: TFPList;
  NewExprType: TExpressionType;
  ListOfPCodeXYPosition: TFPList;
  Cache: TFindIdentifierReferenceCache;
  SearchFlags: TFindRefsFlags;

  function TestCompleteCode: String;
  var
    NewCode: TCodeBuffer;
    NewX, NewY, NewTL, NewBlock, NewBL, i, i2: integer;
    CurSrc: String;
  begin
    Result := '';
    FTestBufferAdded := '';
    FTestBufferAddedPos := -1;
    CurSrc := CursorPos.Code.Source;
    CursorPos.Code.AddChangeHook(@OnBufferChanged);
    CodeToolBoss.CompleteCode(CursorPos.Code, CursorPos.X, CursorPos.Y,
      1, NewCode, NewX, NewY, NewTL, NewBlock, NewBL, False);
    CursorPos.Code.RemoveChangeHook(@OnBufferChanged);
    Result := FTestBufferAdded;
    i := pos(':', Result);
    if i > 0 then begin
      delete(Result, 1,i);
      Result := trim(Result);
    end;
    if (Result<>'') and (Result[Length(Result)] = ';') then
      Delete(Result, Length(Result), 1);

    if (Result <> '') and (Result[1] = ',') and (FTestBufferAddedPos > 0) then begin
      // inserted into existing declaration for the same type
      Result := '';
      i := PosEx(':', NewCode.Source, FTestBufferAddedPos);
      i2 := PosEx('{', NewCode.Source, FTestBufferAddedPos);
      while (i2 > 0) and (i2 < i) do begin
        i := PosEx(':', NewCode.Source, i2);
        i2 := PosEx('{', NewCode.Source, FTestBufferAddedPos);
      end;

      if i > 0 then begin
        i2 := PosEx(';', NewCode.Source, i);
        if i2 > 0 then
          Result := trim(copy(NewCode.Source, i+1, i2-i-1));
      end;
    end;

    CursorPos.Code.Source := CurSrc;
  end;

begin
  FMainCode:=aCode;
  DoParseModule(MainCode,FMainTool);

  DoCheckNode := pos('{%skipnodechecks}', FMainTool.Src) < 1;
  if DoCheckNode then CheckNodeTree('StartA: '+FMainTool.Scanner.MainFilename, FMainTool, Self);
  Src:=MainTool.Src;
  FMarkers.Clear;

  CodeToolBoss.IdentComplIncludeKeywords := False;
  if pos('{%identcomplincludekeywords:on}', LowerCase(Src)) > 0 then
    CodeToolBoss.IdentComplIncludeKeywords := True;

  for TestLoop := 0 to 2 do begin
    // Pass 1: Eval with cache from previous run
    CommentP:=1;
    CommentEnd:=1;
    CommentEnd2:=1;
    IdentifierStartPos := 0;
    while CommentP<length(Src) do begin
      if TestLoop = 2 then begin  // Pass 2: Eval each test, with an empty cache
        CodeToolBoss.CurCodeTool.ClearNodeCaches;
        MainTool.ClearNodeCaches;
      end;

      CommentP:=FindNextComment(Src,CommentEnd2);
      if CommentP>length(Src) then break;
      p:=CommentP;

      while (CommentEnd < CommentP) and (Src[CommentEnd] in [#10,#13,#9,' ']) do inc(CommentEnd);
      SameIdent := CommentEnd >= CommentP;

      CommentEnd:=FindCommentEnd(Src,CommentP,MainTool.Scanner.NestedComments);

      if (Src[p]<>'{')
      or (Src[p+1] in ['$','%',' ',#0..#31])
      then begin
        if (Src[p]<>'{') then
          IdentifierStartPos := 0; // different comment type / not SameIdent
        CommentEnd2 := CommentEnd;
        continue;
      end;

      if not SameIdent then begin
        // restrict to CommentEnd2 => the previous CommentEnd;
        // allow spaces before the comment
        IdentifierEndPos:=p;
        while (IdentifierEndPos>CommentEnd2) and (IsSpaceChar[Src[IdentifierEndPos-1]]) do
          dec(IdentifierEndPos);
        IdentifierStartPos:=IdentifierEndPos;
        if (IdentifierStartPos>CommentEnd2) and (Src[IdentifierStartPos-1]='.') then begin
          // .{...} for completion
        end else begin
          // check identifier in front of comment
          while (IdentifierStartPos>CommentEnd2) and (IsIdentChar[Src[IdentifierStartPos-1]]) do
            dec(IdentifierStartPos);
          if IdentifierStartPos=p then begin
            WriteSource(p,MainTool);
            Fail('missing identifier in front of marker at '+MainTool.CleanPosToStr(p));
          end;
        end;
      end
      else if IdentifierStartPos = 0 then begin
        IdentifierStartPos:=p;
        IdentifierEndPos:=p;
      end;

      CommentEnd2:=CommentEnd;
      while src[CommentEnd2] in [#10,#13] do inc(CommentEnd2); // in case of //

      inc(p); // inc(CommentP)

      // check marker #/@
      NameStartPos:=p;
      l := IdentifierStartPos;
      k := Src[p];
      if (strlicomp(@Src[p], pchar('TODO: #'), 7) = 0) or  (strlicomp(@Src[p], pchar('TODO:#'), 6) = 0)
      then begin
        k := '#';
        l := -2;
        while Src[p] <> '#' do inc(p);
      end;
      if k in ['#','@'] then begin
        {#name}  {@name}
        inc(p);
        InvMarker := False;
        ExactMarker := False;
        if k = '@' then begin
          InvMarker := src[p] = '!';
          if InvMarker then
            inc(p);
        end;
        if k = '#' then begin
          if src[p] = '/' then begin
            l := -2;
            inc(p);
          end;
          if src[p] = '/' then begin
            l := -2;
            inc(p);
          end;
          ExactMarker := src[p] = '=';
          if ExactMarker then
            inc(p);
        end;
        if not IsIdentStartChar[Src[p]] then begin
          WriteSource(p,MainTool);
          Fail('Expected identifier at '+MainTool.CleanPosToStr(p,true));
        end;
        NameStartPos:=p;
        while IsIdentChar[Src[p]] do inc(p);
        Marker:=copy(Src,NameStartPos,p-NameStartPos);
        if TestLoop=0 then
          AddMarker(Marker,k,CommentEnd,l,IdentifierEndPos, InvMarker, ExactMarker);
        continue;
      end;

      if (strlicomp(@Src[p], pchar('TODO:'), 5) = 0) then
        continue;

      CommentP := p;
      repeat
        NameStartPos:=CommentP;
        p := NameStartPos;
        CommentP := PosEx('|', Src, NameStartPos) + 1;
        if (CommentP <= 1) or (CommentP > CommentEnd) then
          CommentP := CommentEnd;

        // check for specials:
        {declaration:path}
        {guesstype:type}
        if not IsIdentStartChar[Src[p]] then continue;
        while (p<=length(Src)) and (IsIdentChar[Src[p]]) do inc(p);
        if (p<=length(Src)) and (Src[p] = '!') then inc(p);
        Marker:=copy(Src,NameStartPos,p-NameStartPos);
        if (p>length(Src)) or (Src[p]<>':') then begin
          WriteSource(p,MainTool);
          AssertEquals('Expected : at '+MainTool.CleanPosToStr(p,true),'declaration',Marker);
          continue;
        end;
        inc(p);
        PathPos:=p;

        //debugln(['TTestFindDeclaration.FindDeclarations Marker="',Marker,'" params: ',dbgstr(MainTool.Src,p,CommentP-p)]);
        if (Marker='declaration') or (Marker='declaration!') or (Marker='completion') then begin
          ExpectedPath:=copy(Src,PathPos,CommentP-1-PathPos);
          {$IFDEF VerboseFindDeclarationTests}
          debugln(['TTestFindDeclaration.FindDeclarations searching "',Marker,'" at ',MainTool.CleanPosToStr(NameStartPos-1),' ExpectedPath=',ExpectedPath]);
          {$ENDIF}

          if (Marker='declaration') or (Marker='declaration!') then begin
            MainTool.CleanPosToCaret(IdentifierStartPos,CursorPos);

            // test FindDeclaration
            if not CodeToolBoss.FindDeclaration(CursorPos.Code,CursorPos.X,CursorPos.Y,
              FoundCursorPos.Code,FoundCursorPos.X,FoundCursorPos.Y,FoundTopLine,
              BlockTopLine,BlockBottomLine)
            then begin
              if ExpectedPath<>'' then begin
                //if (CodeToolBoss.ErrorCode<>nil) then begin
                  //ErrorTool:=CodeToolBoss.GetCodeToolForSource(CodeToolBoss.ErrorCode);
                  //if ErrorTool<>MainTool then
                   // WriteSource(,ErrorTool);
                WriteSource(IdentifierStartPos,MainTool);
                Fail('find declaration (Loop: '+IntToStr(TestLoop)+') failed at '+MainTool.CleanPosToStr(IdentifierStartPos,true)+': '+CodeToolBoss.ErrorMessage);
              end;
              continue;
            end else begin
              FoundTool:=CodeToolBoss.GetCodeToolForSource(FoundCursorPos.Code,true,true) as TFindDeclarationTool;
              FoundPath:='';
              FoundNode:=nil;
              i := pos('/', ExpectedPath);
              if i > 1 then begin
                FoundPath:=ExtractFileNameOnly(FoundCursorPos.Code.Filename);
                AssertEquals('find declaration (Loop: '+IntToStr(TestLoop)+') FILENAME wrong at '+MainTool.CleanPosToStr(IdentifierStartPos,true),copy(LowerCase(ExpectedPath), 1 , i-1),LowerCase(FoundPath));
                delete(ExpectedPath, 1, i);
              end;
              i := pos(':', ExpectedPath); // line number
              if i > 1 then begin
                TryStrToInt(copy(ExpectedPath, i+1, Length(ExpectedPath)), j);
                AssertEquals('find declaration (Loop: '+IntToStr(TestLoop)+') LINE wrong at '+MainTool.CleanPosToStr(IdentifierStartPos,true), j, FoundCursorPos.Y);
                delete(ExpectedPath,i,Length(ExpectedPath));
              end;
              if (FoundCursorPos.Y=1) and (FoundCursorPos.X=1) then begin
                // unit
                FoundPath:=ExtractFileNameOnly(FoundCursorPos.Code.Filename);
              end else begin
                FoundTool.CaretToCleanPos(FoundCursorPos,FoundCleanPos);
                if (FoundCleanPos>1) and (IsIdentChar[FoundTool.Src[FoundCleanPos-1]]) then
                  dec(FoundCleanPos);
                FoundNode:=FoundTool.FindDeepestNodeAtPos(FoundCleanPos,true);
                //debugln(['TTestFindDeclaration.FindDeclarations Found: ',FoundTool.CleanPosToStr(FoundNode.StartPos,true),' FoundNode=',FoundNode.DescAsString]);
                FoundPath:=NodeAsPath(FoundTool,FoundNode);
              end;
              //debugln(['TTestFindDeclaration.FindDeclarations FoundPath=',FoundPath]);
              if LowerCase(ExpectedPath)<>LowerCase(FoundPath) then begin
                WriteSource(IdentifierStartPos,MainTool);
                AssertEquals('find declaration (Loop: '+IntToStr(TestLoop)+') wrong at '+MainTool.CleanPosToStr(IdentifierStartPos,true),LowerCase(ExpectedPath),LowerCase(FoundPath));
              end;
            end;
          end;

          // test identifier completion
          if (ExpectedPath<>'') and (Marker<>'declaration!') then begin
            for ExpectedCompletionPart in ExpectedPath.Split(';') do begin
              ExpectedCompletion := ExpectedCompletionPart;
              StartOffs := 0;
              if (ExpectedCompletion <> '') and (ExpectedCompletion[1] in ['+','-']) then begin
                i := Pos('=', ExpectedCompletion);
                if i > 1 then begin
                  StartOffs := StrToIntDef(copy(ExpectedCompletion, 1, i-1), 0);
                  Delete(ExpectedCompletion, 1, i);
                end
                else
                  StartOffs := 0;
              end;
              StartOffs := StartOffs + IdentifierStartPos;
              MainTool.CleanPosToCaret(StartOffs,CursorPos);

              //debugln(['TCustomTestFindDeclaration.FindDeclarations (Loop: '+IntToStr(TestLoop)+') test GatherIdentifiers at ',dbgs(CursorPos)]);
              if not CodeToolBoss.GatherIdentifiers(CursorPos.Code,CursorPos.X,CursorPos.Y)
              then begin
                if ExpectedCompletion<>'' then begin
                  WriteSource(StartOffs,MainTool);
                  AssertEquals('GatherIdentifiers (Loop: '+IntToStr(TestLoop)+') failed at '+MainTool.CleanPosToStr(StartOffs,true)+': '+CodeToolBoss.ErrorMessage,false,true);
                end;
                continue;
              end else begin
                for ExpectedTermPartEx in ExpectedCompletion.Split(',') do
                for ExpectedTermPart in ExpectedTermPartEx.Split(';') do begin
                  ExpectedTerm := ExpectedTermPart;
                  ExpInvert := (ExpectedTerm <> '') and (ExpectedTerm[1] = '!');
                  if ExpInvert then
                    Delete(ExpectedTerm, 1, 1);
                  i:=CodeToolBoss.IdentifierList.GetFilteredCount-1;
                  //debugln(['TCustomTestFindDeclaration.FindDeclarations Count=',i,' ExpectedTerm="',ExpectedTerm,'" Invert=',ExpInvert]);
                  while i>=0 do begin
                    IdentItem:=CodeToolBoss.IdentifierList.FilteredItems[i];
                    if IdentItem.Node<>nil then begin
                      FoundPath:=NodeAsPath(IdentItem.Tool,IdentItem.Node);
                      //debugln(['TTestFindDeclaration.FindDeclarations i=',i,' FoundPath="',FoundPath,'"']);
                      if SameText(ExpectedTerm,FoundPath) then begin
                        //debugln(['TTestFindDeclaration.FindDeclarations Found i=',i,' FoundPath="',FoundPath,'"']);
                        break;
                      end;
                    end;
                    //debugln(['TTestFindDeclaration.FindDeclarations i=',i,' Identifier=',IdentItem.Identifier]);
                    s := IdentItem.Identifier;
                    if (iliNeedsAmpersand in IdentItem.Flags)
                       and (Marker = 'completion') // declaration=path.ident does not include the &
                    then
                      if s[1]<>'&' then
                        s := '&' + s;
                    if CompareText(s,ExpectedTerm)=0 then break;
                    if Marker='declaration' then begin
                      // last identifier is enough
                      l:=length(s);
                      el:=length(ExpectedTerm);
                      if ((l=el) or ((el>l) and (ExpectedTerm[el-l]='.')))
                      and (CompareText(s,RightStr(ExpectedTerm,l))=0)
                      then break;
                    end;
                    dec(i);
                  end;
                  //debugln(['TCustomTestFindDeclaration.FindDeclarations i=',i]);
                  if (i<0) and not ExpInvert then begin
                    WriteSource(StartOffs,MainTool);
                    AssertEquals('GatherIdentifiers misses "'+ExpectedTerm+'" at '+MainTool.CleanPosToStr(StartOffs,true),true,i>=0);
                  end
                  else
                  if ExpInvert and (i>=0) then begin
                    WriteSource(StartOffs,MainTool);
                    AssertFalse('GatherIdentifiers should not have "'+ExpectedTerm+'" at '+MainTool.CleanPosToStr(StartOffs,true),true);
                  end;
                end;
              end;
            end;
          end
        end else if (Marker='guesstype') or (Marker='anytype') then begin
          ExpectedType:=copy(Src,PathPos,CommentP-1-PathPos);
          {$IFDEF VerboseFindDeclarationTests}
          debugln(['TTestFindDeclaration.FindDeclarations "',Marker,'" at ',MainTool.CleanPosToStr(NameStartPos-1),' ExpectedType=',ExpectedType]);
          {$ENDIF}
          MainTool.CleanPosToCaret(IdentifierStartPos,CursorPos);

          // test GuessTypeOfIdentifier
          ListOfPFindContext:=nil;
          try
            if not CodeToolBoss.GuessTypeOfIdentifier(CursorPos.Code,CursorPos.X,CursorPos.Y,
              ItsAKeyword, IsSubIdentifier, ExistingDefinition, ListOfPFindContext,
              NewExprType, NewType)
            then begin
              if ExpectedType<>'' then
                AssertEquals('GuessTypeOfIdentifier (Loop: '+IntToStr(TestLoop)+') failed at '+MainTool.CleanPosToStr(IdentifierStartPos,true)+': '+CodeToolBoss.ErrorMessage,false,true);
              continue;
            end else begin
              //debugln(['TTestFindDeclaration.FindDeclarations FoundPath=',FoundPath]);
              if pos('/', ExpectedType) > 0 then
                if NewExprType.Context.Tool <> nil then
                  NewType := NewExprType.Context.Tool.GetSourceName + '/' + NewType
                else
                  NewType := 'NOT-FOUND' + '/' + NewType;
              if LowerCase(ExpectedType)<>LowerCase(NewType) then begin
                WriteSource(IdentifierStartPos,MainTool);
                AssertEquals('GuessTypeOfIdentifier (Loop: '+IntToStr(TestLoop)+') wrong at '+MainTool.CleanPosToStr(IdentifierStartPos,true),LowerCase(ExpectedType),LowerCase(NewType));
              end;
            end;
          finally
            FreeListOfPFindContext(ListOfPFindContext);
          end;
          if (TestLoop = 2) and (Marker='anytype') then begin
            MainTool.CleanPosToCaret(IdentifierStartPos,CursorPos);
            NewType := TestCompleteCode;
            if LowerCase(ExpectedType)<>LowerCase(NewType) then begin
              WriteSource(IdentifierStartPos,MainTool);
              AssertEquals('VarTypeOfIdentifier (Loop: '+IntToStr(TestLoop)+') wrong at '+MainTool.CleanPosToStr(IdentifierStartPos,true),LowerCase(ExpectedType),LowerCase(NewType));
            end;
          end;
        end else if (Marker='vartype') then begin
          // only in the last loop, as source is reset after each run
          if TestLoop = 2 then begin
            ExpectedType:=copy(Src,PathPos,CommentP-1-PathPos);
            MainTool.CleanPosToCaret(IdentifierStartPos,CursorPos);
            NewType := TestCompleteCode;
            if LowerCase(ExpectedType)<>LowerCase(NewType) then begin
              WriteSource(IdentifierStartPos,MainTool);
              AssertEquals('VarTypeOfIdentifier (Loop: '+IntToStr(TestLoop)+') wrong at '+MainTool.CleanPosToStr(IdentifierStartPos,true),LowerCase(ExpectedType),LowerCase(NewType));
            end;
          end;

        end else if Marker='findrefs' then begin
          ExpectedPath:=copy(Src,PathPos,CommentP-1-PathPos);
          ExpComment := copy(ExpectedPath,1,2) = 'C,';
          if ExpComment then delete(ExpectedPath, 1, 2);
          ListOfPCodeXYPosition:=nil;
          Cache:=nil;
          SearchFlags:=[];

          MainTool.CleanPosToCaret(IdentifierStartPos,CursorPos);

          if (CompareIdentifiers(PChar(@Src[IdentifierStartPos]),'Result')=0) or
          (CompareIdentifiers(PChar(@Src[IdentifierStartPos]),'Self')=0) then
          begin
            if MainTool.FindDeclaration(CursorPos,AmdPos,aTop) then
              if MainTool.TruePredefinedResult or MainTool.TrueSelf then
                SearchFlags:=[frfPredefinedIdentifiers]; // this forces checking result & self
          end;

          if not CodeToolBoss.FindReferences(
            aCode,CursorPos.X,CursorPos.Y,
            aCode {TODO: iterate multiple files}, not ExpComment,
            ListOfPCodeXYPosition, Cache, SearchFlags)
          then
            AssertTrue('FindReferences failed at '+MainTool.CleanPosToStr(IdentifierStartPos,true), False);

            s := '';
            if ListOfPCodeXYPosition <> nil then
              for i:=0 to ListOfPCodeXYPosition.Count-1 do begin
                if s <> '' then
                  s := s + ';';
                s := s + IntToStr(PCodeXYPosition(ListOfPCodeXYPosition[i])^.X) + ',' + IntToStr(PCodeXYPosition(ListOfPCodeXYPosition[i])^.Y);
              end;
          CodeToolBoss.FreeListOfPCodeXYPosition(ListOfPCodeXYPosition);
          Cache.Free;

          AssertEquals('FindReferences failed at '+MainTool.CleanPosToStr(IdentifierStartPos,true), ExpectedPath, s);
        end else begin
          WriteSource(IdentifierStartPos,MainTool);
          AssertEquals('Unknown marker at '+MainTool.CleanPosToStr(IdentifierStartPos,true),'declaration',Marker);
          continue;
        end;
      until CommentP >= CommentEnd;
    end;
  end;
  if DoCheckNode then CheckNodeTree('EndA: '+FMainTool.Scanner.MainFilename, FMainTool, Self);
  CheckReferenceMarkers;
  if DoCheckNode then CheckNodeTree('EndB: '+FMainTool.Scanner.MainFilename, FMainTool, Self);
  CodeToolBoss.IdentComplIncludeKeywords := False;
end;

function TCustomTestFindDeclaration.GetMarkers(Index: integer): TFDMarker;
begin
  Result:=TFDMarker(FMarkers[Index]);
end;

procedure TCustomTestFindDeclaration.TestFiles(Directory: string;
  ADefaultFileMask: String);
var
  Info: TSearchRec;
  aFilename, Param, aFileMask: String;
  i: Integer;
  Verbose: Boolean;
begin
  aFileMask:='t*.p*';
  if ADefaultFileMask <> '' then
    aFileMask:=ADefaultFileMask;
  Verbose:=false;
  for i:=1 to ParamCount do begin
    Param:=ParamStr(i);
    if LeftStr(Param,length(fmparam))=fmparam then
      aFileMask:=copy(Param,length(fmparam)+1,100);
    if Param='-v' then
      Verbose:=true;
  end;
  Directory:=AppendPathDelim(Directory);

  if FindFirstUTF8(Directory+aFileMask,faAnyFile,Info)=0 then begin
    try
      repeat
        if faDirectory and Info.Attr>0 then continue;
        aFilename:=Info.Name;
        if not FilenameIsPascalUnit(aFilename) then continue;
        if Verbose then
          debugln(['TTestFindDeclaration.TestFiles File="',aFilename,'"']);
        FindDeclarations(Directory+aFilename);
      until FindNextUTF8(Info)<>0;
    finally
      FindCloseUTF8(Info);
    end;
  end;
end;

procedure TCustomTestFindDeclaration.SetUp;
begin
  inherited SetUp;
  FMarkers:=TObjectList.Create(true);
  CodeToolBoss.IdentComplIncludeKeywords := False;
end;

procedure TCustomTestFindDeclaration.TearDown;
begin
  FMainCode:=nil;
  FMainTool:=nil;
  FreeAndNil(FMarkers);
  inherited TearDown;
end;

function TCustomTestFindDeclaration.MarkerCount: integer;
begin
  if FMarkers=nil then
    Result:=0
  else
    Result:=FMarkers.Count;
end;

function TCustomTestFindDeclaration.AddMarker(const aName: string; Kind: char; CleanPos: integer;
  NameStartPos, NameEndPos: integer; InvMarker: boolean; ExactMarker: boolean): TFDMarker;
var
  CursorPos: TCodeXYPosition;
  DeclMarker: TFDMarker;
begin
  DeclMarker :=FindMarker(aName,MarkDecl);
  if DeclMarker = nil then begin
    DeclMarker:=TFDMarker.Create;
    DeclMarker.Name := aName;
    DeclMarker.Kind := MarkDecl;
    DeclMarker.NameStartPos := -1;
    FMarkers.Add(DeclMarker);
  end;

  if (Kind=MarkDecl) then begin
    if (DeclMarker.NameStartPos>=0) then
      Fail('duplicate decl marker at '+MainTool.CleanPosToStr(CleanPos)+' and at '+MainTool.CleanPosToStr(DeclMarker.CleanPos));
    Result := DeclMarker;
  end
  else begin
    Result:=TFDMarker.Create;
    FMarkers.Add(Result);
  end;

  Result.Name:=aName;
  Result.Kind:=Kind;
  Result.CleanPos:=CleanPos;
  Result.NameStartPos:=NameStartPos;
  Result.NameEndPos:=NameEndPos;
  Result.InvMarker:=InvMarker;
  Result.ExactMarker:=ExactMarker;

  if Kind = MarkRef then begin
    MainTool.CleanPosToCaret(NameStartPos,CursorPos);
    if InvMarker then begin
      DeclMarker.AddRefPos(-CursorPos.X, -CursorPos.Y);
      MainTool.CleanPosToCaret(NameEndPos,CursorPos);
      DeclMarker.AddRefPos(-CursorPos.X, -CursorPos.Y);
    end
    else
      DeclMarker.AddRefPos(CursorPos.X, CursorPos.Y);
  end;
end;

function TCustomTestFindDeclaration.IndexOfMarker(const aName: string; Kind: char
  ): integer;
var
  i: Integer;
  Marker: TFDMarker;
begin
  for i:=0 to MarkerCount-1 do begin
    Marker:=Markers[i];
    if (Marker.Kind=Kind) and (CompareText(Markers[i].Name,aName)=0) then
      exit(i);
  end;
  Result:=-1;
end;

procedure TCustomTestFindDeclaration.ParseSimpleMarkers(aCode: TCodeBuffer);
var
  CommentP, p, IdentifierStartPos, IdentifierEndPos, NameStartPos: Integer;
  Src, Marker: String;
begin
  FMainCode:=aCode;
  DoParseModule(MainCode,FMainTool);
  CommentP:=1;
  Src:=MainTool.Src;
  while CommentP<length(Src) do begin
    CommentP:=FindNextComment(Src,CommentP);
    if CommentP>length(Src) then break;
    p:=CommentP;
    CommentP:=FindCommentEnd(Src,CommentP,MainTool.Scanner.NestedComments);
    if Src[p]<>'{' then continue;
    if Src[p+1] in ['$','%',' ',#0..#31] then continue;

    IdentifierStartPos:=p;
    IdentifierEndPos:=p;
    while (IdentifierStartPos>1) and (IsIdentChar[Src[IdentifierStartPos-1]]) do
      dec(IdentifierStartPos);

    inc(p);
    NameStartPos:=p;
    if Src[p] in ['#','@'] then begin
      {#name}  {@name}
      inc(p);
      if not IsIdentStartChar[Src[p]] then begin
        WriteSource(p,MainTool);
        Fail('Expected identifier at '+MainTool.CleanPosToStr(p,true));
      end;
      NameStartPos:=p;
      while IsIdentChar[Src[p]] do inc(p);
      Marker:=copy(Src,NameStartPos,p-NameStartPos);
      AddMarker(Marker,Src[NameStartPos-1],CommentP,IdentifierStartPos,IdentifierEndPos);
    end else begin
      WriteSource(p,MainTool);
      Fail('invalid marker at '+MainTool.CleanPosToStr(p));
    end;
  end;
end;

function TCustomTestFindDeclaration.FindMarker(const aName: string; Kind: char
  ): TFDMarker;
var
  i: Integer;
begin
  i:=IndexOfMarker(aName,Kind);
  if i<0 then
    Result:=nil
  else
    Result:=Markers[i];
end;

procedure TTestFindDeclaration.TestFindDeclaration_Program;
begin
  StartProgram;
  Add([
  'var Cow: longint;',
  'begin',
  //'  cow{declaration:Cow}:=3;',
  '  test1{declaration:Test1}.cow{declaration:Cow}:=3;',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_Basic;
begin
  FindDeclarations('moduletests/fdt_basic.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_UnitIntfBeforeImplUses;
var
  Unit2: TCodeBuffer;
begin
  Unit2:=nil;
  try
    Unit2:=CodeToolBoss.CreateFile('unit2.pp');
    Unit2.Source:='unit unit2;'+LineEnding
      +'interface'+LineEnding
      +'type'+LineEnding
      +'  TBird = word;'+LineEnding
      +'  test1 = word;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartUnit;
    Add([
    'type TBird = boolean;',
    'implementation',
    'uses unit2;',
    'type'+LineEnding,
    '  TEagle = TBird{declaration:test1.TBird};',
    '  TRobin = test1.TBird{declaration:test1.TBird};',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if Unit2<>nil then
      Unit2.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_Proc_BaseTypes;
begin
  FindDeclarations('moduletests/fdt_proc_basetypes.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_ProcNested;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'procedure Fly(Size: word);',
  '',
  '  procedure Sub1;',
  '  var Size: byte;',
  '  begin',
  '    Size{declaration:Fly.Sub1.Size}:=3;',
  '  end;',
  '',
  '  procedure Sub2(Size: word);',
  '  begin',
  '    Size{declaration:Fly.Sub2.Size}:=4;',
  '  end;',
  'begin',
  '  Size{declaration:Fly.Size}:=Size{declaration:Fly.Size}+1;',
  'end;',
  '',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ExceptOnDotted;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TBird = class',
  '  type',
  '    TWing = class',
  '    type',
  '      EFeather = class end;',
  '    end;',
  '  end;',
  'procedure Fly(Size: word);',
  'var Bird: TBird;',
  'begin',
  '  try',
  '  except',
  '    on E: TBird.TWing{declaration:TBird.TWing}.EFeather{declaration:TBird.TWing.EFeather} do ;',
  '  end;',
  '  Bird.TWing{declaration:TBird.TWing};',
  'end;',
  '',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ResultType;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'function Simple: boolean;',
  '',
  '  procedure Sub1;',
  '  begin',
  '    if Result{declaration:Simple} then ;',
  '  end;',
  '',
  '  function Sub2: word;',
  '  begin',
  '    Result{declaration:Simple.Sub2}:=3;',
  '  end;',
  'begin',
  '  Result{declaration:Simple}:=4;',
  'end;',
  '',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ResultField;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TBird = class',
  '  public',
  '    Result: boolean;',
  '    function Fly: word;',
  '  end;',
  'function TBird.Fly: word;',
  'begin',
  '  Result{declaration:TBird.Fly}:=4;',
  '  Self.Result{declaration:TBird.Result}:=true;',
  'end;',
  '',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ResultLocalVar;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'function Fly: word;',
  '  procedure Sub;',
  '  var Result: boolean;',
  '  begin',
  '    if Result{declaration:Fly.Sub.Result} then ;',
  '  end;',
  'begin',
  '  Result{declaration:Fly}:=4;',
  'end;',
  '',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_With;
begin
  FindDeclarations('moduletests/fdt_with.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_WithResult;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TBird = record',
  '    Result: word;',
  '  end;',
  'var Bird: TBird;',
  'function Fly: word;',
  'begin',
  '  Result{declaration:Fly}:=1;',
  '  with Bird do begin',
  '    Result{ declaration:TBird.Result}:=3;', // ToDo
  '  end;',
  'end;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_DelphiNoImplResultType;
begin
  exit; // todo

  StartUnit;
  Add([
  '{$mode delphi}',
  'function Fly: word;',
  'implementation',
  'function Fly;',
  'begin',
  '  Result{declaration:Fly}:=1;',
  'end;',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_DereferencedProperty;
begin
  StartProgram;
  Add([
    '{$ModeSwitch AUTODEREF+}',
    'type',
    '  TRec = record',
    '    one: Boolean;',
    '  end;',
    '  PRec = ^TRec;',
    '  TTest = class',
    '    function GetMyRec(const aIndex: Integer): PRec;',
    '    property MyRec[const aIndex: Integer]: PRec read GetMyRec;',
    '  end;',
    'var t: TTest;',
    'begin',
    '  p := t.MyRec[1].one{declaration:trec.one};',
    'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_WithSelfFPC;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TAnt = class',
  '    Self: word;',
  '    procedure Proc(var o); virtual; abstract;',
  '  end;',
  '  TBird = class',
  '    Self: word;',
  '    procedure Fly;',
  '  end;',
  'procedure TBird.Fly;',
  'var Ant: TAnt;',
  'begin',
  '  Self{declaration:TBird}.Self{declaration:TBird.Self}:=3;', // access field
  '  with Ant do begin',
  '    Proc(Self{declaration:TBird});', // mode objfpc: pass myself
  '  end;',
  'end;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_WithSelfDelphi;
begin
  exit; // todo

  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TAnt = class',
  '    Self: word;',
  '  end;',
  '  TBird = class',
  '    Self: word;',
  '    procedure Fly;',
  '  end;',
  'procedure TBird.Fly;',
  'var Ant: TAnt;',
  'begin',
  '  Self{declaration:TBird}.Self{declaration:TBird.Self}:=3;', // access field
  '  with Ant do begin',
  '    Self{declaration:TAnt.Self}:=4;', // todo: mode delphi: strict with scope
  '  end;',
  'end;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ClassOf;
begin
  FindDeclarations('moduletests/fdt_classof.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_NestedClass_Dot;
var
  Unit2: TCodeBuffer;
begin
  Unit2:=nil;
  try
    Unit2:=CodeToolBoss.CreateFile('unit2.pp');
    Unit2.Source:='unit unit2;'+LineEnding
      +'{$mode objfpc}'+LineEnding
      +'interface'+LineEnding
      +'type'+LineEnding
      +'  TBird = class'+LineEnding
      +'  public'+LineEnding
      +'    type'+LineEnding
      +'      TWing = record'+LineEnding
      +'        Size: word;'+LineEnding
      +'      end;'+LineEnding
      +'  end;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartProgram;
    Add([
    '{$mode objfpc}',
    'uses Unit2;',
    'procedure Fly;',
    'var Wing: TBird.TWing;',
    'begin',
    '  Wing.Size{declaration:Unit2.TBird.TWing.Size}:=3;',
    'end;',
    'begin',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if Unit2<>nil then
      Unit2.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NestedClasses;
begin
  FindDeclarations('moduletests/fdt_nestedclasses.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_NestedAliasClass;
begin
  FindDeclarations('moduletests/fdt_nestedaliasclass.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_NestedClassAsAncestor;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TBird = class',
  '  public type',
  '    IWing = interface end;',
  '    TWing = class end;',
  '  end;',
  '  TEagle = class(TBird.IWing{declaration:TBird.IWing}) end;',
  '  THawk = class(TBird.TWing{declaration:TBird.TWing}) end;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ClassHelper;
begin
  FindDeclarations('moduletests/fdt_classhelper.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeHelper;
begin
  FindDeclarations('moduletests/fdt_typehelper.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_Proc_ArgSet;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TColor = (red, gree, blue);',
  '  TColors = set of TColor;',
  'procedure Fly(w: word; Col: TColors);',
  'begin',
  'end;',
  'procedure Fly(b: boolean; Col: TColors);',
  'begin',
  'end;',
  'begin',
  //'  Fly{declaration:Fly}(3,[red]);',
  '  Fly{declaration:Fly}(3,[blue,red]);',
  //'  Fly{declaration:Fly}(true,[red,green]);',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ObjCClass;
begin
  {$IFDEF Darwin}
  FindDeclarations('moduletests/fdt_objcclass.pas');
  {$ENDIF}
end;

procedure TTestFindDeclaration.TestFindDeclaration_ObjCCategory;
begin
  {$IFDEF Darwin}
  FindDeclarations('moduletests/fdt_objccategory.pas');
  {$ENDIF}
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericFunction;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TBird = class',
  '    generic class function Fly<T>(const AValues:array of T):T;',
  '  end;',
  'generic function RandomFrom<T>(const AValues:array of T):T;',
  'begin',
  '  Result:=Avalue[1];',
  'end;',
  'generic class function TBird.Fly<T>(const AValues:array of T):T;',
  'begin',
  '  Result:=Avalue[1];',
  'end;',
  'begin',
  '  i:=RandomFrom<longint>([1,2,3]);',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_Generics_Enumerator;
begin
  StartProgram;
  Add([
  'type',
  '  integer = longint;',
  '  TOwnedCollection = class',
  '  end;',
  '  generic TMyOwnedCollection<T: class> = class(TOwnedCollection)',
  '  public type',
  '    TEnumerator = class',
  '    private',
  '      FIndex: Integer;',
  '      FCol: specialize TMyOwnedCollection<T>;',
  '    public',
  '      constructor Create(ACol: specialize TMyOwnedCollection<T>);',
  '      function GetCurrent: T;',
  '      function MoveNext: Boolean;',
  '      property Current: T read GetCurrent;',
  '    end;',
  '  public',
  '    function GetEnumerator: TEnumerator;',
  '    function GetItem(AIndex: Integer): T;',
  '  end;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_Generics;
begin
  FindDeclarations('moduletests/fdt_generics.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_Generics_GuessType;
begin
  FindDeclarations('moduletests/fdt_generics_guesstype.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_Generics_GuessType2;
begin
  FindDeclarations('moduletests/fdt_generics_guesstype2.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_Generics_FindDeclaration;
begin
  FindDeclarations('moduletests/fdt_generics_finddeclaration.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsObjFpc_ClassAncestor;
begin
  StartProgram;
  Add([
    //'program Project1;{$Mode objfpc}',
    'type',
    'TX = class',
    'public type',
    'generic TNGen<A: TX> = class',
    'public type',
    'F = A;',
    'end;',
    'end;',
    '',
    'generic TGen<A: TX> = class',
    'public type',
    'F = A;',
    'end;',
    '',
    'TY = class(TX.specialize TNGen<TX{declaration:TX}>)',
    'end;',
    'TY2 = class(TX.specialize TNGen<TX>.F.specialize TNGen<TX{declaration:TX}>)',
    'end;',
    '',
    'TY3 = class(specialize TGen<TX>.F.specialize TNGen<TX{declaration:TX}>)',
    'end;',
    '',
    '',
    'begin',
    'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsDelphi_InterfaceAncestor;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  IParameters = interface',
  '  end;',
  '  IItem = class',
  '  end;',
  '  IBirdy = interface (IParameters<IItem>)',
  '    [''guid'']',
  '  end;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsDelphi_FuncParam;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TAnt<T> = class',
  '  type TEvent = procedure(aSender: T);',
  '  end;',
  '  TBird = class',
  '    procedure Fly<T>(Event: TAnt<T>.TEvent; aSender: T)',
  '  end;',
  'procedure Run(Sender: TObject);',
  'begin',
  'end;',
  'var Bird: TBird;',
  'begin',
  '  Bird.Fly<TObject>(Run,Bird);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsDelphi_PublicProcType;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TArray<T> = array of T;',
  '  TWing = class',
  '  end;',
  '  TBird = class',
  '  public type',
  '    TFlyFunc<T: TWing> = function (AType: TObject): TArray<T>;',
  '  public var Fly: TFlyFunc<TWing>;',
  '  end;',
  'function Run(Sender: TObject): TArray<TWing>;',
  'begin',
  'end;',
  'var Bird: TBird;',
  'begin',
  '  Bird.Fly(nil);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsDelphi_MultiGenParams;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TBird = class',
  '    A: boolean;',
  '    function Fly: boolean;',
  '  end;',
  '  TBird<T> = class',
  '    B: T;',
  '    function Fly: T;',
  '  end;',
  'function TBird.Fly: boolean;',
  'begin',
  'end;',
  'function TBird<T>.Fly: T;',
  'begin',
  'end;',
  'var',
  '  One: TBird;',
  '  Two: TBird<word>;',
  'begin',
  '  One.Fly;',
  '  Two.Fly;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsDelphi_MethodConstraints;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TBird = class',
  '    class procedure Fly<Component:class,constructor>(aSpeed: word);',
  '  end;',
  'class procedure TBird.Fly<Component:class,constructor>(aSpeed: word);',
  'begin',
  'end;',
  'begin',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsDelphi_WithGenMethod;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TWing = class',
  '    Size: word;',
  '  end;',
  '  TBird = class',
  '    function GetWing<T>: TWing;',
  '    procedure Fly;',
  '  end;',
  'function TBird.GetWing<T>: TWing;',
  'begin',
  'end;',
  'procedure TBird.Fly;',
  'begin',
  '  with GetWing<Boolean> do',
  '    Size{declaration:TWing.Size}:=3;',
  'end;',
  'var Bird: TBird;',
  'begin',
  '  with Bird.GetWing<Boolean> do',
  '    Size{declaration:TWing.Size}:=4;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GenericsObjFpc_WithGenMethod;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  'type',
  '  TWing = class',
  '    Size: word;',
  '  end;',
  '  TBird = class',
  '    generic function GetWing<T>: TWing;',
  '    procedure Fly;',
  '  end;',
  'generic function TBird.GetWing<T>: TWing;',
  'begin',
  'end;',
  'procedure TBird.Fly;',
  'begin',
  '  with specialize GetWing<Boolean> do',
  '    Size{declaration:TWing.Size}:=3;',
  'end;',
  'var Bird: TBird;',
  'begin',
  '  with Bird.specialize GetWing<Boolean> do',
  '    Size{declaration:TWing.Size}:=4;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ForIn;
begin
  FindDeclarations('moduletests/fdt_for_in.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_FileAtCursor;
var
  SubUnit2Code, LFMCode: TCodeBuffer;
  Found: TFindFileAtCursorFlag;
  FoundFilename: string;
begin
  FMainCode:=CodeToolBoss.CreateFile('test1.lpr');
  MainCode.Source:='uses unit2 in ''sub/../unit2.pas'';'+LineEnding;
  SubUnit2Code:=CodeToolBoss.CreateFile('unit2.pas');
  LFMCode:=CodeToolBoss.CreateFile('test1.lfm');
  try
    // --- used unit ---
    // test cursor on 'unit2'
    if not CodeToolBoss.FindFileAtCursor(MainCode,6,1,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at uses unit2');
    AssertEquals('FindFileAtCursor at uses unit2 Found',ord(ffatUsedUnit),ord(Found));
    AssertEquals('FindFileAtCursor at uses unit2 FoundFilename','unit2.pas',FoundFilename);
    // test cursor on 'in'
    if not CodeToolBoss.FindFileAtCursor(MainCode,12,1,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at uses unit2-in');
    AssertEquals('FindFileAtCursor at uses unit2-in Found',ord(ffatUsedUnit),ord(Found));
    AssertEquals('FindFileAtCursor at uses unit2-in FoundFilename','unit2.pas',FoundFilename);
    // test cursor on in-file literal
    if not CodeToolBoss.FindFileAtCursor(MainCode,16,1,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at uses unit2-in-literal');
    AssertEquals('FindFileAtCursor at uses unit2-in-lit Found',ord(ffatUsedUnit),ord(Found));
    AssertEquals('FindFileAtCursor at uses unit2-in-lit FoundFilename','unit2.pas',FoundFilename);

    // --- enabled include directive ---
    // test cursor on enabled include directive of empty file
    MainCode.Source:='program test1;'+LineEnding
      +'{$i unit2.pas}'+LineEnding;
    SubUnit2Code.Source:='';
    if not CodeToolBoss.FindFileAtCursor(MainCode,1,2,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at enabled include directive of empty inc');
    AssertEquals('FindFileAtCursor at enabled include directive of empty Found',ord(ffatIncludeFile),ord(Found));
    AssertEquals('FindFileAtCursor at enabled include directive of empty FoundFilename','unit2.pas',FoundFilename);

    // test cursor on enabled include directive of not empty file
    SubUnit2Code.Source:='{$define a}';
    if not CodeToolBoss.FindFileAtCursor(MainCode,1,2,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at enabled include directive of non-empty inc');
    AssertEquals('FindFileAtCursor at enabled include directive of non-empty Found',ord(ffatIncludeFile),ord(Found));
    AssertEquals('FindFileAtCursor at enabled include directive of non-empty FoundFilename','unit2.pas',FoundFilename);

    // --- disabled include directive ---
    // test cursor on disabled include directive
    MainCode.Source:='program test1;'+LineEnding
      +'{$ifdef disabled}'+LineEnding
      +'{$i unit2.pas}'+LineEnding
      +'{$endif}'+LineEnding;
    SubUnit2Code.Source:='';
    if not CodeToolBoss.FindFileAtCursor(MainCode,1,3,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at disabled include directive');
    AssertEquals('FindFileAtCursor at disabled include directive Found',ord(ffatDisabledIncludeFile),ord(Found));
    AssertEquals('FindFileAtCursor at disabled include directive FoundFilename','unit2.pas',FoundFilename);

    // --- enabled resource directive ---
    MainCode.Source:='program test1;'+LineEnding
      +'{$R test1.lfm}'+LineEnding;
    if not CodeToolBoss.FindFileAtCursor(MainCode,1,2,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at enabled resource directive');
    AssertEquals('FindFileAtCursor at enabled resource directive Found',ord(ffatResource),ord(Found));
    AssertEquals('FindFileAtCursor at enabled resource directive FoundFilename','test1.lfm',FoundFilename);

    MainCode.Source:='program test1;'+LineEnding
      +'{$R *.lfm}'+LineEnding;
    if not CodeToolBoss.FindFileAtCursor(MainCode,1,2,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at enabled resource directive');
    AssertEquals('FindFileAtCursor at enabled resource directive Found',ord(ffatResource),ord(Found));
    AssertEquals('FindFileAtCursor at enabled resource directive FoundFilename','test1.lfm',FoundFilename);

    // --- disabled resource directive ---
    MainCode.Source:='program test1;'+LineEnding
      +'{$ifdef disabled}'+LineEnding
      +'{$R test1.lfm}'+LineEnding
      +'{$endif}'+LineEnding;
    if not CodeToolBoss.FindFileAtCursor(MainCode,1,3,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor at disabled resource directive');
    AssertEquals('FindFileAtCursor at disabled resource directive Found',ord(ffatDisabledResource),ord(Found));
    AssertEquals('FindFileAtCursor at disabled resource directive FoundFilename','test1.lfm',FoundFilename);

    // --- literal ---
    MainCode.Source:='program test1;'+LineEnding
      +'const Cfg=''unit2.pas'';'+LineEnding;
    if not CodeToolBoss.FindFileAtCursor(MainCode,11,2,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor in literal');
    AssertEquals('FindFileAtCursor in literal Found',ord(ffatLiteral),ord(Found));
    AssertEquals('FindFileAtCursor in literal FoundFilename','unit2.pas',FoundFilename);

    // --- comment ---
    MainCode.Source:='program test1;'+LineEnding
      +'{unit2.pas}'+LineEnding;
    if not CodeToolBoss.FindFileAtCursor(MainCode,3,2,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor in comment');
    AssertEquals('FindFileAtCursor in comment Found',ord(ffatComment),ord(Found));
    AssertEquals('FindFileAtCursor in comment FoundFilename','unit2.pas',FoundFilename);

    // --- unit name search in comment ---
    MainCode.Source:='program test1;'+LineEnding
      +'{unit2}'+LineEnding;
    if not CodeToolBoss.FindFileAtCursor(MainCode,3,2,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor in comment');
    AssertEquals('FindFileAtCursor in comment Found',ord(ffatUnit),ord(Found));
    AssertEquals('FindFileAtCursor in comment FoundFilename','unit2.pas',FoundFilename);

    // --- unit name search in MainCode ---
    MainCode.Source:='program test1;'+LineEnding
      +'begin'+LineEnding
      +'  unit2.Test;'+LineEnding;
    if not CodeToolBoss.FindFileAtCursor(MainCode,3,3,Found,FoundFilename) then
      Fail('CodeToolBoss.FindFileAtCursor in comment');
    AssertEquals('FindFileAtCursor in comment Found',ord(ffatUnit),ord(Found));
    AssertEquals('FindFileAtCursor in comment FoundFilename','unit2.pas',FoundFilename);

  finally
    MainCode.IsDeleted:=true;
    SubUnit2Code.IsDeleted:=true;
    LFMCode.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_CBlocks;
begin
  StartProgram;
  Add([
    '{$modeswitch cblocks}',
    'type tblock = reference to procedure; cdecl;',
    'procedure test(b: tblock);',
    'begin',
    '  b;',
    'end;',
    'procedure proc;',
    'begin',
    'end;',
    'const bconst: tblock = @proc;',
    'var',
    '  b: tblock;',
    'begin',
    '  b:=@proc;',
    '  b;',
    '  test{declaration:test1.test}(@proc);',
    '  test{declaration:test1.test}(b);',
    '  bconst{declaration:test1.bconst};',
    '  test{declaration:test1.test}(bconst{declaration:test1.bconst});',
    'end.',
  '']);
  ParseModule;
end;

procedure TTestFindDeclaration.TestFindDeclaration_Overloads;
var
  ListOfPCodeXYPosition: TFPList;

  procedure CheckOverload(Code: TCodeBuffer; const Marker: string);
  var
    p: integer;
    CodeXY: TCodeXYPosition;
    s: String;
  begin
    CodeXY.Code:=Code;
    s:='{'+Marker+'}';
    p:=Pos(s,Code.Source);
    if p<1 then
      Fail('Marker '+Marker+' in "'+Code.Filename+'" not found');

    inc(p,length(s));
    CodeXY.Code.AbsoluteToLineCol(p,CodeXY.Y,CodeXY.X);
    if CodeXY.Y<1 then
      Fail('Marker '+Marker+' in "'+Code.Filename+'" not found');

    //writeln('CheckOverload ',dbgs(CodeXY),' ',Marker);
    if IndexOfCodePosition(ListOfPCodeXYPosition,@CodeXY)<0 then
      Fail('Overload '+Marker+' at '+dbgs(CodeXY)+' not found');
  end;

var
  IncFile, Unit2File: TCodeBuffer;
  p, i: integer;
  CodeXY: TCodeXYPosition;
begin
  IncFile:=CodeToolBoss.CreateFile('sub.inc');
  Unit2File:=CodeToolBoss.CreateFile('unit2.pas');
  ListOfPCodeXYPosition:=nil;
  try
    Unit2File.Source:='unit unit2;'+LineEnding
      +'{$mode objfpc}{$H+}'+LineEnding
      +'interface'+LineEnding
      +'{#Overload4}procedure Fly(c: char); overload;'+LineEnding
      +'implementation'+LineEnding
      +'procedure Fly(c: char); overload;'+LineEnding
      +'begin end;'+LineEnding
      +'end.'+LineEnding;

    IncFile.Source:='{#Overload3}procedure Fly(s: string); overload;'+LineEnding
      +'begin end;'+LineEnding;

    StartProgram;
    Add([
      '{$mode objfpc}{$H+}',
      'uses Unit2;',
      '{#Overload2}procedure Fly(b: boolean); overload;',
      'begin',
      'end;',
      '{$I sub.inc}',
      '{#Overload1}procedure Fly(w: word); overload;',
      'begin',
      'end;',
      'begin',
      '  Fly{#a}();',
      'end.',
    '']);
    ParseModule;

    CodeXY.Code:=Code;
    p:=Pos('{#a}',Code.Source)-1;
    if p<1 then
      Fail('Marker #a not found');
    Code.AbsoluteToLineCol(p,CodeXY.Y,CodeXY.X);

    if not CodeToolBoss.FindDeclarationAndOverload(Code,CodeXY.X,CodeXY.Y,ListOfPCodeXYPosition,[]) then
      Fail('FindDeclarationAndOverload failed');

    for i:=0 to ListOfPCodeXYPosition.Count-1 do begin
      CodeXY:=PCodeXYPosition(ListOfPCodeXYPosition[i])^;
      //debugln(['TTestFindDeclaration.TestFindDeclaration_Overloads Found: ',i,' ',dbgs(CodeXY)]);
    end;

    CheckOverload(Code,'#Overload1');
    CheckOverload(Code,'#Overload2');
    CheckOverload(IncFile,'#Overload3');
    CheckOverload(Unit2File,'#Overload4');

  finally
    FreeListOfPCodeXYPosition(ListOfPCodeXYPosition);
    Unit2File.IsDeleted:=true;
    IncFile.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_Arrays;
begin
  FindDeclarations('moduletests/fdt_arrays.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_ArrayMultiDimDot;
begin
  StartProgram;
  Add([
  'type',
  '  TmyClass = class',
  '    Field: integer;',
  '  end;',
  '  TArray1 = array of TmyClass;',
  '  TArray2 = array of TArray1;',
  'var',
  '  tmp: TArray2;',
  'begin',
  '  tmp[0,0].Field{declaration:tmyclass.field};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GuessType;
begin
  FindDeclarations('moduletests/fdt_guesstype1.pas');
end;

procedure TTestFindDeclaration.TestFindDeclaration_GuessType_Set;
begin
  StartProgram;
  Add([
  'type',
  '  TColor = (red,green,blue);',
  '  TColors = set of TColor;',
  'const',
  '  Tomato = [red];',
  '  TomatoSalad = Tomato+[green];',
  'begin',
  '  Bla{guesstype:TColors} := TomatoSalad+[blue];',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GuessType_ShiftOperators;
begin
  StartProgram;
  Add([
  'var',
  '  a, b: longint;',
  'begin',
  '  x1{guesstype:longint} := a shl b;',
  '  x2{guesstype:longint} := a << b;',
  '  x3{guesstype:longint} := a>>b;',
  '  x4{guesstype:longint} := (a shl 1) >> b;',
  // < is relational, >> is multiplicative: a < (b shr a)
  '  x5{guesstype:boolean} := a < b >> a;',
  '  x6{guesstype:boolean} := a<b>>a;',
  '  x7{guesstype:boolean} := a << b > a;',
  // not adjacent: two comparisons
  '  x8{guesstype:boolean} := (a < b) > (a > b);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_GuessType_ShiftOperatorsDelphi;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TList<T> = class',
  '    constructor Create;',
  '  end;',
  'constructor TList<T>.Create;',
  'begin',
  'end;',
  'var',
  '  a, b: longint;',
  '  L: TList<TList<longint>>;',
  'begin',
  '  L:=TList<TList<longint>>.Create{declaration:TList.Create};',
  '  x1{guesstype:longint} := a << b;',
  '  x2{guesstype:longint} := a>>b;',
  // a is not generic -> a < (b shr a)
  '  x3{guesstype:boolean} := a < b >> a;',
  '  x4{guesstype:boolean} := a<b>>a;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_NameOf;
begin
  StartProgram;
  Add([
  'type',
  '  TBird = class',
  '    procedure Fly;',
  '  end;',
  'procedure TBird.Fly;',
  'begin',
  'end;',
  'var i: longint;',
  'begin',
  '  s1{guesstype:String} := NameOf(i{declaration:i});',
  '  NameOf(TBird.Fly{declaration!:TBird.Fly});',
  '  s2{guesstype:String} := NameOf(TBird{declaration:TBird}.Fly{declaration!:TBird.Fly});',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_IsConstValue;
begin
  StartProgram;
  Add([
  'const c = 3;',
  'var i: longint;',
  'begin',
  '  b1{guesstype:Boolean} := IsConstValue(i{declaration:i});',
  '  b2{guesstype:Boolean} := IsConstValue(c{declaration:c}) or IsConstValue(2);',
  '  if IsConstValue(c{declaration:c}) then ;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_IsNot;
begin
  StartProgram;
  Add([
  'type',
  '  TBird = class',
  '    Next: TObject;',
  '  end;',
  '  TEagle = class(TBird)',
  '  end;',
  'var',
  '  o: TObject;',
  '  b: boolean;',
  'begin',
  '  if o{declaration:o} is not TBird{declaration:TBird} then ;',
  '  if (o is not TEagle{declaration:TEagle}) and b{declaration:b} then ;',
  '  b1{guesstype:Boolean} := o is not TBird;',
  '  b2{guesstype:Boolean} := (o is not TBird) or b;',
  '  if TBird(o).Next{declaration:TBird.Next} is not TEagle{declaration:TEagle} then ;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_NotIn;
begin
  StartProgram;
  Add([
  'type',
  '  TColor = (red,green,blue);',
  '  TColors = set of TColor;',
  'const',
  '  NotInC = 3 not in [1,2];',
  'var',
  '  c: TColor;',
  '  s: TColors;',
  '  b: boolean;',
  'begin',
  '  if c{declaration:c} not in s{declaration:s} then ;',
  '  if (c not in s) and b{declaration:b} then ;',
  '  b1{guesstype:Boolean} := c not in s;',
  '  b2{guesstype:Boolean} := (c not in s) or b;',
  '  b3{guesstype:Boolean} := 3 not in [1,2];',
  '  b4{guesstype:Boolean} := not b and (c not in s);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_IfExpr;
begin
  StartProgram;
  Add([
  '{$modeswitch statementexpressions}',
  'type',
  '  TAnimal = class',
  '  end;',
  '  TAnt = class(TAnimal)',
  '  end;',
  '  TBird = class(TAnimal)',
  '  end;',
  'var',
  '  b: boolean;',
  '  i: longint;',
  '  by: byte;',
  '  i64: int64;',
  '  si: single;',
  '  d: double;',
  '  c: char;',
  '  s: string;',
  '  Animal: TAnimal;',
  '  Ant: TAnt;',
  '  Bird: TBird;',
  'begin',
  '  v1{guesstype:LongInt} := if b{declaration:b} then i{declaration:i} else by{declaration:by};',
  '  v2{guesstype:Int64} := if b then by else i64;',
  '  v3{guesstype:Double} := if b then si else d;',
  '  v4{guesstype:String} := if b then c else s;',
  '  v5{guesstype:String} := if b then s else c;',
  '  v6{guesstype:LongInt} := if b then 1 else if b then i else 3;',
  '  v7{guesstype:LongInt} := 1 + if b then i else 3;',
  '  v8{guesstype:LongInt} := if b then if b then i else 2 else 3;',
  '  v9{guesstype:Boolean} := if i>2 then b else false;',
  '  a1{guesstype:TAnimal} := if b then Ant{declaration:Ant} else Bird{declaration:Bird};',
  '  a2{guesstype:TAnimal} := if b then Animal else Ant;',
  '  a3{guesstype:TAnimal} := if b then Ant else Animal;',
  '  a4{guesstype:TAnt} := if b then nil else Ant;',
  '  a5{guesstype:TAnt} := if b then Ant else nil;',
  '  if (if b then i else by)>3 then ;',
  '  Ant{declaration:Ant}:=nil;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_CaseExpr;
begin
  StartProgram;
  Add([
  '{$modeswitch statementexpressions}',
  'type',
  '  TAnimal = class',
  '  end;',
  '  TAnt = class(TAnimal)',
  '  end;',
  '  TBird = class(TAnimal)',
  '  end;',
  '  TColor = (red, green, blue);',
  'var',
  '  b: boolean;',
  '  i: longint;',
  '  by: byte;',
  '  i64: int64;',
  '  si: single;',
  '  d: double;',
  '  c: char;',
  '  s: string;',
  '  col: TColor;',
  '  Animal: TAnimal;',
  '  Ant: TAnt;',
  '  Bird: TBird;',
  'begin',
  '  v1{guesstype:LongInt} := case col{declaration:col} of red{declaration:TColor}: i{declaration:i}; green, blue: by{declaration:by} end;',
  '  v2{guesstype:Int64} := case i of 1: by; 2..3: i64; else i end;',
  '  v3{guesstype:Double} := case i of 1: si; otherwise d end;',
  '  v4{guesstype:String} := case b of false: c; true: s end;',
  '  v5{guesstype:LongInt} := case i of 1: 2; else if b then i else 3 end;',
  '  v6{guesstype:LongInt} := 1 + case i of 1: i else 3 end * 2;',
  '  v7{guesstype:LongInt} := if b then case i of 1: i else 2 end else 3;',
  '  v8{guesstype:LongInt} := case i of 1: case b of true: i; false: by end; else 3 end;',
  '  v9{guesstype:Boolean} := case i of 1: b; else i>2 end;',
  '  a1{guesstype:TAnimal} := case i of 1: Ant{declaration:Ant}; 2: Bird{declaration:Bird} else Animal end;',
  '  a2{guesstype:TAnt} := case i of 1: nil else Ant end;',
  '  if case i of 1: b else false end then ;',
  '  Ant{declaration:Ant}:=nil;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TryExpr;
begin
  StartProgram;
  Add([
  '{$modeswitch statementexpressions}',
  'type',
  '  TAnimal = class',
  '    Name: string;',
  '  end;',
  '  TAnt = class(TAnimal)',
  '  end;',
  '  TBird = class(TAnimal)',
  '  end;',
  'function Get: string;',
  'begin',
  'end;',
  'var',
  '  b: boolean;',
  '  i: longint;',
  '  i64: int64;',
  '  s: string;',
  '  Ant: TAnt;',
  '  Bird: TBird;',
  'begin',
  '  v1{guesstype:String} := try Get{declaration:Get} except ''Error'' end;',
  '  v2{guesstype:String} := try Get except on E: TAnimal{declaration:TAnimal} do E.Name{declaration:TAnimal.Name}; else s{declaration:s} end;',
  '  v3{guesstype:Int64} := try i except on TAnimal do i64; else 3 end;',
  '  v4{guesstype:LongInt} := 1 + try i except 2 end * 3;',
  '  v5{guesstype:LongInt} := try if b then i else 2 except case i of 1: 3; else 4 end end;',
  '  a1{guesstype:TAnimal} := try Ant{declaration:Ant} except on TAnimal do Bird{declaration:Bird}; else nil end;',
  '  a2{guesstype:TAnt} := try nil except Ant end;',
  '  if try b except false end then ;',
  '  Ant{declaration:Ant}:=nil;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_IsNotDelphi;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TBird = class',
  '    Next: TObject;',
  '  end;',
  '  TEagle = class(TBird)',
  '  end;',
  'var',
  '  o: TObject;',
  '  b: boolean;',
  'begin',
  '  if o{declaration:o} is not TBird{declaration:TBird} then ;',
  '  if (o is not TEagle{declaration:TEagle}) and b{declaration:b} then ;',
  '  b1{guesstype:Boolean} := o is not TBird;',
  '  b2{guesstype:Boolean} := (o is not TBird) or b;',
  '  if TBird(o).Next{declaration:TBird.Next} is not TEagle{declaration:TEagle} then ;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_Var;
begin
  StartProgram;
  Add([
  'type',
  '  TRec = record',
  '    b: byte;',
  '    w: word;',
  '  end;',
  '  TEnum = (red, green);',
  'var',
  '  b: byte;',
  '  w: word;',
  '  s: string;',
  '  r: TRec;',
  '  e: TEnum;',
  '  c: type of b{declaration:b};',
  '  d: type of w{declaration:w} = 3;',
  '  f: type of s;',
  '  r2: type of r{declaration:r};',
  '  e2: type of e;',
  'begin',
  '  v1{guesstype:Byte} := c;',
  '  v2{guesstype:Word} := d;',
  '  v3{guesstype:String} := f;',
  '  v4{guesstype:TRec} := r2;',
  '  v5{guesstype:TEnum} := e2;',
  '  r2.w{declaration:TRec.w}:=3;',
  '  c{declaration:c}:=b;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_AliasAndTypeAlias;
begin
  StartProgram;
  Add([
  'var',
  '  i: longint;',
  'type',
  '  TInt = type of i{declaration:i};',
  '  TUniqueInt = type type of i{declaration:i};',
  'var',
  '  a: TInt{declaration:TInt};',
  '  u: TUniqueInt{declaration:TUniqueInt};',
  'begin',
  '  v1{guesstype:TInt} := a;',
  '  v2{guesstype:TUniqueInt} := u;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_Derived;
begin
  StartProgram;
  Add([
  'type',
  '  TObject = class end;',
  '  generic TBird<T> = class',
  '    Value: T;',
  '  end;',
  'var',
  '  w: word;',
  '  b: byte;',
  '  Arr: array of type of w{declaration:w};',
  '  StatArr: array[1..2] of type of w;',
  '  p: ^type of w;',
  '  bs: set of type of b{declaration:b};',
  '  Gen: specialize TBird<type of w{declaration:w}>;',
  'begin',
  '  v1{guesstype:Word} := Arr[0];',
  '  v2{guesstype:Word} := StatArr[1];',
  '  p:=@w;',
  '  v3{guesstype:Word} := p^;',
  '  bs:=[b];',
  '  v4{guesstype:Word} := Gen.Value{declaration:TBird.Value};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_ArgResultProperty;
begin
  StartProgram;
  Add([
  'var',
  '  w: word;',
  '  b: byte;',
  'type',
  '  TObject = class',
  '  private',
  '    FVal: type of w{declaration:w};',
  '  public',
  '    property Val: type of w{declaration:w} read FVal write FVal;',
  '  end;',
  '  TRec = record',
  '    f: type of b{declaration:b};',
  '  end;',
  'function Fly(a: type of b{declaration:b}; const Arr: array of type of w): type of w{declaration:w};',
  'begin',
  '  v1{guesstype:Byte} := a{declaration:Fly.a};',
  '  v2{guesstype:Word} := Arr[0];',
  '  Result:=a;',
  'end;',
  'procedure Run(x: word; y: type of x{declaration:Run.x});',
  'begin',
  '  v3{guesstype:Word} := y;',
  'end;',
  'var',
  '  o: TObject;',
  '  r: TRec;',
  'begin',
  '  v4{guesstype:Word} := Fly(b,[w]);',
  '  v5{guesstype:Word} := o.Val{declaration:TObject.Val};',
  '  v6{guesstype:Byte} := r.f{declaration:TRec.f};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_Const;
begin
  StartProgram;
  Add([
  'const',
  '  c = 5;',
  '  t: word = 7;',
  'var',
  '  a: type of (1+2);',
  '  b: type of int64(1);',
  '  e: type of t{declaration:t};',
  '  f: type of true;',
  'begin',
  '  v1{guesstype:LongInt} := a;',
  '  v2{guesstype:Int64} := b;',
  '  v3{guesstype:Word} := e;',
  '  v4{guesstype:Boolean} := f;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_FuncResult;
begin
  StartProgram;
  Add([
  'function GetWord: word;',
  'begin',
  '  Result:=1;',
  'end;',
  'var',
  '  x: type of GetWord{declaration:GetWord};',
  '  y: type of GetWord();',
  'begin',
  '  v1{guesstype:Word} := x;',
  '  v2{guesstype:Word} := y;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_PostfixOperand;
begin
  StartProgram;
  Add([
  'type',
  '  TRec = record',
  '    b: byte;',
  '    w: word;',
  '  end;',
  '  PWord = ^word;',
  'var',
  '  r: TRec;',
  '  Arr: array of byte;',
  '  p: PWord;',
  '  a: type of r{declaration:r}.w{declaration:TRec.w};',
  '  b: type of Arr{declaration:Arr}[0];',
  '  c: type of p{declaration:p}^;',
  '  d: type of r.b{declaration:TRec.b};',
  'begin',
  '  v1{guesstype:Word} := a;',
  '  v2{guesstype:Byte} := b;',
  '  v3{guesstype:Word} := c;',
  '  v4{guesstype:Byte} := d;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_TypeCast;
begin
  StartProgram;
  Add([
  'type',
  '  TObject = class end;',
  '  TBird = class',
  '    Value: word;',
  '  end;',
  '  TEnum = (red, green);',
  '  PWord = ^word;',
  'var',
  '  b: byte;',
  '  w: word;',
  '  e: TEnum;',
  '  Arr: array of byte;',
  '  o: TObject;',
  '  Bird: TBird;',
  '  p: PWord;',
  '  Ptr: pointer;',
  'begin',
  '  v1{guesstype:Byte} := type of b{declaration:b}(w{declaration:w});',
  '  v2{guesstype:Word} := type of w(b);',
  '  v3{guesstype:TEnum} := type of e(b);',
  '  v4{guesstype:Byte} := type of Arr[0](w);',
  '  v5{guesstype:Word} := type of w(type of b(w));',
  '  v6{guesstype:Word} := type of Bird(o).Value{declaration:TBird.Value};',
  '  v7{guesstype:Word} := type of p(Ptr)^;',
  '  v8{guesstype:Byte} := High(type of b);',
  '  v9{guesstype:TEnum} := High(type of e);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_TypeOf_TypeCastParenthesized;
begin
  StartProgram;
  Add([
  'var',
  '  b: byte;',
  '  w: word;',
  'begin',
  '  v1{guesstype:Byte} := (type of b{declaration:b})(w);',
  '  v2{guesstype:Word} := (type of w)(b);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_RecordComposition;
begin
  StartProgram;
  Add([
  '{$modeswitch advancedrecords}',
  '{$modeswitch recordcomposition}',
  'type',
  '  TInnerRec = record',
  '    I: Integer;',
  '  end;',
  '  TChildRec = record',
  '    C: Integer;',
  '    contains inner: TInnerRec;',
  '    function CheckAddr(p: Pointer): Boolean;',
  '  end;',
  '  TChildRec2 = record',
  '    D: Integer;',
  '  end;',
  '  TChildRec3 = record',
  '    H: Integer;',
  '    A: Integer;',
  '  end;',
  '  TComposed = record',
  '    A: Integer;',
  '    contains child: TChildRec{declaration:TChildRec};',
  '    contains TChildRec2{declaration:TChildRec2};',
  '    contains record',
  '      E: Integer;',
  '    end;',
  '    FThird: TChildRec3;',
  '    contains alias FThird{declaration:TComposed.FThird};',
  '    procedure Test;',
  '  end;',
  '  TVarRec = record',
  '    case Boolean of',
  '    True: (contains TChildRec2);',
  '    False: (contains v: TChildRec3);',
  '  end;',
  '',
  'function TChildRec.CheckAddr(p: Pointer): Boolean;',
  'begin',
  '  Result:=p=@Self;',
  'end;',
  '',
  'procedure TComposed.Test;',
  'begin',
  '  C{declaration:TChildRec.C}:=1;',
  '  I{declaration:TInnerRec.I}:=2;',
  '  D{declaration:TChildRec2.D}:=3;',
  '  A{declaration:TComposed.A}:=4;',
  '  H{declaration:TChildRec3.H}:=5;',
  'end;',
  '',
  'var',
  '  c: TComposed;',
  '  v: TVarRec;',
  'begin',
  '  c.A{declaration:TComposed.A}:=1;',
  '  c.child{declaration:TComposed.child}.C{declaration:TChildRec.C}:=2;',
  '  c.C{declaration:TChildRec.C}:=3;',
  '  c.inner{declaration:TChildRec.inner}.I:=4;',
  '  c.I{declaration:TInnerRec.I}:=5;',
  '  c.D{declaration:TChildRec2.D}:=6;',
  '  c.E{declaration:TComposed.E}:=7;',
  '  c.FThird{declaration:TComposed.FThird}.H:=8;',
  '  c.H{declaration:TChildRec3.H}:=9;',
  '  c.CheckAddr{declaration:TChildRec.CheckAddr}(nil);',
  '  c.X{completion:A,child,C,inner,I,CheckAddr,D,E,FThird,H,Test}:=10;',
  '  v.D{declaration:TChildRec2.D}:=11;',
  '  v.v{declaration:TVarRec.v}.H:=12;',
  '  v.H{declaration:TChildRec3.H}:=13;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ConstRecordNested;
begin
  StartProgram;
  Add([
  'type',
  '  TnestedInner = record',
  '    if1, if2: Integer;',
  '  end;',
  '  TnestedOuter = record',
  '    of1, of2: Integer;',
  '    inner: TnestedInner;',
  '    arr: array[0..1] of TnestedInner;',
  '  end;',
  'const',
  '  ConstNested: TnestedOuter{declaration:TnestedOuter} = (',
  '    of1{declaration:TnestedOuter.of1}: 1;',
  '    inner{declaration:TnestedOuter.inner}: (',
  '      if1{declaration:TnestedInner.if1}: 3;',
  '      if2{completion:if1,if2,!of1,!inner}: 4;',
  '    );',
  '    of2{completion:of1,of2,inner,arr,!if1}: 2;',
  '    arr{declaration:TnestedOuter.arr}: (',
  '      (if1{declaration:TnestedInner.if1}: 5; if2{completion:if1,if2,!arr}: 6),',
  '      (if1: 7; if2{declaration:TnestedInner.if2}: 8)',
  '    )',
  '  );',
  'begin',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_Attributes;
var
  Node: TCodeTreeNode;
  p: Integer;
  Src: String;
begin
  StartProgram;
  Add([
  '{$modeswitch prefixedattributes}',
  'type',
  '  TCustomAttribute = class',
  '  end;',
  '  BirdAttribute = class(TCustomAttribute)',
  '  end;',
  '  Bird = class(TCustomAttribute)',
  '  end;',
  '  [Bird{declaration:BirdAttribute}]',
  '  THawk = class',
  '    [Bird{declaration:BirdAttribute}(1)]',
  '    FField: integer;',
  '    [Bird(2)]',
  '    procedure DoSome;',
  '    [Bird(3)]',
  '    property  F: integer read FField;',
  '  end;',
  '  IMy = interface',
  '    [''guid'']',
  '    [Bird]',
  '    [Bird(12)]',
  '    function GetSome: integer;',
  '    [Bird(13)]',
  '    property  Some: integer read GetSome;',
  '  end;',
  '  IMy = dispinterface',
  '    [''guid'']',
  '    [Bird(21)]',
  '    function GetMore: integer;',
  '  end;',
  '[test1.bird]',
  '[bird(4)]',
  'procedure DoIt; forward;',
  '[bird(5)]',
  'procedure Fly(const [ref] Obj: TObject);',
  'begin',
  'end;',
  '[bird(6)]',
  'procedure DispInvoke(Dest: TObject; [Ref] const Source: TObject);',
  'begin',
  'end;',
  'var',
  '  [bird(1+2,3),bird]',
  '  Foo: TObject;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
  // check if all attributes were parsed
  Src:=MainTool.Src;
  for p:=1 to length(Src) do begin
    if (Src[p]='[') and (IsIdentStartChar[Src[p+1]]) then begin
      Node:=MainTool.FindDeepestNodeAtPos(p,false);
      if (Node=nil) then begin
        WriteSource(p,MainTool);
        Fail('missing node at '+MainTool.CleanPosToStr(p));
      end;
      if (Node.Desc<>ctnAttribute) then begin
        WriteSource(p,MainTool);
        Fail('missing attribute at '+MainTool.CleanPosToStr(p));
      end;
      if Node.NextBrother=nil then begin
        WriteSource(Node.StartPos,MainTool);
        Fail('Attribute without NextBrother');
      end;
      if not (Node.NextBrother.Desc in [ctnAttribute,ctnVarDefinition,ctnTypeDefinition,ctnProcedure,ctnProperty])
      then begin
        WriteSource(Node.StartPos,MainTool);
        Fail('Attribute invalid NextBrother '+Node.NextBrother.DescAsString);
      end;
    end;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_BracketOpen;
begin
  StartProgram;
  Add([
  'var c: integer;',
  'procedure DoIt(i: integer);',
  '  procedure WriteStr(s: string);',
  '  begin',
  '  end;',
  'begin',
  '  begin',
  '    DoIt(c{declaration:c}',
  '  end;',
  '  begin',
  '    WriteStr(c{declaration:c}',
  '  end;',
  'end;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_AnonymProc;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  'type',
  '  int = word;',
  '  TFunc = function(i: int): int;',
  'var f: TFunc;',
  'procedure DoIt(a: int);',
  '  procedure Sub(b: int);',
  '  begin',
  '    f:=function(c: int{declaration:int}): int{declaration:int}',
  '      begin',
  '        f{declaration:f}:=nil;',
  '        a{declaration:doit.a}:=b{declaration:doit.sub.b}+c{declaration:doit.sub.$ano.c};',
  '      end;',
  '    DoIt(function(i: int{declaration:int}): int{declaration:int}',
  '      begin',
  '        a{declaration:doit.a}:=b{declaration:doit.sub.b}+i{declaration:doit.sub.$ano.i};',
  '      end);',
  '  end;',
  'begin',
  'end;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_AnonymProc_ExprDot;
begin
  StartProgram;
  Add([
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  'type',
  '  int = word;',
  '  TFunc = function(i: int): int;',
  'var f: TFunc;',
  'function DoIt(f: TProc): TObject{declaration:system.tobject};',
  'begin',
  '  DoIt(nil).ClassInfo{declaration:system.tobject.classinfo};',
  '  DoIt(function(c: int{declaration:int}): int{declaration:int}',
  '      type t = record o:byte end;',
  '      var w: t;',
  '      const v = 4;',
  '      begin',
  '        repeat until true;',
  '        asm end;',
  '        try except end;',
  '      end).ClassInfo{declaration:system.tobject.classinfo};',
  'end;',
  'begin',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_VarArgsOfType;
begin
  StartProgram;
  Add([
  'procedure Run; varargs of word;{%skipnodechecks}',  // TODO: VarArgs node ends with -1
  'begin',
  '  Run{declaration:run}(1,2);',
  'end;',
  'procedure Fly; varargs;',
  'begin',
  '  Run{declaration:run}(2,3);',
  'end;',
  'begin',
  '  Run{declaration:run}(3);',
  '  Fly{declaration:fly}(4);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_ProcRef;
begin
  StartProgram;
  Add([
  'type',
  '  TProc = procedure of object;',
  '  TFoo = class',
  '  private',
  '    FTest: TClassProcedure;',
  '  public',
  '    procedure TestProc;',
  '    property Test: TProc read FTest write FTest;',
  '  end;',
  'procedure TFoo.TestProc;',
  'begin',
  '  Self.Test{declaration:TFoo.Test} := @TestProc{declaration:TFoo.TestProc};',
  '  Test{declaration:TFoo.Test} := @Self.TestProc{declaration:TFoo.TestProc};',
  '  // TestProc{declaration:TFoo.TestProc}',
  'end;',
  'var Foo: TFoo;',
  'begin',
  '  Foo.Test{declaration:TFoo.Test} := @Foo.TestProc{declaration:TFoo.TestProc};',
  '  with Foo do',
  '    Test{declaration:TFoo.Test} := @TestProc{declaration:TFoo.TestProc};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_PointerForwardVsUses;
var
  Unit2: TCodeBuffer;
begin
  Unit2:=nil;
  try
    Unit2:=CodeToolBoss.CreateFile('unit2.pp');
    Unit2.Source:='unit unit2;'+LineEnding
      +'interface'+LineEnding
      +'type TBird = word;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartUnit;
    Add([
    'uses unit2;',
    'type',
    '  PBird = ^TBird{declaration:test1.tbird};',
    '  [attr]',
    '  TBird = record',
    '    Speed: word;',
    '  end;',
    'var Bird: PBird;',
    'implementation',
    'begin',
    '  Bird^.Speed{declaration:test1.tbird.Speed}:=3;',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if Unit2<>nil then
      Unit2.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_AutoDeref;
var
  Unit2: TCodeBuffer;
begin
  Unit2:=nil;
  try
    Unit2:=CodeToolBoss.CreateFile('unit2.pp');
    Unit2.Source:='unit unit2;'+LineEnding
      +'interface'+LineEnding
      +'type TBird = word;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartUnit;
    Add([
    '{$ModeSwitch autoderef}',
    '{$ModeSwitch typehelpers}',
    'uses unit2;',
    'type',
    '  PBird = ^TBird{declaration:test1.tbird};',
    '  TBird = record',
    '    Speed: word;',
    '  end;',
    '  THelp = type helper for TBird',
    '    Wing: integer;',
    '  end;',
    'var Bird: PBird;',
    'implementation',
    'begin',
    '  Bird^.Speed{declaration:test1.tbird.Speed}:=3;',
    '  Bird.Speed{declaration:test1.tbird.Speed}:=3;',
    '  Bird^.Wing{declaration:test1.tHelp.Wing}:=4;',
    '  Bird.Wing{declaration:test1.tHelp.Wing}:=4;',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if Unit2<>nil then
      Unit2.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_Variant;
begin
  StartUnit;
  Add([
  'type',
  '  TBird = variant;',
  '  TOxe = olevariant;',
  'var',
  '  Bird: TBird;',
  '  Oxe: TOxe;',
  'implementation',
  'procedure Run(v: Variant);',
  'begin',
  'end;',
  'procedure Run(v: integer);',
  'begin',
  'end;',
  'procedure Pull(o: OLEVariant);',
  'begin',
  'end;',
  'initialization',
  '  Run{declaration:Run}(Bird);',
  '  Run{declaration:Run}(Oxe);',
  '  Pull{declaration:Pull}(Oxe);',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InComment;
begin
  StartProgram;
  Add([
  '{$modeswitch multilinestrings}',
  'type',
  '  TWing = record',
  '    Size: word;',
  '  end;',
  '  TBird = class',
  '    Wing: TWing;',
  '    procedure Fly;',
  '  end;',
  'var',
  '  b: TBird;',
  '  Items: array of TBird;',
  '  s: string;',
  '{ see TBird.Fly }',
  'procedure TBird.Fly;',
  'var',
  '  Speed: word;',
  'begin',
  '  // Speed and Items[0].Wing.Size',
  '  (* b *)',
  'end;',
  'begin',
  '  s:=''TBird b'';',
  '  s:=`TBird',
  'b Items`;',
  '  {$IFDEF Undefined}',
  '  b.Wing.Size:=3; { TBird } Items[0].Fly; {$IFDEF TBird}{$ENDIF}',
  '  s:=''b'';',
  '  {$ELSE}',
  '  b.Fly;',
  '  {$ENDIF}',
  '  {$IFNDEF Undefined}',
  '  b.Fly;',
  '  {$ELSE}',
  '  b.Wing.Size:=4;',
  '  {$ENDIF}',
  'end.']);

  // comments
  CheckFindDeclarationInComment('see TBird.Fly',4,'TBird');
  CheckFindDeclarationInComment('see TBird.Fly',10,'TBird.Fly');
  CheckFindDeclarationInComment('// Speed and',3,'TBird.Fly.Speed');
  CheckFindDeclarationInComment('Items[0].Wing.Size',14,'TWing.Size');
  CheckFindDeclarationInComment('(* b *)',3,'b');

  // disabled code
  CheckFindDeclarationInComment('b.Wing.Size:=3',7,'TWing.Size');
  CheckFindDeclarationInComment('{ TBird }',2,'TBird');
  CheckFindDeclarationInComment('Items[0].Fly',9,'TBird.Fly');
  CheckFindDeclarationInComment('b.Wing.Size:=4',2,'TBird.Wing');
  // directive in disabled code
  CheckFindDeclarationInComment('{$IFDEF TBird}',8,'');
  // string constant in disabled code
  CheckFindDeclarationInComment('''b''',1,'');
  // string literal in active code
  CheckFindDeclarationInComment('''TBird b''',1,'');
  CheckFindDeclarationInComment('''TBird b''',7,'');
  // multi line string literal
  CheckFindDeclarationInComment('`TBird',1,'');
  CheckFindDeclarationInComment('b Items`',0,'');
  CheckFindDeclarationInComment('b Items`',2,'');

  // without fsfSearchInComments
  CheckFindDeclarationInComment('see TBird.Fly',10,'',DefaultFindSmartFlags);
  CheckFindDeclarationInComment('b.Wing.Size:=3',7,'',DefaultFindSmartFlags);
  CheckFindDeclarationInComment('// Speed and',3,'',DefaultFindSmartFlags);
  CheckFindDeclarationInComment('''TBird b''',1,'',DefaultFindSmartFlags);
  CheckFindDeclarationInComment('`TBird',1,'',DefaultFindSmartFlags);
  CheckFindDeclarationInComment('b Items`',2,'',DefaultFindSmartFlags);
end;

procedure TTestFindDeclaration.TestFindReferences_InComment;
begin
  StartProgram;
  Add([
  'type',
  '  TBird = class',
  '    Size{findrefs:C,5,7;12,13;45,13;12,15;44,15}: word;',
  '    Wing{findrefs:5,8;27,13}: word;',
  '  end;',
  'var',
  '  Items: array of TBird;',
  'begin',
  '  Items[0].Size:=Items[0].Wing; // Items[0].Size Items[0].Wing',
  '  {$IFDEF Undefined}',
  '  Items[1].Size:=Items[1].Wing; { Items[2].Size }',
  '  {$ENDIF}',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclarationPathAt_Basic;
begin
  StartProgram;
  Add([
  'type',
  '  TColor = (clRed, clGreen);',
  '  TWing = record',
  '    Size: word;',
  '  end;',
  '  TBird = class',
  '  public',
  '    type',
  '      TFeather = record',
  '        Len: word;',
  '      end;',
  '    var',
  '    Wing: TWing;',
  '    Color: TColor;',
  '    procedure Fly;',
  '  end;',
  'procedure TBird.Fly;',
  'begin',
  'end;',
  'var b: TBird;',
  'begin',
  '  b.Fly;{#start}',
  'end.',
  '']);
  ParseSimpleMarkers(Code);

  // single identifier
  CheckDeclarationPath('start','TBird','TBird');
  CheckDeclarationPath('start','b','b');
  // dotted
  CheckDeclarationPath('start','TBird.Fly','TBird.Fly');
  CheckDeclarationPath('start','TBird.Wing','TBird.Wing');
  // the type of a member is resolved between the parts
  CheckDeclarationPath('start','TBird.Wing.Size','TWing.Size');
  // nested type
  CheckDeclarationPath('start','TBird.TFeather.Len','TBird.TFeather.Len');
  // enum value: NodeAsPath gives the enum type, so check the node type too
  CheckDeclarationPath('start','TColor.clRed','TColor',[],ctnEnumIdentifier);

  // not found
  CheckDeclarationPath('start','DoesNotExist','');
  CheckDeclarationPath('start','TBird.DoesNotExist','');
  CheckDeclarationPath('start','TBird.Wing.DoesNotExist','');
  // invalid paths
  CheckDeclarationPath('start','','');
  CheckDeclarationPath('start','TBird.','');
  CheckDeclarationPath('start','.TBird','');
  CheckDeclarationPath('start','TBird<>','');
  CheckDeclarationPath('start','TBird<T','');
end;

procedure TTestFindDeclaration.TestFindDeclarationPathAt_Generics;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'type',
  '  TFoo = class',
  '    A: word;',
  '  end;',
  '  TFoo<T> = class',
  '    B: word;',
  '  end;',
  '  TFoo<T,U> = class',
  '    C: word;',
  '  end;',
  '  TBar = class',
  '    D: word;',
  '  end;',
  '  TCat = class',
  '    procedure DoIt; overload;',
  '    procedure DoIt<T>; overload;',
  '    procedure DoIt<T,U>; overload;',
  '  end;',
  'begin',
  '  {#start}',
  'end.',
  '']);
  ParseSimpleMarkers(Code);

  // mode delphi: without '<>' the type without generic parameters is found,
  // although the generic TFoo are declared later
  CheckDeclarationPath('start','TFoo','TFoo',[],ctnTypeDefinition);
  CheckDeclarationPath('start','TFoo.A','TFoo.A');
  // only the number of generic parameters is relevant, not their types
  CheckDeclarationPath('start','TFoo<T>','TFoo',[],ctnGenericType,1);
  CheckDeclarationPath('start','TFoo<T,U>','TFoo',[],ctnGenericType,2);
  // the members tell the three TFoo apart
  CheckDeclarationPath('start','TFoo<T>.B','TFoo.B');
  CheckDeclarationPath('start','TFoo<T,U>.C','TFoo.C');
  // the parameter types are irrelevant, nested '<>' are counted correctly
  CheckDeclarationPath('start','TFoo<word>.B','TFoo.B');
  CheckDeclarationPath('start','TFoo<TBar<a,b>,c>.C','TFoo.C');
  // wrong number of parameters
  CheckDeclarationPath('start','TFoo<T>.A','');
  CheckDeclarationPath('start','TFoo<T,U>.B','');
  CheckDeclarationPath('start','TFoo<T,U,V>','');
  // a type without generic parameters
  CheckDeclarationPath('start','TBar.D','TBar.D');
  CheckDeclarationPath('start','TBar<T>','');

  // generic methods
  // Note: NodeAsPath uses ExtractProcName, which writes '<>' for any number of
  //       comma separated generic parameters, so check the number separately.
  CheckDeclarationPath('start','TCat.DoIt','TCat.DoIt',[],ctnProcedure,0);
  CheckDeclarationPath('start','TCat.DoIt<T>','TCat.DoIt<>',[],ctnProcedure,1);
  CheckDeclarationPath('start','TCat.DoIt<T,U>','TCat.DoIt<>',[],ctnProcedure,2);
  CheckDeclarationPath('start','TCat.DoIt<T,U,V>','');
end;

procedure TTestFindDeclaration.TestFindDeclarationPathAt_UnitPrefix;
var
  Unit2, Unit3, NSUnit, NSUnit2: TCodeBuffer;
begin
  Unit2:=CodeToolBoss.CreateFile('unit2.pp');
  Unit3:=CodeToolBoss.CreateFile('unit3.pp');
  NSUnit:=CodeToolBoss.CreateFile('red.green.pp');
  NSUnit2:=CodeToolBoss.CreateFile('red.green.blue.pp');
  try
    Unit2.Source:=LinesToStr([
      'unit unit2;',
      '{$mode objfpc}{$H+}',
      'interface',
      'type',
      '  TBird = class',
      '    procedure Fly;',
      '  end;',
      'implementation',
      'procedure TBird.Fly;',
      'begin',
      'end;',
      'end.']);
    Unit3.Source:=LinesToStr([
      'unit unit3;',
      '{$mode objfpc}{$H+}',
      'interface',
      'type',
      '  TFish = class',
      '  end;',
      'implementation',
      'end.']);
    NSUnit.Source:=LinesToStr([
      'unit Red.Green;',
      'interface',
      'var Two: word;',
      'implementation',
      'end.']);
    NSUnit2.Source:=LinesToStr([
      'unit Red.Green.Blue;',
      'interface',
      'var Three: word;',
      'implementation',
      'end.']);

    Add([
    'unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'uses unit2, Red.Green, Red.Green.Blue;',
    'type',
    '  TIntfType = word;{#intf}',
    'implementation',
    'uses unit3;',
    'type',
    '  TImplType = word;',
    'procedure Run;',
    'begin',
    '  {#impl}',
    'end;',
    'procedure Shadow;',
    'var unit2: word;',
    'begin',
    '  {#shadow}',
    'end;',
    'end.',
    '']);
    ParseSimpleMarkers(Code);

    // a used unit as prefix
    CheckDeclarationPath('impl','unit2.TBird','unit2.TBird');
    CheckDeclarationPath('impl','unit2.TBird.Fly','unit2.TBird.Fly');
    // a unit name alone returns the unit node, fsfSearchSourceName the src name
    // Note: NodeAsPath prepends the source name for both the ctnSrcName and
    //       its parent ctnUnit, hence the doubled name in the second case
    CheckDeclarationPath('impl','unit2','unit2',[],ctnUnit);
    CheckDeclarationPath('impl','unit2','unit2.unit2',[fsfSearchSourceName],
                         ctnSrcName);
    // longest match wins: 'Red.Green.Blue' is a unit, not 'Red.Green' + 'Blue'
    CheckDeclarationPath('impl','Red.Green.Two','red.green.Two');
    CheckDeclarationPath('impl','Red.Green.Blue.Three','red.green.blue.Three');
    // the own source name as prefix
    CheckDeclarationPath('impl','test1.TIntfType','test1.TIntfType');
    // without prefix the implementation section is reachable
    // Note: NodeAsPath prepends the source name only for the interface
    CheckDeclarationPath('impl','TImplType','TImplType');
    // unknown unit
    CheckDeclarationPath('impl','unit4.TBird','');

    // the implementation uses section is only visible in the implementation
    CheckDeclarationPath('impl','unit3.TFish','unit3.TFish');
    CheckDeclarationPath('intf','unit3.TFish','');
    CheckDeclarationPath('intf','unit2.TBird','unit2.TBird');

    // a local variable hides the used unit
    CheckDeclarationPath('shadow','unit2','Shadow.unit2');
    CheckDeclarationPath('shadow','unit2.TBird','');
  finally
    Unit2.IsDeleted:=true;
    Unit3.IsDeleted:=true;
    NSUnit.IsDeleted:=true;
    NSUnit2.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclarationPathAt_Flags;
begin
  StartProgram;
  Add([
  'type',
  '  TBase = class',
  '  public',
  '    FSpeed: word;',
  '    property Speed: word read FSpeed;',
  '  end;',
  '  TAnimal = class(TBase)',
  '  public',
  '    property Speed;',
  '  end;',
  'begin',
  '  {#start}',
  'end.',
  '']);
  ParseSimpleMarkers(Code);

  // by default the type-less property of TAnimal is returned
  CheckDeclarationPath('start','TAnimal.Speed','TAnimal.Speed');
  // fsfSkipPropertyWithoutType returns the ancestor property with the type
  CheckDeclarationPath('start','TAnimal.Speed','TBase.Speed',
                       [fsfSkipPropertyWithoutType]);
  CheckDeclarationPath('start','TAnimal.Speed','TBase.Speed',
                       [fsfFindMainDeclaration,fsfSkipPropertyWithoutType]);
end;


procedure TTestFindDeclaration.TestFindDeclaration_ContextBasedKeywordIdentifier;
begin
  StartProgram;
  Add([
  'type',
  '  TFoo = class',
  '  public type',
  '    &protected = integer;',
  '  private',
  '    function published(private: protected): protected;',
  '  public',
  '    a, public,strict, virtual, inline, deprecated: protected;',
  '',
  '    procedure x;',
  '    property p1[private: protected{declaration:tfoo.protected}]: protected read a;',
  '    property p2: protected{declaration:tfoo.protected} read a;',
  '    property p3: protected read public{declaration:tfoo.public};',
  '    property p4: protected read strict{declaration:tfoo.strict};',
  '    property p5: protected read virtual{declaration:tfoo.virtual};',
  '    property p6: protected read inline{declaration:tfoo.inline};',
  '    property p7: protected read deprecated{declaration:tfoo.deprecated};',
  '  end;',
  '',
  'procedure TFoo.x;',
  'var',
  '  ea: Integer;',
  'begin',
  '  ea :=public{declaration:tfoo.public};',
  'end;',
  '',
  'function TFoo.published(private: protected): protected{declaration:tfoo.protected};',
  'begin',
  '',
  'end;',
  '',
  'begin',
  '',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_Ampersand;
begin
  StartUnit;
  Add([
  'const',
  '  &true = 1;',
  'type',
  '  TBird = record',
  '    &type: word;',
  '  end;',
  'var',
  '  Bird: TBird;',
  'implementation',
  'initialization',
  '  Bird.&Type{declaration:test1.TBird.Type} = &True{declaration:test1.True};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_Ampersand_UnitName;
var
  UnitType: TCodeBuffer;
begin
  UnitType:=CodeToolBoss.CreateFile('type.pas');
  try
    UnitType.Source:=
      'unit &Type;'+sLineBreak
      +'interface'+sLineBreak
      +'var r: word;'+sLineBreak
      +'implementation'+sLineBreak
      +'end.';

    StartProgram;
    Add([
    'uses &Type;',
    'begin',
    '  r{declaration:&type.r}:=3;',
    'end.']);
    FindDeclarations(Code);
  finally
    UnitType.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_AmpersandArray;
begin
  StartProgram;
  Add([
  'type',
  '  TFoo = record',
  '    abc: integer;',
  '    &array:',
  '      record',
  '        x:integer;',
  '      end',
  '  end;',
  'var',
  '  AnFoo: TFoo;',
  '  &array: TFoo{declaration:TFoo};',
  'begin',
  '  AnFoo.abc{declaration:TFoo.abc} :=2;',
  '  AnFoo.&array{declaration:TFoo.array}.x{declaration:TFoo.array.x} := 3;',
  '  &Array{declaration:array}.abc{declaration:TFoo.abc} :=4;',
  '  &Array.&array{declaration:TFoo.array}.x{declaration:TFoo.array.x} := 5;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_UnitSearch_CurrentDir;
var
  Unit1A, Unit1B: TCodeBuffer;
  DefTemp: TDefineTemplate;
begin
  Unit1A:=CodeToolBoss.CreateFile('unit1.pas');
  Unit1A.Source:=
    'unit unit1;'+sLineBreak
    +'interface'+sLineBreak
    +'var r: word;'+sLineBreak
    +'implementation'+sLineBreak
    +'end.';
  Unit1B:=CodeToolBoss.CreateFile('sub'+PathDelim+'unit1.pas');
  Unit1B.Source:=
    'unit unit1;'+sLineBreak
    +'interface'+sLineBreak
    +'implementation'+sLineBreak
    +'end.';

  DefTemp:=TDefineTemplate.Create('unitpath','add sub',UnitPathMacroName,'sub',da_Define);
  try
    StartProgram;
    Add([
    'uses unit1;',
    'begin',
    '  r{declaration:unit1.r}:=3;',
    'end.']);
    CodeToolBoss.DefineTree.Add(DefTemp);

    //debugln(['TTestFindDeclaration.TestFindDeclaration_UnitSearch_CurrentDir ',CodeToolBoss.GetUnitPathForDirectory('')]);

    FindDeclarations(Code);
  finally
    Unit1A.IsDeleted:=true;
    Unit1B.IsDeleted:=true;
    CodeToolBoss.DefineTree.RemoveDefineTemplate(DefTemp);
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_UnitSearch_StarStar;
var
  StarDir, UnitPath, Expected, anUnitName, InFilename,
    FoundFilename: String;
  DirDef, UnitPathDef: TDefineTemplate;
  DirCache: TCTDirectoryCachePool;
  Cache: TCTStarDirectoryCache;
  i: Integer;
begin
  StarDir:=ExpandFileNameUTF8(SetDirSeparators('moduletests/star'));

  DirCache:=CodeToolBoss.DirectoryCachePool;
  if DirCache.StarDirectoryExcludes.IndexOf('ignore')<0 then
    DirCache.StarDirectoryExcludes.Add('ignore');

  DirDef:=TDefineTemplate.Create('TTestFindDeclaration_UnitSearch','','',StarDir,da_Directory);
  try
    CodeToolBoss.DefineTree.Add(DirDef);
    UnitPathDef:=TDefineTemplate.Create('UnitPath','',UnitPathMacroName,DefinePathMacro+PathDelim+'**',da_DefineRecurse);
    DirDef.AddChild(UnitPathDef);
    CodeToolBoss.DefineTree.ClearCache;

    // check unit path in some directories
    Expected:=StarDir+PathDelim+'**';

    UnitPath:=CodeToolBoss.GetUnitPathForDirectory(StarDir);
    AssertEquals('unit path',Expected,UnitPath);

    UnitPath:=CodeToolBoss.GetUnitPathForDirectory(StarDir+PathDelim+'green');
    AssertEquals('unit path',Expected,UnitPath);

    // searching a lowercase unit
    anUnitName:='Star.Red1';
    InFilename:='';
    FoundFilename:=DirCache.FindUnitSourceInCompletePath(StarDir,anUnitName,InFilename);
    Expected:=StarDir+PathDelim+'red'+PathDelim+'star.red1.pas';
    AssertEquals('searching '+anUnitName,Expected,FoundFilename);

    // searching a mixedcase unit
    anUnitName:='Star.Green3';
    InFilename:='';
    FoundFilename:=DirCache.FindUnitSourceInCompletePath(StarDir,anUnitName,InFilename);
    Expected:=StarDir+PathDelim+'green'+PathDelim+'Star.Green3.pas';
    AssertEquals('searching '+anUnitName,Expected,FoundFilename);

    // searching an anycase unit
    anUnitName:='star.green3';
    InFilename:='';
    FoundFilename:=DirCache.FindUnitSourceInCompletePath(StarDir,anUnitName,InFilename,true);
    Expected:=StarDir+PathDelim+'green'+PathDelim+'Star.Green3.pas';
    AssertEquals('searching '+anUnitName,Expected,FoundFilename);

    // check excludes
    Cache:=DirCache.GetStarCache(StarDir,ctsdStarStar);
    if Cache<>nil then begin
      Cache.UpdateListing;
      for i:=0 to Cache.Listing.Count-1 do begin
        FoundFilename:=Cache.Listing.GetSubDirFilename(i);
        if (FoundFilename[1]='.')
            or (Pos(PathDelim+'.',FoundFilename)>0)
            or (Pos('ignore',FoundFilename)>0) then
          Fail('Failed to exclude "'+FoundFilename+'"');
      end;
    end;

  finally
    CodeToolBoss.DefineTree.RemoveDefineTemplate(DirDef);
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_IncludeSearch_MixedLowerUpper;
var
  MixedInc, LowerInc, UpperInc: TCodeBuffer;
  Tool: TCodeTool;
begin
  MixedInc:=CodeToolBoss.CreateFile('miXed.Inc');
  LowerInc:=CodeToolBoss.CreateFile('lower.inc');
  UpperInc:=CodeToolBoss.CreateFile('UPPER.INC');
  try
    MixedInc.Source:='const cMixed = 1;';
    LowerInc.Source:='const cLower = 2;';
    UpperInc.Source:='const cUpper = 3;';

    Add([
    'unit Red;',
    'interface',
    '{$I miXed.Inc}', // test search exact
    '{$I Lower.INC}', // test search lowercase
    '{$I Upper.inc}', // test search uppercase
    'implementation',
    'end.']);
    if not CodeToolBoss.Explore(Code,Tool,true) then begin
      debugln('Error: '+CodeToolBoss.ErrorDbgMsg);
      Fail('Explore failed: '+CodeToolBoss.ErrorMessage);
    end;
  finally
    MixedInc.IsDeleted:=true;
    LowerInc.IsDeleted:=true;
    UpperInc.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_IncludeSearch_FirstUnitDir;
var
  UnitCode: TCodeBuffer;
  Dir, IncDir, IncPath, IncFile, ExpFile: String;
  IncDef: TDefineTemplate;
begin
  UnitCode:=CodeToolBoss.LoadFile(ExpandFileName('moduletests/incsearch/Inc_UnitBeforePath.pas'),true,true);
  if UnitCode=nil then
    Fail('20260123134128');

  Dir:=ExtractFilePath(UnitCode.Filename);
  IncDir:=Dir+'inc';
  // test CodeToolBoss.AddIncludePath
  IncDef:=CodeToolBoss.AddIncludePath('TestFindDeclaration_IncludeSearch_FirstUnitDir',Dir,IncDir);
  try
    IncPath:=CodeToolBoss.GetIncludePathForDirectory(Dir,true);
    AssertEquals('include path',';'+IncDir,IncPath);

    // test search in module directory before include path
    IncFile:=CodeToolBoss.DirectoryCachePool.FindIncludeFileInCompletePath(Dir,'Inc_UnitBeforePath.inc');
    ExpFile:=Dir+'Inc_UnitBeforePath.inc';
    AssertEquals('include file',ExpFile,IncFile);
  finally
    CodeToolBoss.DefineTree.RemoveDefineTemplate(IncDef);
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_IncludeSearch_DefaultExt;
var
  Dir, IncDir, IncPath, IncFile, ExpFile: String;
  IncDef: TDefineTemplate;
begin
  Dir:=ExpandFileName('moduletests/incsearch/');
  IncDir:=Dir+'inc';
  // test CodeToolBoss.AddIncludePath
  IncDef:=CodeToolBoss.AddIncludePath('TestFindDeclaration_IncludeSearch_DefaultExt',Dir,IncDir);
  try
    IncPath:=CodeToolBoss.GetIncludePathForDirectory(Dir,true);
    AssertEquals('include path',';'+IncDir,IncPath);

    // test search with default extension
    IncFile:=CodeToolBoss.DirectoryCachePool.FindIncludeFileInCompletePath(Dir,'IncFileDefaultExt');
    ExpFile:=Dir+'IncFileDefaultExt.inc';
    AssertEquals('include file',ExpFile,IncFile);
  finally
    CodeToolBoss.DefineTree.RemoveDefineTemplate(IncDef);
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_IncludeSearch_FileWithPath;
var
  Dir, IncDir, IncPath, IncFile, ExpFile, Found: String;
  IncDef: TDefineTemplate;
begin
  Dir:=ExpandFileName('moduletests/incsearch/');
  IncDir:=Dir+'inc'+PathDelim;
  // test CodeToolBoss.AddIncludePath
  IncDef:=CodeToolBoss.AddIncludePath('TestFindDeclaration_IncludeSearch_FileWithPath',Dir,IncDir);
  try
    IncPath:=CodeToolBoss.GetIncludePathForDirectory(Dir,true);
    AssertEqualsFileName('include path',';'+IncDir,IncPath);

    // test searching an include file with path relative to module directory
    IncFile:=SetDirSeparators('inc/sub/IncFileWithPath.inc');
    Found:=CodeToolBoss.DirectoryCachePool.FindIncludeFileInCompletePath(Dir,IncFile);
    ExpFile:=Dir+IncFile;
    AssertEqualsFileName('20260123150229 include file with path relative to folder',ExpFile,Found);

    // test searching an include file with path relative to include path
    IncFile:=SetDirSeparators('sub/IncFileWithPath.inc');
    Found:=CodeToolBoss.DirectoryCachePool.FindIncludeFileInCompletePath(Dir,IncFile);
    ExpFile:=IncDir+IncFile;
    AssertEqualsFileName('20260123150232 include file with path relative to include path',ExpFile,Found);
  finally
    CodeToolBoss.DefineTree.RemoveDefineTemplate(IncDef);
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_IncludeSearch_DirectiveWithPath;
var
  aFilename: String;
  StarCode: TCodeBuffer;
  Tool: TCodeTool;
begin
  aFilename:=ExpandFileNameUTF8(SetDirSeparators('moduletests/star/star.main.pas'));
  StarCode:=CodeToolBoss.LoadFile(aFilename,true,false);
  if not CodeToolBoss.Explore(StarCode,Tool,true) then begin
    debugln('Error: '+CodeToolBoss.ErrorDbgMsg);
    Fail('Explore failed: '+CodeToolBoss.ErrorMessage);
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_IncludeSearch_Quotes;
var
  MixedInc: TCodeBuffer;
  Tool: TCodeTool;
begin
  MixedInc:=CodeToolBoss.CreateFile('miXed.Inc');
  try
    MixedInc.Source:='const cMixed = 1;';

    Add([
    'unit Red;',
    'interface',
    '{$I "miXed.Inc"}', // test search exact
    '{$I ''miXed.Inc''}', // test search exact
    'implementation',
    'end.']);
    if not CodeToolBoss.Explore(Code,Tool,true) then begin
      debugln('Error: '+CodeToolBoss.ErrorDbgMsg);
      Fail('Explore failed: '+CodeToolBoss.ErrorMessage);
    end;
  finally
    MixedInc.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_IncludeSearch_StarStar;
var
  StarDir, IncPath, Expected, IncFilename, FoundFilename: String;
  DirDef, IncPathDef: TDefineTemplate;
  DirCache: TCTDirectoryCachePool;
begin
  StarDir:=ExpandFileNameUTF8(SetDirSeparators('moduletests/star'));

  DirCache:=CodeToolBoss.DirectoryCachePool;
  if DirCache.StarDirectoryExcludes.IndexOf('ignore')<0 then
    DirCache.StarDirectoryExcludes.Add('ignore');

  DirDef:=TDefineTemplate.Create('TTestFindDeclaration_IncudeSearch','','',StarDir,da_Directory);
  try
    CodeToolBoss.DefineTree.Add(DirDef);
    IncPathDef:=TDefineTemplate.Create('IncPath','',IncludePathMacroName,DefinePathMacro+PathDelim+'**',da_DefineRecurse);
    DirDef.AddChild(IncPathDef);
    CodeToolBoss.DefineTree.ClearCache;

    // check include search path in some directories
    Expected:=StarDir+PathDelim+'**';

    IncPath:=CodeToolBoss.GetIncludePathForDirectory(StarDir);
    AssertEquals('include path',Expected,IncPath);

    IncPath:=CodeToolBoss.GetIncludePathForDirectory(StarDir+PathDelim+'green');
    AssertEquals('include path',Expected,IncPath);

    // searching a lowercase include
    IncFilename:='Star.inc';
    FoundFilename:=DirCache.FindIncludeFileInCompletePath(StarDir,IncFilename);
    Expected:=StarDir+PathDelim+'star.inc';
    AssertEquals('searching '+IncFilename,Expected,FoundFilename);

    // searching a mixedcase include
    IncFilename:='Green.inc';
    FoundFilename:=DirCache.FindIncludeFileInCompletePath(StarDir,IncFilename);
    Expected:=StarDir+PathDelim+'green'+PathDelim+'Green.inc';
    AssertEquals('searching '+IncFilename,Expected,FoundFilename);

    // searching an include file without extension
    IncFilename:='Green';
    FoundFilename:=DirCache.FindIncludeFileInCompletePath(StarDir,IncFilename);
    Expected:=StarDir+PathDelim+'green'+PathDelim+'Green.inc';
    AssertEquals('searching '+IncFilename,Expected,FoundFilename);

  finally
    CodeToolBoss.DefineTree.RemoveDefineTemplate(DirDef);
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_FindFPCSrcNameSpacedUnits;
var
  UnitSet: TFPCUnitSetCache;
  FPCSrcDir: String;

  procedure Traverse(const Dir: string; Lvl, NamespacedLvl: integer);
  var
    Cache: TCTDirectoryCache;
    Listing: TCTDirectoryListing;
    i, p, AtomStart, IncludeStart, IncludeEnd, NextNamespacedLvl: Integer;
    CurFilename, Ext, FullFilename, Src, IncFilename, FullIncFilename,
      FoundFilename, CurUnitName, DirectiveName: String;
    CurCode: TCodeBuffer;
  begin
    Cache:=CodeToolBoss.DirectoryCachePool.GetCache(Dir,true,false);
    Cache.UpdateListing;
    Listing:=Cache.Listing;
    for i:=0 to Listing.Count-1 do begin
      CurFilename:=Listing.GetFilename(i);
      FullFilename:=Dir+PathDelim+CurFilename;
      if Listing.GetAttr(i) and faDirectory>0 then begin
        // search recursive
        NextNamespacedLvl:=NamespacedLvl;
        if NamespacedLvl>=0 then
          inc(NextNamespacedLvl)
        else if CurFilename='namespaced' then
          NextNamespacedLvl:=Lvl;
        Traverse(FullFilename,Lvl+1,NextNamespacedLvl);
      end else begin
        Ext:=ExtractFileExt(CurFilename);
        if (NamespacedLvl>=0) and ((Ext='.pp') or (Ext='.pas')) then begin
          CurCode:=CodeToolBoss.LoadFile(FullFilename,true,false);
          if CurCode=nil then begin
            debugln(['TTestFindDeclaration.TestFindDeclaration_FindFPCSrcNameSpacedUnits failed loading "'+FullFilename+'"']);
            continue;
          end;
          Src:=CurCode.Source;
          // check if this file is an unit
          p:=1;
          AtomStart:=1;
          ReadRawNextPascalAtom(Src,p,AtomStart,false,true);
          if p=AtomStart then begin
            debugln(['TTestFindDeclaration.TestFindDeclaration_FindFPCSrcNameSpacedUnits no Pascal found in "'+FullFilename+'"']);
            continue;
          end;
          if CompareIdentifiers(@Src[AtomStart],'unit')<>0 then begin
            debugln(['TTestFindDeclaration.TestFindDeclaration_FindFPCSrcNameSpacedUnits is not a Pascal unit "'+FullFilename+'"']);
            continue;
          end;
          // search include directive
          if not FindIncludeDirective(Src,'unit',1,IncludeStart,IncludeEnd) then begin
            debugln(['TTestFindDeclaration.TestFindDeclaration_FindFPCSrcNameSpacedUnits missing include directive in "'+FullFilename+'"',NamespacedLvl]);
            continue;
          end;
          ExtractLongParamDirective(Src,IncludeStart,DirectiveName,IncFilename);
          DoDirSeparators(IncFilename);
          if ExtractFilePath(IncFilename)<>'' then begin
            FullIncFilename:=ResolveDots(Dir+PathDelim+IncFilename);
            if not CodeToolBoss.DirectoryCachePool.FileExists(FullIncFilename) then begin
              Fail('[20231230132715] Namespaced unit "'+FullFilename+'" includes missing "'+IncFilename+'"');
            end;
          end else begin
            FoundFilename:=CodeToolBoss.DirectoryCachePool.FindIncludeFileInDirectory(Dir,IncFilename);
            if FoundFilename='' then
              FoundFilename:=CodeToolBoss.DirectoryCachePool.FindIncludeFileInCompletePath(Dir,IncFilename);
            if FoundFilename<>'' then
              continue;
            if not FilenameIsPascalUnit(IncFilename) then begin
              Fail('[20231230132721] Namespaced unit "'+FullFilename+'" includes missing "'+IncFilename+'"');
            end;
            CurUnitName:=ExtractFileNameOnly(IncFilename);
            FoundFilename:=CodeToolBoss.DirectoryCachePool.FindUnitInUnitLinks('',CurUnitName);
            if FoundFilename<>'' then begin
              Fail('Namespaced unit "'+FullFilename+'" includes file "'+IncFilename+'", not found via FindIncludeFileInCompletePath, but found via UnitLinks');
            end else begin
              debugln('Note: Namespaced unit "'+FullFilename+'" includes missing file "'+IncFilename+'"');
            end;
          end;
        end;
      end;
    end;
  end;

begin
  UnitSet:=CodeToolBoss.GetUnitSetForDirectory('');
  if UnitSet=nil then Fail('GetUnitSetForDirectory returned nil');
  FPCSrcDir:=ChompPathDelim(UnitSet.FPCSourceDirectory);
  if FPCSrcDir='' then Fail('UnitSet.FPCSourceDirectory empty');
  if not DirectoryExists(FPCSrcDir) then
    Fail('UnitSet.FPCSourceDirectory not found: "'+FPCSrcDir+'"');
  Traverse(FPCSrcDir,0,-1);
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_Program;
begin
  Add([
  'program nsA.dots;',
  'var Red: TBird;',
  'begin',
  '  NSA . dots . Red{declaration:red}:=3',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_ProgLocalVsUses;
var
  DotsUnit: TCodeBuffer;
begin
  DotsUnit:=nil;
  try
    DotsUnit:=CodeToolBoss.CreateFile('nsA.dots.pp');
    DotsUnit.Source:='unit nsa.dots;'+LineEnding
      +'interface'+LineEnding
      +'type Size = word;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartProgram;
    Add([
    'uses nsA.dots;',
    'type',
    '  TWing = record',
    '    Size: word;',
    '  end;',
    '  TBird = record',
    '    DoTs: TWing;',
    '  end;',
    'var NSA: TBird;',
    'begin',
    '  NSA.dots.Size{declaration:twing.Size}:=3',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if DotsUnit<>nil then
      DotsUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_UnitIntfVsUses;
var
  DotsUnit: TCodeBuffer;
begin
  DotsUnit:=nil;
  try
    DotsUnit:=CodeToolBoss.CreateFile('nsA.dots.pp');
    DotsUnit.Source:='unit nsa.dots;'+LineEnding
      +'interface'+LineEnding
      +'type Size = word;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartUnit;
    Add([
    'uses nsA.dots;',
    'type',
    '  TWing = record',
    '    Size: word;',
    '  end;',
    '  TBird = record',
    '    DoTs: TWing;',
    '  end;',
    'var NSA: TBird;',
    'implementation',
    'begin',
    '  NSA.dots.Size{declaration:test1.twing.Size}:=3',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if DotsUnit<>nil then
      DotsUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_UnitImplVsIntfUses;
var
  DotsUnit: TCodeBuffer;
begin
  DotsUnit:=nil;
  try
    DotsUnit:=CodeToolBoss.CreateFile('nsA.dots.pp');
    DotsUnit.Source:='unit nsa.dots;'+LineEnding
      +'interface'+LineEnding
      +'type Size = word;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartUnit;
    Add([
    'uses nsA.dots;',
    'implementation',
    'type',
    '  TWing = record',
    '    Size: word;',
    '  end;',
    '  TBird = record',
    '    DoTs: TWing;',
    '  end;',
    'var NSA: TBird;',
    'begin',
    '  NSA.dots.Size{declaration:twing.Size}:=3',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if DotsUnit<>nil then
      DotsUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_UnitImplVsImplUses;
var
  DotsUnit: TCodeBuffer;
begin
  DotsUnit:=nil;
  try
    DotsUnit:=CodeToolBoss.CreateFile('nsA.dots.pp');
    DotsUnit.Source:='unit nsa.dots;'+LineEnding
      +'interface'+LineEnding
      +'type Size = word;'+LineEnding
      +'implementation'+LineEnding
      +'end.';

    StartUnit;
    Add([
    'implementation',
    'uses nsA.dots;',
    'type',
    '  TWing = record',
    '    Size: word;',
    '  end;',
    '  TBird = record',
    '    DoTs: TWing;',
    '  end;',
    'var NSA: TBird;',
    'begin',
    '  NSA.dots.Size{declaration:twing.Size}:=3',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    if DotsUnit<>nil then
      DotsUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestDirectoyCache_NS_FN_DottedUses;
var
  DotsUnit: TCodeBuffer;
  aUnitName, InFile, Filename: String;
begin
  AddNameSpace('nsA');
  DotsUnit:=CodeToolBoss.CreateFile('nsA.foo.bar.pp');
  try
    aUnitName:='foo.bar';
    InFile:='';
    Filename:=CodeToolBoss.DirectoryCachePool.FindUnitSourceInCompletePath('',aUnitName,InFile);
    AssertEquals('nsA.foo.bar.pp',Filename);
  finally
    DotsUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_FN_DottedUses;
var
  DotsUnit: TCodeBuffer;
begin
  AddNameSpace('nsA');
  DotsUnit:=CodeToolBoss.CreateFile('nsA.foo.bar.pp');
  try
    DotsUnit.Source:=LinesToStr([
      'unit nsA.Foo.Bar;',
      'interface',
      'var Size: word;',
      'implementation',
      'end.']);

    StartUnit;
    Add([
    'implementation',
    'uses foo.bar;',
    'begin',
    '  Size{declaration:nsA.foo.bar.Size}:=1',
    '  foo.bar.Size{declaration:nsA.foo.bar.Size}:=2',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    DotsUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_MultiDottedUses;
var
  RedGreenUnit, RedGreenBlueUnit, RedGreenBlueGrayUnit: TCodeBuffer;
begin
  RedGreenUnit:=CodeToolBoss.CreateFile('red.green.pp');
  RedGreenBlueUnit:=CodeToolBoss.CreateFile('red.green.blue.pp');
  RedGreenBlueGrayUnit:=CodeToolBoss.CreateFile('red.green.blue.gray.pp');
  try
    RedGreenUnit.Source:=LinesToStr([
      'unit Red.Green;',
      'interface',
      'var Two, Size, Red, Green, Blue, Gray: word;',
      'implementation',
      'end.']);
    RedGreenBlueUnit.Source:=LinesToStr([
      'unit Red.Green.Blue;',
      'interface',
      'var Three, Size, Red, Green, Blue, Gray: word;',
      'implementation',
      'end.']);
    RedGreenBlueGrayUnit.Source:=LinesToStr([
      'unit Red.Green.Blue.Gray;',
      'interface',
      'var One, Size, Red, Green, Blue, Gray: word;',
      'implementation',
      'end.']);

    Add([
    'unit Red;',
    '{$mode objfpc}{$H+}',
    'interface',
    'uses',
    '  Red.Green,',
    '  Red.Green.Blue,',
    '  Red.Green.Blue.Gray;',
    'var Size: word;',
    'implementation',
    'begin',
    '  Red{declaration:red.red:1}.Size:=1;',
    '  Red.Green{declaration!:red.red.green:5}.Size:=2;',
    '  Red{declaration!:red.red:5}.Green.Size:=3;',
    '  Red.Green.Blue{declaration:red.red.green.blue:6}.Size:=4;',
    '  Red.Green{declaration!:red.red.green:6}.Blue.Size:=5;',
    '  Red{declaration!:red.red:6}.Green.Blue.Size:=6;',
    '  Red.Green.Blue.Gray{declaration:red.red.green.blue.gray:7}.Size:=4;',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    RedGreenUnit.IsDeleted:=true;
    RedGreenBlueUnit.IsDeleted:=true;
    RedGreenBlueGrayUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_MultiDottedPrg;
var
  RedUnit, RedRedUnit: TCodeBuffer;
begin
  RedUnit:=CodeToolBoss.CreateFile('red.pp');
  RedRedUnit:=CodeToolBoss.CreateFile('red.red.pp');
  try
    RedUnit.Source:=LinesToStr([
      'unit Red;',
      'interface',
      'var Red, RedCol: word;',
      'implementation',
      'end.']);
    RedRedUnit.Source:=LinesToStr([
      'unit Red.Red;',
      'interface',
      'var Red, RedCol: word;',
      'implementation',
      'end.']);

    Add([
    'program Red.',
    '  Red.',
    '  Red;',
    '{$mode objfpc}{$H+}',
    'uses',
    '  Red,',
    '  Red.',
    '    Red;',
    'var RedCol: word;',
    'begin',
    '  Red{declaration!:red.red.red.red:6}.RedCol{declaration!:red.redcol}:=1;',
    '  Red.Red{declaration!:red.red.red.red.red:8}.RedCol{declaration!:red.red.redcol}:=2;',
    '  Red{declaration!:red.red.red.red:7}.Red.RedCol:=3;',
    '  Red.Red.Red{declaration!:red.red.red:3}.RedCol{declaration!:redcol}:=4;',
    '  Red.Red{declaration!:red.red.red:2}.Red.RedCol:=5;',
    '  Red{declaration!:red.red.red:1}.Red.Red.RedCol:=6;',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    RedUnit.IsDeleted:=true;
    RedRedUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_NS_UsesClause;
var
  PlainUnit, RedGreenUnit, RedGreenBlueUnit, OmittedUnit, SubDottedUnit,
    AmpUnit, AdjCode, PkgCode: TCodeBuffer;

  procedure FindPosInCode(aCode: TCodeBuffer; const Needle: string;
    Offset: integer; out X, Y: integer);
  var
    p: SizeInt;
  begin
    p:=Pos(Needle,aCode.Source);
    AssertTrue('Missing snippet "'+Needle+'"',p>0);
    AssertEquals('Non-unique snippet "'+Needle+'"',0,PosEx(Needle,aCode.Source,p+1));
    aCode.AbsoluteToLineCol(p+Offset,Y,X);
  end;

  procedure CheckUsesJump(aCode: TCodeBuffer; const Needle: string;
    Offset: integer; ExpectedCode: TCodeBuffer; Flags: TFindSmartFlags;
    ExpectedX, ExpectedY: integer);
  var
    X, Y, NewX, NewY, NewTopLine, BlockTopLine, BlockBottomLine: integer;
    NewCode: TCodeBuffer;
    Desc: string;
  begin
    FindPosInCode(aCode,Needle,Offset,X,Y);
    Desc:='"'+Needle+'"+'+IntToStr(Offset)+' ('+IntToStr(Y)+','+IntToStr(X)+')';
    if not CodeToolBoss.FindDeclaration(aCode,X,Y,NewCode,NewX,NewY,
      NewTopLine,BlockTopLine,BlockBottomLine,Flags)
    then
      Fail('FindDeclaration failed at '+Desc+': '+CodeToolBoss.ErrorMessage);
    AssertEquals('Target file at '+Desc,ExpectedCode.Filename,NewCode.Filename);
    AssertEquals('Target X at '+Desc,ExpectedX,NewX);
    AssertEquals('Target Y at '+Desc,ExpectedY,NewY);
    AssertEquals('BlockTopLine at '+Desc,NewY,BlockTopLine);
    AssertEquals('BlockBottomLine at '+Desc,NewY,BlockBottomLine);
  end;

  procedure CheckNoJump(aCode: TCodeBuffer; const Needle: string;
    Offset: integer; Flags: TFindSmartFlags);
  var
    X, Y, NewX, NewY, NewTopLine, BlockTopLine, BlockBottomLine: integer;
    NewCode: TCodeBuffer;
  begin
    FindPosInCode(aCode,Needle,Offset,X,Y);
    CodeToolBoss.ClearError;
    if CodeToolBoss.FindDeclaration(aCode,X,Y,NewCode,NewX,NewY,
      NewTopLine,BlockTopLine,BlockBottomLine,Flags)
    then
      Fail('Expected FindDeclaration=False at "'+Needle+'"+'+IntToStr(Offset)
        +', but jumped to '+NewCode.Filename+'('+IntToStr(NewY)+','+IntToStr(NewX)+')');
  end;

  procedure CheckTwoStepJumpFromBody(aCode: TCodeBuffer; const Needle: string;
    Offset: integer; ExpectedUsesLine: integer; ExpectedUnit: TCodeBuffer);
  var
    X, Y, UsesX, UsesY, NewX, NewY, NewTopLine, BlockTopLine, BlockBottomLine: integer;
    UsesCode, NewCode: TCodeBuffer;
    Desc: string;
  begin
    FindPosInCode(aCode,Needle,Offset,X,Y);
    Desc:='step 1 at "'+Needle+'"+'+IntToStr(Offset);
    if not CodeToolBoss.FindDeclaration(aCode,X,Y,UsesCode,UsesX,UsesY,
      NewTopLine,BlockTopLine,BlockBottomLine)
    then
      Fail('FindDeclaration failed '+Desc+': '+CodeToolBoss.ErrorMessage);
    AssertEquals('Step 1 stays in source file ('+Desc+')',aCode.Filename,UsesCode.Filename);
    AssertEquals('Step 1 jumps to uses line ('+Desc+')',ExpectedUsesLine,UsesY);

    Desc:='step 2 from uses ('+IntToStr(UsesY)+','+IntToStr(UsesX)+')';
    if not CodeToolBoss.FindDeclaration(UsesCode,UsesX,UsesY,NewCode,NewX,NewY,
      NewTopLine,BlockTopLine,BlockBottomLine)
    then
      Fail('FindDeclaration failed '+Desc+': '+CodeToolBoss.ErrorMessage);
    AssertEquals('Step 2 jumps to unit ('+Desc+')',ExpectedUnit.Filename,NewCode.Filename);
    AssertEquals('Step 2 X ('+Desc+')',1,NewX);
    AssertEquals('Step 2 Y ('+Desc+')',1,NewY);
  end;

begin
  AddNameSpace('OmittedNS');
  PlainUnit:=CodeToolBoss.CreateFile('plainunit.pp');
  RedGreenUnit:=CodeToolBoss.CreateFile('red.green.pp');
  RedGreenBlueUnit:=CodeToolBoss.CreateFile('red.green.blue.pp');
  OmittedUnit:=CodeToolBoss.CreateFile('omittedns.foo.bar.pp');
  SubDottedUnit:=CodeToolBoss.CreateFile('sub_dotted.pp');
  AmpUnit:=CodeToolBoss.CreateFile('unit.type.end.pp');
  AdjCode:=CodeToolBoss.CreateFile('testadjcomments.pas');
  PkgCode:=CodeToolBoss.CreateFile('testpkg_dotted.dpk');
  try
    PlainUnit.Source:=LinesToStr([
      'unit PlainUnit;',
      'interface',
      'var PlainVal: word;',
      'implementation',
      'end.']);
    RedGreenUnit.Source:=LinesToStr([
      'unit Red.Green;',
      'interface',
      'var Two: word;',
      'implementation',
      'end.']);
    RedGreenBlueUnit.Source:=LinesToStr([
      'unit Red.Green.Blue;',
      'interface',
      'var Three: word;',
      'implementation',
      'end.']);
    OmittedUnit.Source:=LinesToStr([
      'unit OmittedNS.Foo.Bar;',
      'interface',
      'var OmittedVal: word;',
      'implementation',
      'end.']);
    SubDottedUnit.Source:=LinesToStr([
      'unit Sub.Dotted;',
      'interface',
      'var SubVal: word;',
      'implementation',
      'end.']);
    AmpUnit.Source:=LinesToStr([
      'unit &unit.&type.&end;',
      'interface',
      'var AmpVal: word;',
      'implementation',
      'end.']);

    Add([
      'unit TestUsesNS;',
      '{$mode objfpc}{$H+}',
      'interface',
      'uses',
      '  {LeadComment} Red.Green,',
      '  Red.',
      '    Green {MidComment}.Blue {TrailComment},',
      '  Sub.Dotted in ''sub_dotted.pp'';',
      'type',
      '  TIntfType = integer;',
      'implementation',
      'uses',
      '  {TIntfType} Foo.Bar,',
      '  &unit.&type.&end // LineComment',
      '  ;',
      'begin',
      '  Red.Green.Blue.Three:=3;',
      'end.',
      '']);
    DoParseModule(Code,FMainTool);

    // Every namespace prefix, dot, clear name, and identifier-end position in uses
    CheckUsesJump(Code,'Red.Green,',0,RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Red.Green,',2,RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Red.Green,',3,RedGreenUnit,DefaultFindSmartFlags,1,1); // on '.'
    CheckUsesJump(Code,'Red.Green,',4,RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Red.Green,',9,RedGreenUnit,DefaultFindSmartFlags,1,1); // at 'Green|'

    // fsfSearchSourceName (used by FindMainDeclaration and CodeHelp) jumps to unit header name
    CheckUsesJump(Code,'Red.Green,',0,RedGreenUnit,
      [fsfFindMainDeclaration,fsfSearchSourceName],6,1);
    CheckUsesJump(Code,'Red.Green,',3,RedGreenUnit,
      [fsfFindMainDeclaration,fsfSearchSourceName],6,1);
    CheckUsesJump(Code,'Red.Green,',4,RedGreenUnit,
      [fsfFindMainDeclaration,fsfSearchSourceName],6,1);

    // Multi-line multi-dotted unit in uses: first prefix, second prefix, clear name
    CheckUsesJump(Code,'  Red.'+LineEnding,2,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'  Red.'+LineEnding,5,RedGreenBlueUnit,DefaultFindSmartFlags,1,1); // on '.'
    CheckUsesJump(Code,'    Green {MidComment}.Blue',4,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'    Green {MidComment}.Blue',22,RedGreenBlueUnit,DefaultFindSmartFlags,1,1); // on second '.'
    CheckUsesJump(Code,'    Green {MidComment}.Blue',23,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'    Green {MidComment}.Blue',27,RedGreenBlueUnit,DefaultFindSmartFlags,1,1); // at 'Blue|'

    // Dotted unit with "in 'filename'" clause: prefix, dot, clear name, end of clear name, 'in', literal
    CheckUsesJump(Code,'Sub.Dotted in ''sub_dotted.pp''',0,SubDottedUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Sub.Dotted in ''sub_dotted.pp''',3,SubDottedUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Sub.Dotted in ''sub_dotted.pp''',4,SubDottedUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Sub.Dotted in ''sub_dotted.pp''',10,SubDottedUnit,DefaultFindSmartFlags,1,1); // 'Dotted|'
    CheckUsesJump(Code,'Sub.Dotted in ''sub_dotted.pp''',11,SubDottedUnit,DefaultFindSmartFlags,1,1); // 'in'
    CheckUsesJump(Code,'Sub.Dotted in ''sub_dotted.pp''',15,SubDottedUnit,DefaultFindSmartFlags,1,1); // inside string

    // Omitted default namespace (-FNOmittedNS) with dotted suffix in implementation uses
    CheckUsesJump(Code,'Foo.Bar,',0,OmittedUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Foo.Bar,',3,OmittedUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'Foo.Bar,',4,OmittedUnit,DefaultFindSmartFlags,1,1);

    // Ampersand-escaped namespace and clear-name segments
    CheckUsesJump(Code,'&unit.&type.&end',0,AmpUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'&unit.&type.&end',1,AmpUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'&unit.&type.&end',6,AmpUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(Code,'&unit.&type.&end',12,AmpUnit,DefaultFindSmartFlags,1,1);

    // Keywords, comments, and trailing whitespace in uses must not jump to a unit
    CheckNoJump(Code,'uses'+LineEnding+'  {LeadComment}',0,DefaultFindSmartFlags);
    CheckNoJump(Code,'{LeadComment}',0,DefaultFindSmartFlags);
    CheckNoJump(Code,'{LeadComment}',2,DefaultFindSmartFlags);
    CheckNoJump(Code,'{MidComment}',2,DefaultFindSmartFlags);
    CheckUsesJump(Code,'Blue {TrailComment}',4,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckNoJump(Code,'Blue {TrailComment}',5,DefaultFindSmartFlags); // after space, on '{'
    CheckNoJump(Code,'{TrailComment}',2,DefaultFindSmartFlags);
    CheckNoJump(Code,'{TIntfType}',2,DefaultFindSmartFlags);
    CheckUsesJump(Code,'&end // LineComment',4,AmpUnit,DefaultFindSmartFlags,1,1);
    CheckNoJump(Code,'&end // LineComment',5,DefaultFindSmartFlags); // after space, on '/'
    CheckNoJump(Code,'// LineComment',4,DefaultFindSmartFlags);
    // With fsfSearchInComments enabled, comments inside uses still resolve identifiers in scope
    CheckUsesJump(Code,'{TIntfType}',1,Code,
      DefaultFindSmartFlags+[fsfSearchInComments],3,10);

    // Adjacent comments without whitespace: caret at identifier/literal end (CleanPos=CommentStart)
    // must still jump (used by Rename/FindReferences and FindDeclaration without fsfSearchInComments),
    // while positions strictly inside the comment (CleanPos>CommentStart) must not jump.
    AdjCode.Source:=LinesToStr([
      'unit TestAdjComments;',
      '{$mode objfpc}{$H+}',
      'interface',
      'uses',
      '  {BeforePlain}PlainUnit{AfterBrace},',
      '  Red{AfterPrefix}.{AfterDot}Green(*AfterParen*),',
      '  Sub.Dotted in ''sub_dotted.pp''//AfterLine',
      '  ;',
      'implementation',
      'end.']);
    CheckNoJump(AdjCode,'{BeforePlain}PlainUnit',0,DefaultFindSmartFlags);
    CheckNoJump(AdjCode,'{BeforePlain}PlainUnit',1,DefaultFindSmartFlags);
    CheckUsesJump(AdjCode,'{BeforePlain}PlainUnit',13,PlainUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(AdjCode,'PlainUnit{AfterBrace}',9,PlainUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(AdjCode,'PlainUnit{AfterBrace}',9,PlainUnit,
      [fsfFindMainDeclaration,fsfSearchSourceName],6,1);
    CheckNoJump(AdjCode,'PlainUnit{AfterBrace}',10,DefaultFindSmartFlags);

    CheckUsesJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',0,
      RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',3,
      RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',3,
      RedGreenUnit,[fsfFindMainDeclaration,fsfSearchSourceName],6,1);
    CheckNoJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',4,
      DefaultFindSmartFlags);
    CheckUsesJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',16,
      RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',17,
      RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckNoJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',18,
      DefaultFindSmartFlags);
    CheckUsesJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',27,
      RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',32,
      RedGreenUnit,DefaultFindSmartFlags,1,1);
    CheckNoJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',33,
      DefaultFindSmartFlags);
    CheckNoJump(AdjCode,'Red{AfterPrefix}.{AfterDot}Green(*AfterParen*)',34,
      DefaultFindSmartFlags);

    CheckUsesJump(AdjCode,'Sub.Dotted in ''sub_dotted.pp''//AfterLine',29,
      SubDottedUnit,DefaultFindSmartFlags,1,1);
    CheckNoJump(AdjCode,'Sub.Dotted in ''sub_dotted.pp''//AfterLine',30,
      DefaultFindSmartFlags);
    CheckNoJump(AdjCode,'Sub.Dotted in ''sub_dotted.pp''//AfterLine',31,
      DefaultFindSmartFlags);

    // Two-step navigation from qualified unit prefix in code body -> uses -> target unit
    CheckTwoStepJumpFromBody(Code,'Red.Green.Blue.Three',0,6,RedGreenBlueUnit);
    CheckTwoStepJumpFromBody(Code,'Red.Green.Blue.Three',4,7,RedGreenBlueUnit);
    CheckTwoStepJumpFromBody(Code,'Red.Green.Blue.Three',10,7,RedGreenBlueUnit);

    // Delphi package contains section with dotted units
    PkgCode.Source:=LinesToStr([
      'package testpkg_dotted;',
      'uses Red.Green;',
      'contains',
      '  Red.Green.Blue,',
      '  Sub.Dotted in ''sub_dotted.pp'';',
      'end.']);
    CheckNoJump(PkgCode,'contains',0,DefaultFindSmartFlags);
    CheckUsesJump(PkgCode,'Red.Green.Blue,',0,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(PkgCode,'Red.Green.Blue,',4,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(PkgCode,'Red.Green.Blue,',10,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(PkgCode,'Red.Green.Blue,',14,RedGreenBlueUnit,DefaultFindSmartFlags,1,1);
    CheckUsesJump(PkgCode,'Sub.Dotted in ''sub_dotted.pp'';',0,SubDottedUnit,
      [fsfFindMainDeclaration,fsfSearchSourceName],6,1);
    CheckUsesJump(PkgCode,'Sub.Dotted in ''sub_dotted.pp'';',29,SubDottedUnit,
      DefaultFindSmartFlags,1,1);
  finally
    PlainUnit.IsDeleted:=true;
    RedGreenUnit.IsDeleted:=true;
    RedGreenBlueUnit.IsDeleted:=true;
    OmittedUnit.IsDeleted:=true;
    SubDottedUnit.IsDeleted:=true;
    AmpUnit.IsDeleted:=true;
    AdjCode.IsDeleted:=true;
    PkgCode.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestGatherIdentifier_NS_MultiDottedUses;
var
  RedUnit, RedRedUnit: TCodeBuffer;
begin
  RedUnit:=CodeToolBoss.CreateFile('red.pp');
  RedRedUnit:=CodeToolBoss.CreateFile('red.red.pp');
  try
    RedUnit.Source:=LinesToStr([
      'unit Red;',
      'interface',
      'var Red, RedCol, Roll: word;',
      'implementation',
      'end.']);
    RedRedUnit.Source:=LinesToStr([
      'unit Red.Red;',
      'interface',
      'var Red, RedCol, Run: word;',
      'implementation',
      'end.']);

    Add([
    'program Red.',
    '  Red.',
    '  Red;',
    '{$mode objfpc}{$H+}',
    'uses',
    '  Red,',
    '  Red.',
    '    Red;',
    'var RedCol, Rap: word;',
    'begin',
    '  R{completion:Red.Red.Red,Red,Red.Red,RedCol,Rap};',
    '  Red.R{completion:Red.Red,Red,RedCol,Roll};',
    '  Red.Red.R{completion:Red,RedCol,Run};',
    '  Red.Red.Red.R{completion:RedCol,Rap};',
    'end.',
    '']);
    FindDeclarations(Code);
  finally
    RedUnit.IsDeleted:=true;
    RedRedUnit.IsDeleted:=true;
  end;
end;

procedure TTestFindDeclaration.TestFindDeclaration_Directive_OperatorIn;
begin
  StartProgram;
  Add([
  'type',
  '  { optimizer }',
  '  toptimizerswitch = (cs_opt_none,',
  '    cs_opt_use_load_modify_store',
  '  );',
  '  toptimizerswitches = set of toptimizerswitch;',
  'const',
  '  supported_optimizerswitches = [cs_opt_use_load_modify_store];',
  'var',
  '  o: TObject;',
  'begin',
  '{$if (cs_opt_use_load_modify_store in supported_optimizerswitches)}',
  '{$endif}',
  '  o.classinfo{declaration:System.TObject.ClassInfo}',
  'end.',
  '']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_Scope;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  TWing = record',
  '    Size: word;',
  '  end;',
  'var',
  '  a{#ga}: word;',
  '  w: TWing;',
  'begin',
  '  a{@ga}:=1;',
  '  begin',
  '    a{@ga}:=2;',
  '    var a{#ia} := a{@ga}+1;',
  '    a{@ia}:=3;',
  '    begin',
  '      var a{#ja}: longint := SizeOf(a{@ja});',
  '      a{@ja}:=4;',
  '    end;',
  '    a{@ia}:=5;',
  '  end;',
  '  a{@ga}:=6;',
  '  repeat',
  '    var a{#ra}: word;',
  '    a{@ra}:=7;',
  '  until a{@ga}=8;',
  '  if a{@ga}=1 then',
  '    var a{#ta} := a{@ga}',
  '  else',
  '    a{@ga}:=9;',
  '  with w do begin',
  '    var b{#wb} := Size{declaration:TWing.Size};',
  '    var Size{#ws} := b{@wb};',
  '    Size{@ws}:=10;',
  '  end;',
  '  var c{#c}, d{#d}: word;',
  '  c{@c}:=d{@d};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_InferredType;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  TEnum = (red, green);',
  '  TBird = class',
  '    Size: word;',
  '    constructor Create;',
  '    function GetSize: int64;',
  '  end;',
  'constructor TBird.Create;',
  'begin',
  'end;',
  'function TBird.GetSize: int64;',
  'begin',
  'end;',
  'begin',
  '  var i := 3;',
  '  var c := 3000000000;',
  '  var l := -3000000000;',
  '  var h := $123456789;',
  '  var r := 1.5;',
  '  var s := ''abc'';',
  '  var k := ''a'';',
  '  var b := true;',
  '  var e := red;',
  '  var o := TBird.Create;',
  '  var g := o.GetSize;',
  '  var z := o.Size{declaration:TBird.Size};',
  '  var o2 := o;',
  '  const n = 3;',
  '  var m := n;',
  '  o2.Size{declaration:TBird.Size}:=3;',
  '  v1{guesstype:LongInt} := i;',
  '  v2{guesstype:Cardinal} := c;',
  '  v3{guesstype:Int64} := l;',
  '  v4{guesstype:Int64} := h;',
  '  v5{guesstype:Extended} := r;',
  '  v6{guesstype:String} := s;',
  '  v7{guesstype:Char} := k;',
  '  v8{guesstype:Boolean} := b;',
  '  v9{guesstype:TEnum} := e;',
  '  v10{guesstype:TBird} := o2;',
  '  v11{guesstype:Int64} := g;',
  '  v12{guesstype:Word} := z;',
  '  v13{guesstype:LongInt} := m;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_For;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  TEnum = (red, green);',
  'var',
  '  i{#gi}: word;',
  'begin',
  '  for var i{#i} := i{@gi} to i{@gi}+1 do begin',
  '    i{@i};',
  '    v1{guesstype:Word} := i;',
  '  end;',
  '  i{@gi}:=1;',
  '  for var j := 1 to 3 do',
  '    v2{guesstype:LongInt} := j;',
  '  for var k := red to green do',
  '    v3{guesstype:TEnum} := k;',
  '  for var i{#i2}: byte := 3 downto i{@gi} do',
  '    i{@i2};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_ForIn;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  TEnum = (red, green);',
  '  TEnums = set of TEnum;',
  '  TBird = class',
  '    Size: word;',
  '  end;',
  '  TBirdEnumerator = class',
  '    function GetCurrent: TBird;',
  '    function MoveNext: boolean;',
  '    property Current: TBird read GetCurrent;',
  '  end;',
  '  TFlock = class',
  '    function GetEnumerator: TBirdEnumerator;',
  '  end;',
  'var',
  '  Flock: TFlock;',
  '  Arr: array of TBird;',
  '  Enums: TEnums;',
  '  s: string;',
  '  x{#gx}: TFlock;',
  'begin',
  '  for var b in Flock do',
  '    b.Size{declaration:TBird.Size}:=1;',
  '  for var x{#x} in x{@gx} do',
  '    x{@x}.Size{declaration:TBird.Size}:=2;',
  '  for var a in Arr do',
  '    a.Size{declaration:TBird.Size}:=3;',
  '  for var e in Enums do',
  '    v1{guesstype:TEnum} := e;',
  '  for var c in s do',
  '    v2{guesstype:Char} := c;',
  '  for var f in TEnum do',
  '    v3{guesstype:TEnum} := f;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_ForIn_Operator;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  TBird = class',
  '    Size: word;',
  '  end;',
  '  TBirdEnumerator = class',
  '    function MoveNext: boolean; enumerator MoveNext;',
  '    function GetItem: TBird;',
  '    property Item: TBird read GetItem; enumerator Current;',
  '  end;',
  '  TFlock = record',
  '    Count: word;',
  '  end;',
  'operator enumerator(const f: TFlock): TBirdEnumerator;',
  'begin',
  'end;',
  'var',
  '  Flock: TFlock;',
  'begin',
  '  for var b in Flock do',
  '    b.Size{declaration:TBird.Size}:=1;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_ForIn_Generic;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  generic TEnumerator<T> = class',
  '    function GetCurrent: T;',
  '    function MoveNext: boolean;',
  '    property Current: T read GetCurrent;',
  '  end;',
  '  generic TList<T> = class',
  '  public type',
  '    TMyEnumerator = specialize TEnumerator<T>;',
  '  public',
  '    constructor Create;',
  '    function GetEnumerator: TMyEnumerator;',
  '    function First: T;',
  '  end;',
  '  TBird = class',
  '    Size: word;',
  '  end;',
  '  TBirdList = specialize TList<TBird>;',
  'constructor TList.Create;',
  'begin',
  'end;',
  'var',
  '  Birds: TBirdList;',
  '  Birds2: specialize TList<TBird>;',
  'begin',
  '  for var b in Birds do',
  '    b.Size{declaration:TBird.Size}:=1;',
  '  for var b2 in Birds2 do',
  '    b2.Size{declaration:TBird.Size}:=1;',
  '  var c := Birds.First;',
  '  c.Size{declaration:TBird.Size}:=2;',
  '  var l := TBirdList.Create;',
  '  l.First.Size{declaration:TBird.Size}:=3;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_ArrayConstructor;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  TEnum = (red, green);',
  '  TEnums = set of TEnum;',
  '  TBird = class',
  '    Size: word;',
  '  end;',
  'var',
  '  Bird: TBird;',
  'begin',
  '  var a := [1,2];',
  '  v1{guesstype:LongInt} := a[0];',
  '  var b := [Bird,Bird];',
  '  b[0].Size{declaration:TBird.Size}:=1;',
  '  for var c in [Bird] do',
  '    c.Size{declaration:TBird.Size}:=2;',
  '  for var d in [1,2] do',
  '    v2{guesstype:LongInt} := d;',
  '  for var f in [red] do',
  '    v4{guesstype:TEnum} := f;',
  '  var e := [red];',
  '  v3{guesstype:TEnum} := e[0];',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineVar_SmartHint;

  procedure CheckHint(const MarkerName, Expected: string);
  var
    Marker: TFDMarker;
    CursorPos: TCodeXYPosition;
    Hint: string;
  begin
    Marker:=FindMarker(MarkerName,'#');
    AssertNotNull('missing marker #'+MarkerName,Marker);
    MainTool.CleanPosToCaret(Marker.NameStartPos,CursorPos);
    Hint:=CodeToolBoss.FindSmartHint(Code,CursorPos.X,CursorPos.Y);
    if Pos(LowerCase(Expected),LowerCase(Hint))<1 then
      Fail('hint of #'+MarkerName+': expected "'+Expected+'", but found "'+Hint+'"');
  end;

begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'begin',
  '  var a{#a} := 3;',
  '  const b{#b} = 4;',
  '  var c{#c}: word := 5;',
  'end.']);
  ParseSimpleMarkers(Code);
  CheckHint('a','var a: LongInt');
  CheckHint('b','const b = 4');
  CheckHint('c','var c: word');
end;

procedure TTestFindDeclaration.TestFindReferences_InlineVar;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'var',
  '  a{#=ga}{@ga}: word;',
  'begin',
  '  a{@ga}:=1;',
  '  begin',
  '    var a{#=ia}{@ia} := a{@ga};',
  '    a{@ia}:=a{@ia}+1;',
  '  end;',
  '  for var a{#=fa}{@fa} := a{@ga} to 3 do',
  '    a{@fa};',
  '  a{@ga}:=2;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineConst_Scope;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'const',
  '  a{#ga} = 1;',
  'var',
  '  x: word;',
  'begin',
  '  x:=a{@ga};',
  '  begin',
  '    const a{#ia} = a{@ga}+1;',
  '    x:=a{@ia};',
  '    const b{#b}: word = a{@ia};',
  '    begin',
  '      const a{#ja} = 3;',
  '      x:=a{@ja}+b{@b};',
  '    end;',
  '    x:=a{@ia};',
  '  end;',
  '  if x=1 then',
  '    const a{#ta} = a{@ga}',
  '  else',
  '    x:=a{@ga};',
  '  x:=a{@ga};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_InlineConst_InferredType;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'type',
  '  TEnum = (red, green);',
  'begin',
  '  const i = 3;',
  '  const c = 3000000000;',
  '  const l = -3000000000;',
  '  const r = 1.5;',
  '  const s = ''abc'';',
  '  const b = true;',
  '  const e = red;',
  '  const w: word = 4;',
  '  v1{guesstype:Integer} := i;',
  '  v2{guesstype:Cardinal} := c;',
  '  v3{guesstype:Int64} := l;',
  '  v4{guesstype:Extended} := r;',
  '  v5{guesstype:String} := s;',
  '  v6{guesstype:Boolean} := b;',
  '  v7{guesstype:TEnum} := e;',
  '  v8{guesstype:Word} := w;',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindReferences_InlineConst;
begin
  StartProgram;
  Add([
  '{$modeswitch inlinevars}',
  'const',
  '  a{#=ga}{@ga} = 1;',
  'var',
  '  x: word;',
  'begin',
  '  x:=a{@ga};',
  '  begin',
  '    const a{#=ia}{@ia} = a{@ga};',
  '    x:=a{@ia}+a{@ia};',
  '  end;',
  '  x:=a{@ga};',
  'end.']);
  FindDeclarations(Code);
end;

procedure TTestFindDeclaration.TestFindDeclaration_FPCTests;
begin
  TestFiles('fpctests');
end;

procedure TTestFindDeclaration.TestFindDeclaration_LazTests;
begin
  TestFiles('laztests');
end;

procedure TTestFindDeclaration.TestFindDeclaration_LazTestsBugs;
begin
  TestFiles('laztests', 'b*.p*');
end;

initialization
  RegisterTests([TTestFindDeclaration]);
end.

