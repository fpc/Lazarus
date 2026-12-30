{
 Test all with:
   ./runtests --format=plain --suite=TTestPascalParser

 Test specific with:
   ./runtests --format=plain --suite=TestRecord_ClassOperators
}
unit TestPascalParser;

{$i runtestscodetools.inc}

interface

uses
  Classes, SysUtils, math,
  // FPCUnit
  FPCUnit, TestRegistry,
  // LazUtils
  LazLoggerBase,
  // CodeTools
  CodeToolManager, CodeCache, CodeAtom, CodeTree, BasicCodeTools, PascalParserTool, DefineTemplates, ExprEval,
  // (project)
  TestGlobals;

type

  { TCustomTestPascalParser }

  TCustomTestPascalParser = class(TTestCase)
  private
    FCode: TCodeBuffer;
  protected
    VirtualDirAdditions: TDefineTemplate;
    NameSpaceDefine: TDefineTemplate;
    procedure SetUp; override;
    procedure TearDown; override;
    procedure DoParseModule(aCode: TCodeBuffer; out Tool: TCodeTool);
    function GetVirtualDirAdditions: TDefineTemplate;
    procedure AddNameSpace(aNameSpaces: string); virtual;
  public
    procedure Add(const s: string);
    procedure Add(Args: array of const);
    procedure StartUnit;
    function StartProgram: boolean; virtual;
    procedure ParseModule;
    procedure CheckParseError(const CursorPos: TCodeXYPosition; Msg: string);
    procedure WriteSource(CleanPos: integer; Tool: TCodeTool);
    procedure WriteSource(const CursorPos: TCodeXYPosition);
    property Code: TCodeBuffer read FCode;
  end;

  { TTestPascalParser }

  TTestPascalParser = class(TCustomTestPascalParser)
  private
    procedure Check_InlineVar_Scopes(const Expected: string);
  published
    procedure TestAtomRing;
    procedure TestTruncatedSectionAtEOFNoLF;
    procedure TestIF_DIV;

    procedure TestRecord_ClassOperators;
    procedure TestRecord_Nonkeywords;
    procedure TestRecord_Align;
    procedure TestDeprecated;
    procedure TestMissingGenericKeywordObjFPCFail;
    procedure TestParseGenericsDelphi;
    procedure TestParseShiftOperators;
    procedure TestParseShiftOperatorsDelphi;
    procedure TestParseExternalConcat;
    procedure TestParseExternalConst;
    procedure TestParseModeTP;
    procedure TestParseIFOpt;
    procedure TestParseProcAnoAssign;
    procedure TestParseIfExpr;
    procedure TestParseIfExprModeSwitch;
    procedure TestParseIfExprObjFPCFail;
    procedure TestParseCaseExpr;
    procedure TestParseCaseExprModeSwitch;
    procedure TestParseCaseExprObjFPCFail;
    procedure TestParseTryExpr;
    procedure TestParse_TypeOf_Types;
    procedure TestParse_TypeOf_Expr;
    procedure TestParse_TypeOf_ModeSwitch;
    procedure TestParse_TypeOf_ModeFPCFail;
    procedure TestParse_TypeOf_ModeDelphiFail;
    procedure TestParse_RecordComposition;
    procedure TestParse_RecordComposition_NoModeSwitch;
    procedure TestParse_RecordComposition_FieldNameFail;
    procedure TestParse_InlineVar;
    procedure TestParse_InlineVar_Const;
    procedure TestParse_InlineVar_For;
    procedure TestParse_InlineVar_SingleStatement;
    procedure TestParse_InlineVar_StatementLists;
    procedure TestParse_InlineVar_ProcType;
    procedure TestParse_InlineVar_AnonymousFunction;
    procedure TestParse_InlineVar_InitFinalization;
    procedure TestParse_InlineVar_NoModeSwitchFail;
    procedure TestParseProcAnoArg;
    procedure TestParseProcAnoArgSubFunc;
    procedure TestParseThreadVar;
    procedure TestParseMultilineStringFPC;
    procedure TestParseMultilineStringDelphi;
    procedure TestParseUnderscoreIsSeparator;
    procedure TestParseDirective_IF_SizeOf_Char;
    procedure TestParseObjectSealedAbstract;
    procedure TestParseProcType_OfObjectDeprecated;
    procedure TestGetProcResultNode;
    procedure TestBuildSubTreeForProcHead_GenericProc;
    procedure TestVarTypeSectionEndAtGenericProc;
    procedure TestVarWithClassOf;
    procedure TestReadPriorAtom;
  end;

procedure CheckNodeTree(Name: String; Tool: TCodeTool; Test: TTestCase; UnfinishedSource: boolean = False);

implementation

procedure CheckNodeTree(Name: String; Tool: TCodeTool; Test: TTestCase; UnfinishedSource: boolean);

  function NodeToPathName(Node: TCodeTreeNode): String;
  var
    n: TCodeTreeNode;
    i: Integer;
  begin
    if Node = Nil then exit(Name);
    Result := NodeToPathName(Node.Parent);
    n := Node;
    i := 0;
    while n <> nil do begin
      inc(i);
      n := n.PriorBrother;
    end;
    Result := Format('%s/%d:%s(%d..%d)', [Result, i, NodeDescriptionAsString(Node.Desc), Node.StartPos, Node.EndPos]);
  end;

  function CheckNode(Node: TCodeTreeNode; MinPos, MaxPos: integer; ParentIsLastSibling: boolean
    ): TCodeTreeNode;
  var
    BrotherEnd: Integer;
    LastChildNode: TCodeTreeNode;
  begin
    Result := nil;
    if Node = Nil then
      exit;

    if Node.EndPos > 0 then
      ParentIsLastSibling := False;

    if Node.PriorBrother <> nil then
      Test.Fail('FirstChild Node has prior brother: '+NodeToPathName(Node));

    BrotherEnd := 0;
    repeat
      if Node.StartPos < MinPos then
        Test.Fail('Node starts before parent start: '+NodeToPathName(Node));
      if Node.StartPos < BrotherEnd then
        Test.Fail('Node starts before prior brother end: '+NodeToPathName(Node));
      if Node.StartPos > MaxPos then Test.Fail('Node starts after parent end: '+NodeToPathName(Node));

      if not(UnfinishedSource and ParentIsLastSibling and (Node.EndPos=-1)) then
        if Node.EndPos < MinPos then
          Test.Fail('Node ends before parent start: '+NodeToPathName(Node));
      if (MaxPos <> -1) and (Node.EndPos >  MaxPos) then
        Test.Fail('Node ends after parent ends: '+NodeToPathName(Node));

      if (Node.EndPos >= 0) and (Node.EndPos < Node.StartPos) then
        Test.Fail('Node ends before its own start: '+NodeToPathName(Node));

      if not (Node.Desc in [
        ctnClassPublished, ctnClassPublic, // class(base) ; // create class with empty section
        ctnVariantType,  // typeless proc parameter
        ctnProcedureHead // e.g. anon proc
      ]) then
        if Node.StartPos = Node.EndPos then
          Test.Fail('Node is empty: '+NodeToPathName(Node));

      LastChildNode := CheckNode(Node.FirstChild, Node.StartPos, Node.EndPos, (Node.NextBrother = nil));
      if LastChildNode <> Node.LastChild then
        Test.Fail('Node has wrong lastchild: '+NodeToPathName(Node));

      BrotherEnd := Node.StartPos;
      Result := Node;
      Node := Node.NextBrother;
      if (Node <> nil) and (Node.PriorBrother <> Result) then
        Test.Fail('Node has wrong prior brother: '+NodeToPathName(Node));

    until Node = nil;
  end;
begin
  CheckNode(Tool.Tree.Root, 0, MaxInt, True);
end;

{ TCustomTestPascalParser }

procedure TCustomTestPascalParser.SetUp;
begin
  inherited SetUp;
  FCode:=CodeToolBoss.CreateFile('test1.pas');
end;

procedure TCustomTestPascalParser.TearDown;
begin
  if VirtualDirAdditions<>nil then begin
    CodeToolBoss.DefineTree.RemoveDefineTemplate(VirtualDirAdditions);
    VirtualDirAdditions:=nil;
  end;
  inherited TearDown;
end;

procedure TCustomTestPascalParser.DoParseModule(aCode: TCodeBuffer; out
  Tool: TCodeTool);
var
  i: Integer;
  Line: String;
begin
  if not CodeToolBoss.Explore(aCode,Tool,true) then begin
    debugln(aCode.Filename+'------------------------------------------');
    for i:=1 to aCode.LineCount do begin
      Line:=aCode.GetLine(i-1,false);
      if i=CodeToolBoss.ErrorLine then
        System.Insert('|',Line,CodeToolBoss.ErrorColumn);
      debugln(Format('%:4d: ',[i]),Line);
    end;
    debugln('Error: '+CodeToolBoss.ErrorDbgMsg);
    Fail('PascalParser failed: '+CodeToolBoss.ErrorMessage);
  end;
end;

function TCustomTestPascalParser.GetVirtualDirAdditions: TDefineTemplate;
begin
  if VirtualDirAdditions=nil then begin
    VirtualDirAdditions:=TDefineTemplate.Create('TestDefinesForVirtualDir','',
      '',VirtualDirectory,da_Directory);
    CodeToolBoss.DefineTree.Add(VirtualDirAdditions);
  end;
  Result:=VirtualDirAdditions;
end;

procedure TCustomTestPascalParser.AddNameSpace(aNameSpaces: string);
var
  ParentDef: TDefineTemplate;
begin
  aNameSpaces:=Trim(aNameSpaces);
  if aNameSpaces='' then exit;

  if NameSpaceDefine=nil then begin
    ParentDef:=GetVirtualDirAdditions;
    NameSpaceDefine:=TDefineTemplate.Create('TestNameSpaces','',
      NamespacesMacroName,NamespacesMacro+';'+aNameSpaces,da_DefineRecurse);
    CodeToolBoss.DefineTree.AddChild(ParentDef,NameSpaceDefine);
  end else
    NameSpaceDefine.Value:=NameSpaceDefine.Value+';'+aNameSpaces;
end;

procedure TCustomTestPascalParser.Add(const s: string);
begin
  FCode.Source:=FCode.Source+s+LineEnding;
end;

procedure TCustomTestPascalParser.Add(Args: array of const);
begin
  FCode.Source:=FCode.Source+LinesToStr(Args);
end;

procedure TCustomTestPascalParser.StartUnit;
begin
  Add('unit test1;');
  Add('');
  Add('{$mode objfpc}{$H+}');
  Add('');
  Add('interface');
  Add('');
end;

function TCustomTestPascalParser.StartProgram: boolean;
begin
  Result:=true;
  Add('program test1;');
  Add('');
  Add('{$mode objfpc}{$H+}');
  Add('');
end;

procedure TCustomTestPascalParser.ParseModule;
var
  Tool: TCodeTool;
begin
  Add('end.');
  DoParseModule(Code,Tool);
  CheckNodeTree(Tool.Scanner.MainFilename, Tool, Self);
end;

procedure TCustomTestPascalParser.CheckParseError(
  const CursorPos: TCodeXYPosition; Msg: string);
var
  Tool: TCodeTool;
begin
  if CodeToolBoss.Explore(Code,Tool,true) then begin
    WriteSource(CursorPos);
    Fail('missing parser error "'+Msg+'"');
  end;
  if Tool=nil then begin
    WriteSource(CursorPos);
    Fail('missing Tool, Msg="'+Msg+'"');
  end;
  if CursorPos.Code<>CodeToolBoss.ErrorCode then begin
    WriteSource(CursorPos);
    Fail('expected parser error "'+Msg+'" in "'+CursorPos.Code.Filename+'", not in "'+CodeToolBoss.ErrorCode.Filename+'"');
  end;
  if (CursorPos.Y<>CodeToolBoss.ErrorLine) or (CursorPos.X<>CodeToolBoss.ErrorColumn) then begin
    WriteSource(CursorPos);
    Fail('expected parser error "'+Msg+'" at line='+IntToStr(CursorPos.Y)+' col='+IntToStr(CursorPos.X)+', but got line='+IntToStr(CodeToolBoss.ErrorLine)+' col='+IntToStr(CodeToolBoss.ErrorColumn));
  end;
  if (Msg<>CodeToolBoss.ErrorMessage) then begin
    WriteSource(CursorPos);
    Fail('expected parser error "'+Msg+'" instead of "'+CodeToolBoss.ErrorMessage+'"');
  end;
end;

procedure TCustomTestPascalParser.WriteSource(CleanPos: integer; Tool: TCodeTool
  );
var
  Caret: TCodeXYPosition;
begin
  if Tool=nil then
    Fail('TCustomTestPascalParser.WriteSource: missing Tool');
  if not Tool.CleanPosToCaret(CleanPos,Caret) then
    Fail('TCustomTestPascalParser.WriteSource: invalid cleanpos '+IntToStr(CleanPos)+' Tool='+Tool.MainFilename);
  WriteSource(Caret);
end;

procedure TCustomTestPascalParser.WriteSource(const CursorPos: TCodeXYPosition);
var
  CurCode: TCodeBuffer;
  i: Integer;
  Line: String;
begin
  CurCode:=CursorPos.Code;
  if CurCode=nil then
    Fail('TCustomTestPascalParser.WriteSource CurCode=nil');
  for i:=1 to CurCode.LineCount do begin
    Line:=CurCode.GetLine(i-1,false);
    if (i=CursorPos.Y) then begin
      dbgout('*');
      Line:=LeftStr(Line,CursorPos.X-1)+'|'+copy(Line,CursorPos.X,length(Line));
    end;
    debugln(Format('%:4d: ',[i]),Line);
  end;
end;

{ TTestPascalParser }

procedure TTestPascalParser.TestAtomRing;

  procedure CheckAtom(Msg: String; const Expected, Actual: TAtomPosition);
  begin
    AssertEquals(Msg+' StartPos',Expected.StartPos,Actual.StartPos);
    AssertEquals(Msg+' EndPos',Expected.EndPos,Actual.EndPos);
    if Expected.Flag<>Actual.Flag then
      Fail(Msg+' Flag Expected='+CommonAtomFlagNames[Expected.Flag]+' but found '+CommonAtomFlagNames[Actual.Flag]);
  end;

  procedure CheckIndexOf(Msg: string; R: TAtomRing);
  var
    i, Actual: Integer;
    P: TAtomPosition;
  begin
    for i:=1-R.PriorCount to R.NextCount do begin
      P:=R.GetAtomAt(i);
      if not R.IndexOf(P.StartPos,Actual) then
        Fail(Msg+' CheckIndexOf i='+IntToStr(i)+' IndexOf failed');
      AssertEquals(Msg+' CheckIndexOf',i,Actual);
    end;
  end;

var
  R: TAtomRing;
  P, P1, P2: TAtomPosition;
  i: Integer;
begin
  R:=TAtomRing.Create;
  try
    R.Size:=4;
    AssertEquals('1-empty count',0,R.PriorCount);
    AssertEquals('1-empty nextcount',0,R.NextCount);

    P1:=AtomPosition(1,2,cafWord);
    R.Add(P1);
    AssertEquals('2-first atom count',1,R.PriorCount);
    AssertEquals('2-first atom nextcount',0,R.NextCount);
    P:=R.GetAtomAt(0);
    CheckAtom('2-first atom',P1,P);

    CheckIndexOf('2-first atom',R);

    R.UndoLastAdd;
    //R.WriteDebugReport;
    AssertEquals('3-empty after undo count',0,R.PriorCount);
    AssertEquals('3-empty after undo nextcount',0,R.NextCount);

    P1:=AtomPosition(1,2,cafWord);
    R.Add(P1);
    //R.WriteDebugReport;
    AssertEquals('4-first atom count',1,R.PriorCount);
    AssertEquals('4-first atom nextcount',0,R.NextCount);
    P:=R.GetAtomAt(0);
    CheckAtom('4-first atom',P1,P);
    CheckIndexOf('4-first atom',R);

    P2:=AtomPosition(3,4,cafWord);
    R.Add(P2);
    //R.WriteDebugReport;

    AssertEquals('5-second atom count',2,R.PriorCount);
    AssertEquals('5-second atom nextcount',0,R.NextCount);
    P:=R.GetAtomAt(0);
    CheckAtom('5-second atom 0',P2,P);
    P:=R.GetAtomAt(-1);
    CheckAtom('5-second atom -1',P1,P);
    CheckIndexOf('5-second atom',R);

    R.UndoLastAdd;
    //R.WriteDebugReport;
    AssertEquals('6-undo after add two: count',1,R.PriorCount);
    AssertEquals('6-undo after add two: nextcount',1,R.NextCount);
    P:=R.GetAtomAt(0);
    CheckAtom('6-undo after add two: atom 0',P1,P);
    P:=R.GetAtomAt(1);
    CheckAtom('6-undo after add two: atom +1',P2,P);
    CheckIndexOf('6-undo after add two',R);

    P2:=AtomPosition(5,6,cafWord);
    R.Add(P2);
    //R.WriteDebugReport;

    AssertEquals('7-second atom count',2,R.PriorCount);
    AssertEquals('7-second atom nextcount',0,R.NextCount);
    P:=R.GetAtomAt(0);
    CheckAtom('7-second atom 0',P2,P);
    P:=R.GetAtomAt(-1);
    CheckAtom('7-second atom -1',P1,P);
    CheckIndexOf('7-second atom',R);

    R.Clear;
    //R.WriteDebugReport;
    for i:=1 to 5 do begin
      // add first
      P1:=AtomPosition(i*4,i*4+1,cafWord);
      R.Add(P1);
      //R.WriteDebugReport;
      AssertEquals('8-Added first: '+IntToStr(i)+' count',Min(i,R.Size),R.PriorCount);
      AssertEquals('8-Added first: '+IntToStr(i)+' nextcount',0,R.NextCount);
      P:=R.GetAtomAt(0);
      CheckAtom('8-Added first: atom 0',P1,P);
      CheckIndexOf('8-Added first',R);

      // add two
      P2:=AtomPosition(i*4+2,i*4+3,cafWord);
      R.Add(P2);
      //R.WriteDebugReport;
      AssertEquals('9-Added second: '+IntToStr(i)+' count',Min(i+1,R.Size),R.PriorCount);
      AssertEquals('9-Added second: '+IntToStr(i)+' nextcount',0,R.NextCount);
      P:=R.GetAtomAt(0);
      CheckAtom('9-Added second: '+IntToStr(i)+' atom 0',P2,P);
      P:=R.GetAtomAt(-1);
      CheckAtom('9-Added second: '+IntToStr(i)+' atom -1',P1,P);
      CheckIndexOf('9-Added second',R);

      // undo one
      R.UndoLastAdd;
      //R.WriteDebugReport;
      AssertEquals('10-Undo: '+IntToStr(i)+' count',Min(i,R.Size-1),R.PriorCount);
      AssertEquals('10-Undo: '+IntToStr(i)+' nextcount',1,R.NextCount);
      P:=R.GetAtomAt(0);
      CheckAtom('10-Undo: '+IntToStr(i)+' atom 0',P1,P);
      P:=R.GetAtomAt(1);
      CheckAtom('10-Undo: '+IntToStr(i)+' atom +1',P2,P);
      CheckIndexOf('10-Undo',R);
    end;

    // 11. Empty state, pre-Clear stale-slot isolation, wrap-around & extreme bounds
    R.Clear;
    AssertTrue('11-Cleared ring is Empty',R.Empty);
    CheckAtom('11-Empty GetAtomAt(0)',CleanAtomPosition,R.GetAtomAt(0));
    CheckAtom('11-Empty GetAtomAt(-1)',CleanAtomPosition,R.GetAtomAt(-1));
    CheckAtom('11-Empty GetAtomAt(1)',CleanAtomPosition,R.GetAtomAt(1));
    CheckAtom('11-Empty GetAtomAt(Low(Integer))',CleanAtomPosition,R.GetAtomAt(Low(Integer)));
    CheckAtom('11-Empty GetAtomAt(High(Integer))',CleanAtomPosition,R.GetAtomAt(High(Integer)));
    R.ConsistencyCheck;

    // Populate all 4 slots, Clear, then add 1 atom: GetAtomAt(-1) must not read stale slots
    R.SrcLen:=200;
    for i:=0 to 3 do
      R.Add(AtomPosition(10+i*4,12+i*4,cafWord));
    AssertFalse('12-Populated ring is not Empty',R.Empty);
    R.Clear;
    AssertTrue('12-Cleared ring is Empty',R.Empty);
    P1:=AtomPosition(50,54,cafWord);
    R.Add(P1);
    AssertFalse('12-Single-item ring is not Empty',R.Empty);
    CheckAtom('12-Single-item GetAtomAt(0)',P1,R.GetAtomAt(0));
    CheckAtom('12-Single-item GetAtomAt(-1) clean',CleanAtomPosition,R.GetAtomAt(-1));
    CheckAtom('12-Single-item GetAtomAt(1) clean',CleanAtomPosition,R.GetAtomAt(1));
    R.ConsistencyCheck;

    // Full wrap-around (Size = 4, 6 items -> retains items 3..6): GetAtomAt(-4) must not wrap onto FCur
    R.Clear;
    for i:=1 to 6 do
      R.Add(AtomPosition(i*10,i*10+3,cafWord));
    CheckAtom('13-Wrapped GetAtomAt(0)',AtomPosition(60,63,cafWord),R.GetAtomAt(0));
    CheckAtom('13-Wrapped GetAtomAt(-3)',AtomPosition(30,33,cafWord),R.GetAtomAt(-3));
    CheckAtom('13-Wrapped GetAtomAt(-4) out of bounds',CleanAtomPosition,R.GetAtomAt(-4));
    CheckAtom('13-Wrapped GetAtomAt(1) out of bounds',CleanAtomPosition,R.GetAtomAt(1));
    R.ConsistencyCheck;

    // AddReverse wrap-around bounds
    R.Clear;
    for i:=6 downto 1 do
      R.AddReverse(AtomPosition(i*10,i*10+3,cafWord));
    AssertFalse('14-AddReverse non-empty',R.Empty);
    CheckAtom('14-AddReverse GetAtomAt(0)',AtomPosition(10,13,cafWord),R.GetAtomAt(0));
    CheckAtom('14-AddReverse GetAtomAt(-1) out of bounds',CleanAtomPosition,R.GetAtomAt(-1));
    CheckAtom('14-AddReverse GetAtomAt(3)',AtomPosition(40,43,cafWord),R.GetAtomAt(3));
    CheckAtom('14-AddReverse GetAtomAt(4) out of bounds',CleanAtomPosition,R.GetAtomAt(4));
    R.ConsistencyCheck;

    FreeAndNil(R);
  finally
    if R<>nil then begin
      R.WriteDebugReport;
      R.Free;
    end;
  end;
end;

procedure TTestPascalParser.TestTruncatedSectionAtEOFNoLF;

  procedure CheckEOFTokenHistory(const Title, SrcText: string);
  var
    Tool: TCodeTool;
  begin
    Code.Source:=SrcText;
    DoParseModule(Code,Tool);

    // Pre-populate ring slots with atoms so stale slots exist after MoveCursorToCleanPos
    Tool.MoveCursorToCleanPos(1);
    repeat
      Tool.ReadNextAtom;
    until Tool.CurPos.StartPos>Tool.SrcLen;

    // Reset cursor and read 1 atom: LastAtomIs(1, ...) must not see stale pre-Clear slots
    Tool.MoveCursorToCleanPos(1);
    Tool.ReadNextAtom;
    AssertEquals(Title+' first atom','unit',Tool.GetAtom);
    AssertFalse(Title+' LastAtomIs(1) after 1 atom',Tool.LastAtomIs(1,'.'));
    AssertFalse(Title+' LastUpAtomIs(1) after 1 atom',Tool.LastUpAtomIs(1,'END'));

    // Advance to '.' and read past EOF twice: must push at most one EOF sentinel
    repeat
      Tool.ReadNextAtom;
    until Tool.GetAtom='.';
    Tool.ReadNextAtom;
    Tool.LastAtoms.ConsistencyCheck;
    Tool.ReadNextAtom;
    Tool.LastAtoms.ConsistencyCheck;
    AssertTrue(Title+' LastAtomIs(1, dot) at EOF',Tool.LastAtomIs(1,'.'));
    Tool.UndoReadNextAtom;
    AssertEquals(Title+' UndoReadNextAtom restores dot','.',Tool.GetAtom);
  end;

  procedure CheckTruncatedSection(const SectionKeyword: string);
  begin
    // Source intentionally has NO trailing newline after the section keyword:
    // previously ReadNextAtom skipped pushing the EOF sentinel because LastAtoms.Empty
    // was inverted, causing UndoReadNextAtom to step back to 'interface' and loop forever.
    Code.Source:='unit test1;'+LineEnding
      +'interface'+LineEnding
      +SectionKeyword;
    CheckParseError(CodeXYPosition(length(SectionKeyword),3,Code),
      'End of source not found.');
  end;

begin
  CheckEOFTokenHistory('NoTrailingLF','unit u; interface implementation end.');
  CheckEOFTokenHistory('WithTrailingLF','unit u; interface implementation end.'#10);

  CheckTruncatedSection('const');
  CheckTruncatedSection('type');
  CheckTruncatedSection('var');
  CheckTruncatedSection('resourcestring');
end;

procedure TTestPascalParser.TestIF_DIV;
begin
  StartProgram;
  Add([
  '{$if (1 + VarSizeQuant - 1) div VarSizeQuant}',
  'xxx',
  '{$else}',
  'const good = true;',
  '{$endif}',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestRecord_ClassOperators;
begin
  StartProgram;
  Add([
    '{$modeswitch advancedrecords}',
    'type',
    '  TFlag = (flag1);',
    '{$Define FPC_HAS_MANAGEMENT_OPERATORS}',
    '  TMyRecord = record',
    '    class operator Implicit(t: TMyRecord): TMyRecord;',
    '    class operator Explicit(t: TMyRecord): TMyRecord;',
    '    class operator Negative(t: TMyRecord): TMyRecord;',
    '    class operator Positive(t: TMyRecord): TMyRecord;',
    '    class operator Inc(t: TMyRecord): TMyRecord;',
    '    class operator Dec(t: TMyRecord): TMyRecord;',
    '    class operator LogicalNot(t: TMyRecord): TMyRecord;',
    '    class operator Trunc(t: TMyRecord): TMyRecord;',
    '    class operator Round(t: TMyRecord): TMyRecord;',
    '    class operator In(f: TFlag; t: TMyRecord): boolean;',
    '    class operator Equal(t1, t2: TMyRecord): boolean;',
    '    class operator NotEqual(t1, t2: TMyRecord): boolean;',
    '    class operator GreaterThan(t1, t2: TMyRecord): boolean;',
    '    class operator GreaterThanOrEqual(t1, t2: TMyRecord): boolean;',
    '    class operator LessThan(t1, t2: TMyRecord): boolean;',
    '    class operator LessThanOrEqual(t1, t2: TMyRecord): boolean;',
    '    class operator Add(t1, t2: TMyRecord): TMyRecord;',
    '    class operator Subtract(t1, t2: TMyRecord): TMyRecord;',
    '    class operator Multiply(t1, t2: TMyRecord): TMyRecord;',
    '    class operator Divide(t1, t2: TMyRecord): TMyRecord;',
    '    class operator IntDivide(t1, t2: TMyRecord): TMyRecord;',
    '    class operator Modulus(t1, t2: TMyRecord): TMyRecord;',
    '    class operator LeftShift(t1, t2: TMyRecord): TMyRecord;',
    '    class operator RightShift(t1, t2: TMyRecord): TMyRecord;',
    '    class operator LogicalAnd(b: boolean; t: TMyRecord): TMyRecord;',
    '    class operator LogicalOr(b: boolean; t: TMyRecord): TMyRecord;',
    '    class operator LogicalXor(b: boolean; t: TMyRecord): TMyRecord;',
    '    class operator BitwiseAnd(t1, t2: TMyRecord): TMyRecord;',
    '    class operator BitwiseOr(t1, t2: TMyRecord): TMyRecord;',
    '    class operator BitwiseXor(t1, t2: TMyRecord): TMyRecord;',
    '    // only IFDEF FPC_HAS_MANAGEMENT_OPERATORS',
    '    class operator Initialize(var t: TMyRecord);',
    '    class operator Finalize(var t: TMyRecord);',
    '    class operator Copy(var t: TMyRecord);',
    '    class operator AddRef(constref t1: TMyRecord ; var t2: TMyRecord);',
    '  end;',
    '',
    'class operator TMyRecord.Implicit(t: TMyRecord): TMyRecord;',
    'begin end;',
    '',
    '// only IFDEF FPC_HAS_MANAGEMENT_OPERATORS',
    'class operator TMyRecord.Initialize(var t: TMyRecord);',
    'begin end;',
    '',
    'begin'
    ]);
  ParseModule;
end;

procedure TTestPascalParser.TestRecord_Nonkeywords;
begin
  StartProgram;
  Add([
  'type',
  '  t = record',
  '    public: word;',
  '    private: word;',
  '    protected: word;',
  '    published: word;',
  '  end;',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestRecord_Align;
begin
  StartProgram;
  Add([
  'type',
  '  t = record',
  '    pad: word;',
  '  end align 16;',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestDeprecated;
begin
  StartProgram;
  Add([
  'type',
  '  t = string deprecated ''t'';',
  '  TBird = class',
  '    FA: longint deprecated;',
  '    Deprecated: longint;',
  '    procedure SetA; deprecated;',
  '    property A: longint read FA; deprecated;',
  '    property B: string; experimental; platform;',
  '    property C: char; experimental platform;',
  '    property D: double; platform; experimental; ',
  '  end deprecated ''tbird'';',
  'var',
  '  c: char deprecated;',
  '  b: boolean deprecated ''b'';',
  '  deprecated: boolean;',
  '  e: word platform = 1 deprecated;',
  'procedure DoIt; deprecated;',
  'begin end;',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestMissingGenericKeywordObjFPCFail;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  'type',
  '  TList<T> = class end;',
  'begin']);
  CheckParseError(CodeXYPosition(8,4,Code),'expected =, but < found');
end;

procedure TTestPascalParser.TestParseGenericsDelphi;
begin
  Add([
  'program test1;',
  '{$mode delphi}',
  'type',
  '  TRec = record',
  '    procedure Proc<T>;', // generic proc inside normal record
  '  end;',
  '  TBird<B> = class(TAnimal<B>)',
  '    procedure DoIt;', // normal proc inside generic class
  '    procedure DoSome<T>;', // generic proc inside generic class
  '    class procedure DoGen<P>(i: P);',
  '  end;',
  'procedure TRec.Proc<T>;', // generic proc inside normal record
  'begin',
  'end;',
  'procedure TBird<B>.DoIt;', // normal proc inside generic class
  'begin',
  'end;',
  'procedure TBird<B>.DoSome<T>;', // generic proc inside generic class
  'begin',
  'end;',
  'class procedure TBird<B>.DoGen<P>(i: P);',
  'begin',
  'end;',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseShiftOperators;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  'type',
  '  TRec = record',
  '    i: longint;',
  '  end;',
  '  generic TList<T> = class',
  '  end;',
  '  TListOfList = specialize TList<specialize TList<longint>>;',
  'const',
  '  c1 = 1 << 3;',
  '  c2 = c1 >> 1;',
  '  c3 = (c1<<2)>>(c2 shl 1);',
  'operator <<(const a: TRec; b: longint): TRec;',
  'begin',
  '  Result.i:=a.i << b;',
  'end;',
  'operator >>(const a: TRec; b: longint): TRec;',
  'begin',
  '  Result.i:=a.i >> b;',
  'end;',
  'procedure Run(i: longint = 1 << 2; j: longint = c1>>1);',
  'begin',
  'end;',
  'var',
  '  i: longint;',
  '  b: boolean;',
  'begin',
  '  i:=i << 2;',
  '  b:=i < i >> 2;',
  '  b:=i<i>>2;',
  'end.']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseShiftOperatorsDelphi;
begin
  Add([
  'program test1;',
  '{$mode delphi}',
  'type',
  '  TRec = record',
  '    i: longint;',
  '    class operator LeftShift(const a: TRec; b: longint): TRec;',
  '    class operator RightShift(const a: TRec; b: longint): TRec;',
  '  end;',
  '  TList<T> = class',
  '  end;',
  '  TListOfList = TList<TList<longint>>;',
  '  TListOfListOfList = TList<TList<TList<longint>>>;',
  'const',
  '  c1 = 1 << 3;',
  '  c2 = c1 >> 1;',
  'class operator TRec.LeftShift(const a: TRec; b: longint): TRec;',
  'begin',
  '  Result.i:=a.i << b;',
  'end;',
  'class operator TRec.RightShift(const a: TRec; b: longint): TRec;',
  'begin',
  '  Result.i:=a.i >> b;',
  'end;',
  'procedure Run(i: longint = 1 << 2; j: longint = c1>>1);',
  'begin',
  'end;',
  'var',
  '  i: longint;',
  '  b: boolean;',
  '  L: TList<TList<longint>>;',
  'begin',
  '  L:=TList<TList<longint>>.Create;',
  '  i:=i << 2;',
  '  b:=i < i >> 2;',
  'end.']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseExternalConcat;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  'procedure foo; cdecl; external name concat(''foo'', ''bar'');',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseExternalConst;
begin
  Add([
  'program test1;',
  'const NaN: double; external;',
  'const nan: double; external name ''NaN'';',
  '{$modeswitch externalclass}',
  'type',
  '  TExtA = class external name ''ExtA''',
  '    const id;',
  '  end;',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseModeTP;
begin
  Add([
  'program test1;',
  '{$mode tp}',
  '{ {}',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseIFOpt;
begin
  Add([
  'program test1;',
  '{$IFOPT R+}',
  'RNothingError',
  '{$ENDIF}',
  '{$R+}',
  '{$IFOPT R-}',
  'RMinusError',
  '{$ENDIF}',
  '{$R-}',
  '{$IFOPT R+}',
  'RPlusError',
  '{$ENDIF}',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseIfExpr;
begin
  Add([
  'program test1;',
  '{$mode delphi}',
  'const',
  '  c = if 3>2 then 1 else 0;',
  '  d: word = if c>0 then 1 else if c<0 then 2 else 3;',
  '  e = 1 + if c>0 then 2 else 3 + 4;',
  '  f = (if c>0 then 2 else 3) * 4;',
  'type',
  '  TEnum = (a = if c>0 then 1 else 2, b);',
  'var',
  '  v: integer = if c>0 then 1 else 2;',
  'procedure DoIt(i: integer = if c>0 then 1 else 2; j: word = 3);',
  'begin',
  '  i:=if c>0 then 1 else 2;',
  '  if c>0 then i:=if c>1 then 1 else 2 else i:=3;',
  'end;',
  'begin',
  '  DoIt(if c>0 then 1 else 2);',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseIfExprModeSwitch;
begin
  StartProgram;
  Add([
  '{$modeswitch statementexpressions}',
  'const',
  '  c = if 3>2 then 1 else 0;',
  'procedure DoIt(i: integer = if c>0 then 1 else 2);',
  'begin',
  'end;',
  'begin',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseIfExprObjFPCFail;
begin
  StartProgram;
  Add([
  'const',
  '  c = if true then 1 else 0;',
  'begin',
  'end.']);
  CheckParseError(CodeXYPosition(7,6,Code),'expected constant, but if found');
end;

procedure TTestPascalParser.TestParseCaseExpr;
begin
  Add([
  'program test1;',
  '{$mode delphi}',
  'const',
  '  c = case 3 of 1: 0; 2..4: 1; else 0 end;',
  '  d: word = case c of 0: 1; 1, 2: 2 otherwise 3; end;',
  '  e = 1 + case c of 0: 2 else 3 end * 4;',
  '  f = (case c of 0: 2 else 3 end) * 4;',
  '  g = case c of 0: if c>0 then 1 else 2; else case c of 1: 3 else 4 end end;',
  'type',
  '  TEnum = (a = case c of 0: 1 else 2 end, b);',
  'var',
  '  v: integer = case c of 0: 1 else 2 end;',
  '  w: boolean = case c>0 of false: false; true: true end;',
  'procedure DoIt(i: integer = case c of 0: 1; else 2 end; j: word = 3);',
  'begin',
  '  i:=case c of 0: 1; else 2 end;',
  '  if c>0 then i:=case c of 1: 1 else 2 end else i:=3;',
  '  case c of',
  '  0: i:=case c of 0: 1 else 2 end;',
  '  else i:=case c of 0: 1 else 2 end;',
  '  end;',
  'end;',
  'begin',
  '  DoIt(case c of 0: 1 else 2 end);',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseCaseExprModeSwitch;
begin
  StartProgram;
  Add([
  '{$modeswitch statementexpressions}',
  'const',
  '  c = case 3 of 1: 0; else 1 end;',
  'procedure DoIt(i: integer = case c of 0: 1 else 2 end);',
  'begin',
  'end;',
  'begin',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseCaseExprObjFPCFail;
begin
  StartProgram;
  Add([
  'const',
  '  c = case 1 of 1: 0 else 1 end;',
  'begin',
  'end.']);
  CheckParseError(CodeXYPosition(7,6,Code),'expected constant, but case found');
end;

procedure TTestPascalParser.TestParseTryExpr;
begin
  Add([
  'program test1;',
  '{$mode delphi}',
  'var',
  '  b: boolean;',
  '  i: integer;',
  'procedure DoIt(j: integer);',
  'begin',
  '  i:=try j except 2 end;',
  '  i:=try j except on E: TObject do 1; on EAbort do 2; else 3; end;',
  '  DoIt(try j except on E: TObject do 1 else 2 end);',
  '  i:=1+try j except 2 end*3;',
  '  i:=try if b then 1 else 2 except case i of 1: 3; else 4 end end;',
  '  if try b except false end then ;',
  '  case i of',
  '  0: i:=try j except on E: TObject do 1; else 2 end;',
  '  end;',
  'end;',
  'begin',
  '  DoIt(try i except on E: TObject do 1; else 2 end);',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseProcAnoAssign;
begin
  Add([
  'program test1;',
  '{$modeswitch anonymousfunctions}',
  'procedure DoIt;',
  'begin',
  '  p:=procedure begin end;',
  '  p:=procedure(w: word) begin end;',
  '  p:=procedure assembler asm end;',
  '  p:=procedure var w:word; begin end;',
  '  p:=procedure const c=3; begin end;',
  '  p:=procedure type p=procedure; begin end;',
  '  p:=procedure begin p:=function:word begin end end;',
  '  p:=procedure begin p:=procedure(w:word) begin end; end;',
  'end;',
  'begin',
  '  p:=procedure begin end;',
  '  p:=procedure begin p:=procedure(w:word) begin end; end;',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParse_TypeOf_Types;

  function GetTypeOfNodes(Tool: TCodeTool): string;
  var
    Node: TCodeTreeNode;
  begin
    Result:='|';
    Node:=Tool.Tree.Root;
    while Node<>nil do begin
      if Node.Desc=ctnTypeOf then
        Result:=Result+Tool.ExtractNode(Node,[phpCommentsToSpace])+'|';
      Node:=Node.Next;
    end;
  end;

  procedure CheckTypeOf(const Nodes, Expected: string);
  begin
    if Pos('|'+Expected+'|',Nodes)<1 then
      Fail('missing ctnTypeOf "'+Expected+'" in "'+Nodes+'"');
  end;

var
  Tool: TCodeTool;
  Node, ResultNode: TCodeTreeNode;
  Nodes, Head: String;
begin
  StartProgram;
  Add([
  'type',
  '  TRec = record',
  '    b: byte;',
  '    w: word;',
  '  end;',
  '  generic TBird<T> = class',
  '    Value: T;',
  '  end;',
  '  PWord = ^word;',
  'var',
  '  i: longint;',
  '  w: word;',
  '  r: TRec;',
  '  p: PWord;',
  '  Arr: array of byte;',
  'type',
  '  TInt = type of i;',
  '  TUniqueInt = type type of i;',
  '  TArr = array of type of w;',
  '  TStatArr = array[1..2] of type of w;',
  '  PInt = ^type of i;',
  '  TSet = set of type of r.b;',
  '  TGen = specialize TBird<type of w>;',
  '  TSum = type of (i+w);',
  '  TObj = class',
  '  private',
  '    FVal: type of w;',
  '  public',
  '    property Val: type of w read FVal write FVal;',
  '  end;',
  '  TRec2 = record',
  '    f: type of r.w;',
  '  end;',
  '  TFunc = function(a: type of w): type of i;',
  'var',
  '  a: type of r.b;',
  '  c: type of p^;',
  '  d: type of w = 3;',
  '  e: type of TRec(r).b deprecated;',
  '  g: type of Arr[0];',
  'const',
  '  k: type of w = 4;',
  'function Fly(a: type of w; const b: array of type of w): type of i;',
  'begin',
  'end;',
  'begin',
  'end.']);
  DoParseModule(Code,Tool);
  CheckNodeTree(Tool.Scanner.MainFilename, Tool, Self);

  Nodes:=GetTypeOfNodes(Tool);
  CheckTypeOf(Nodes,'type of i');
  CheckTypeOf(Nodes,'type of w');
  CheckTypeOf(Nodes,'type of r.b');
  CheckTypeOf(Nodes,'type of (i+w)');
  CheckTypeOf(Nodes,'type of r.w');
  CheckTypeOf(Nodes,'type of p^');
  CheckTypeOf(Nodes,'type of TRec(r).b');
  CheckTypeOf(Nodes,'type of Arr[0]');

  // function result and params
  Node:=Tool.Tree.Root;
  while (Node<>nil) and (Node.Desc<>ctnProcedure) do
    Node:=Node.Next;
  AssertNotNull('missing function Fly',Node);
  Tool.BuildSubTreeForProcHead(Node,ResultNode);
  AssertNotNull('missing result node of Fly',ResultNode);
  AssertEquals('result node of Fly',NodeDescriptionAsString(ctnTypeOf),
    NodeDescriptionAsString(ResultNode.Desc));
  AssertEquals('result type of Fly','type of i',Tool.ExtractNode(ResultNode,[]));
  Head:=Tool.ExtractProcHead(Node,[phpWithVarModifiers,phpWithParameterNames,
                                   phpWithResultType,phpCommentsToSpace]);
  if Pos('a: type of w;',Head)<1 then
    Fail('missing param a in "'+Head+'"');
  if Pos('b: array of type of w)',Head)<1 then
    Fail('missing param b in "'+Head+'"');
end;

procedure TTestPascalParser.TestParse_TypeOf_Expr;
begin
  StartProgram;
  Add([
  'var',
  '  b: byte;',
  '  w: word;',
  '  i: longint;',
  '  c: longword;',
  '  Arr: array of byte;',
  '  p: pointer;',
  'const',
  '  k = SizeOf(type of b);',
  '  m = type of b(3) + 1;',
  'procedure Run(v: word = High(type of w));',
  'begin',
  'end;',
  'begin',
  '  i:=High(type of b);',
  '  i:=Low(type of b)+SizeOf(type of w);',
  '  b:=Default(type of b);',
  '  p:=TypeInfo(type of b);',
  '  Run(type of b(w));',
  '  Run((type of w)(b));',
  '  Run(type of Arr[0](w));',
  '  Run(type of w(type of b(w)));',
  '  b:=type of b(w);',
  '  type of c(i):=7;',
  '  if SizeOf(type of b)>1 then ;',
  '  case type of b(w) of',
  '  1: ;',
  '  end;',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParse_TypeOf_ModeSwitch;
begin
  Add([
  'program test1;',
  '{$mode delphi}{$modeswitch typeinquiry}',
  'var',
  '  b: byte;',
  '  v: type of b;',
  'procedure Run(a: type of b);',
  'begin',
  'end;',
  'begin',
  '  Run(type of b(v));',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParse_TypeOf_ModeFPCFail;
begin
  Add([
  'program test1;',
  '{$mode fpc}',
  'var',
  '  b: byte;',
  '  v: type of b;',
  'begin',
  'end.']);
  CheckParseError(CodeXYPosition(11,5,Code),'identifier expected, but of found');
end;

procedure TTestPascalParser.TestParse_TypeOf_ModeDelphiFail;
begin
  Add([
  'program test1;',
  '{$mode delphi}',
  'var',
  '  b: byte;',
  '  v: type of b;',
  'begin',
  'end.']);
  CheckParseError(CodeXYPosition(11,5,Code),'identifier expected, but of found');
end;

procedure TTestPascalParser.TestParse_RecordComposition;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  '{$modeswitch advancedrecords}',
  '{$modeswitch recordcomposition}',
  'type',
  '  TChildRec = record',
  '    C: Integer;',
  '  end;',
  '  TChildRec2 = record',
  '    D: Integer;',
  '  end;',
  '  generic TGenRec<T> = record',
  '    contains T;',
  '  end;',
  '  TComposed = record',
  '    A: Integer;',
  '    contains child: TChildRec;',
  '    contains test1.TChildRec2;',
  '    contains record',
  '      E: Integer;',
  '    end;',
  '    contains alias A;',
  '    contains union: record',
  '      case Boolean of',
  '      True: (contains c1: TChildRec);',
  '      False: (contains TChildRec2);',
  '    end;',
  '  strict private',
  '    contains priv: TChildRec deprecated;',
  '  public',
  '    B: Integer;',
  '    case Integer of',
  '    0: (contains record',
  '         F: Integer;',
  '       end);',
  '    1: (G: Integer);',
  '  end;',
  '  TBasic = record',
  '    contains TChildRec',
  '  end;',
  'begin',
  'end.']);
  ParseModule;
end;

procedure TTestPascalParser.TestParse_RecordComposition_NoModeSwitch;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  'type',
  '  TTest = record',
  '    contains: Integer;',
  '  end;',
  'begin',
  'end.']);
  ParseModule;
end;

procedure TTestPascalParser.TestParse_RecordComposition_FieldNameFail;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  '{$modeswitch recordcomposition}',
  'type',
  '  TTest = record',
  '    contains: Integer;',
  '  end;',
  'begin',
  'end.']);
  CheckParseError(CodeXYPosition(13,6,Code),'identifier expected, but : found');
end;

procedure TTestPascalParser.Check_InlineVar_Scopes(const Expected: string);
// check the start and end line of the scopes of all inline variables
var
  Tool: TCodeTool;
  Node, DefNode: TCodeTreeNode;
  Names, Actual: string;
  StartXY, EndXY: TCodeXYPosition;
begin
  DoParseModule(Code,Tool);
  CheckNodeTree('InlineVar',Tool,Self);
  Actual:='';
  Node:=Tool.Tree.Root;
  while Node<>nil do begin
    if Node.Desc=ctnInlineDeclaration then begin
      Names:='';
      DefNode:=Node.FirstChild;
      while DefNode<>nil do begin
        if DefNode.Desc in [ctnVarDefinition,ctnConstDefinition] then begin
          if Names<>'' then
            Names:=Names+',';
          Names:=Names+GetIdentifier(@Tool.Src[DefNode.StartPos]);
        end;
        DefNode:=DefNode.NextBrother;
      end;
      Tool.CleanPosToCaret(Node.StartPos,StartXY);
      // a statement without semicolon ends at the next atom
      Tool.CleanPosToCaret(Node.EndPos,EndXY);
      Actual:=Actual+Names+' '+IntToStr(StartXY.Y)+'-'+IntToStr(EndXY.Y)+';';
    end;
    Node:=Node.Next;
  end;
  AssertEquals('scopes of inline variables',Expected,Actual);
end;

procedure TTestPascalParser.TestParse_InlineVar;
begin
  Add([
  'program test1;',
  '{$mode objfpc}{$modeswitch inlinevars}',
  'type TArr = array of byte;',
  'begin',
  '  var a: word;',
  '  var b, c: longint;',
  '  var d: byte := 3;',
  '  var e := d+1;',
  '  var p: ^byte := nil;',
  '  var s: set of byte := [];',
  '  var r: record x: word; end;',
  '  var f: array[1..2] of byte;',
  '  e:=1;',
  'end.']);
  Check_InlineVar_Scopes('a 5-14;b,c 6-14;d 7-14;e 8-14;p 9-14;s 10-14;r 11-14;f 12-14;');
end;

procedure TTestPascalParser.TestParse_InlineVar_Const;
begin
  Add([
  'program test1;',
  '{$mode objfpc}{$modeswitch inlinevars}',
  'begin',
  '  const a = 3;',
  '  const b: word = 4;',
  '  begin',
  '    const c = ''c'';',
  '  end;',
  'end.']);
  Check_InlineVar_Scopes('a 4-9;b 5-9;c 7-8;');
end;

procedure TTestPascalParser.TestParse_InlineVar_For;
begin
  Add([
  'program test1;',
  '{$mode objfpc}{$modeswitch inlinevars}',
  'var arr: array of byte;',
  'begin',
  '  for var a := 1 to 3 do ;',
  '  for var b: byte := 3 downto 1 do begin',
  '    a:=b;',
  '  end;',
  '  for var c in arr do',
  '    for var d: byte in arr do',
  '      a:=d;',
  '  for a in arr do ;',
  'end.']);
  Check_InlineVar_Scopes('a 5-5;b 6-8;c 9-11;d 10-11;');
end;

procedure TTestPascalParser.TestParse_InlineVar_SingleStatement;
begin
  Add([
  'program test1;',
  '{$mode objfpc}{$modeswitch inlinevars}',
  'begin',
  '  if true then',
  '    var a := 1',
  '  else',
  '    var b := 2;',
  '  while false do',
  '    var c: word;',
  '  case 1 of',
  '  1: var d := 1;',
  '  2: ;',
  '  end;',
  '  if true then',
  '    for var e := 1 to 2 do ;',
  '  var f := 1;',
  'end.']);
  Check_InlineVar_Scopes('a 5-6;b 7-7;c 9-9;d 11-11;e 15-15;f 16-17;');
end;

procedure TTestPascalParser.TestParse_InlineVar_StatementLists;
begin
  Add([
  'program test1;',
  '{$mode objfpc}{$modeswitch inlinevars}',
  'label l;',
  'begin',
  '  repeat',
  '    var a := 1;',
  '  until true;',
  '  try',
  '    var b := 1;',
  '  finally',
  '    var c := 1;',
  '  end;',
  '  try',
  '    var d := 1;',
  '  except',
  '    on E: TObject do',
  '      var e1 := 1;',
  '    else',
  '      var g := 1;',
  '  end;',
  '  case 1 of',
  '  1: ;',
  '  else',
  '    var h := 1;',
  '  end;',
  '  l: var i := 1;',
  'end.']);
  Check_InlineVar_Scopes('a 6-7;b 9-10;c 11-12;d 14-15;e1 17-17;g 19-20;h 24-25;i 26-27;');
end;

procedure TTestPascalParser.TestParse_InlineVar_ProcType;
begin
  Add([
  'program test1;',
  '{$mode objfpc}{$modeswitch inlinevars}',
  'begin',
  '  var a: procedure;',
  '  var b: procedure stdcall := nil;',
  '  var c: function(x: word): byte of object := nil;',
  '  var d: array of procedure;',
  '  d:=nil;',
  'end.']);
  Check_InlineVar_Scopes('a 4-9;b 5-9;c 6-9;d 7-9;');
end;

procedure TTestPascalParser.TestParse_InlineVar_AnonymousFunction;
begin
  Add([
  'program test1;',
  '{$mode objfpc}{$modeswitch anonymousfunctions}{$modeswitch functionreferences}{$modeswitch inlinevars}',
  'begin',
  '  var a := function(x: word): word',
  '    begin',
  '      var b := x;',
  '      Result:=b;',
  '    end;',
  '  const c = procedure begin end;',
  '  a(3);',
  'end.']);
  Check_InlineVar_Scopes('a 4-11;b 6-8;c 9-11;');
end;

procedure TTestPascalParser.TestParse_InlineVar_InitFinalization;
begin
  Add([
  'unit test1;',
  '{$mode objfpc}{$modeswitch inlinevars}',
  'interface',
  'implementation',
  'initialization',
  '  var a := 1;',
  '  for var b := 1 to 2 do ;',
  'finalization',
  '  var c := 1;',
  'end.']);
  Check_InlineVar_Scopes('a 6-8;b 7-7;c 9-10;');
end;

procedure TTestPascalParser.TestParse_InlineVar_NoModeSwitchFail;
begin
  Add([
  'program test1;',
  '{$mode delphi}',
  'begin',
  '  var i: word;',
  'end.']);
  CheckParseError(CodeXYPosition(3,4,Code),
    'unexpected keyword "var" in begin..end found. start at (3,1)');
end;

procedure TTestPascalParser.TestParseProcAnoArg;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  'procedure DoIt;',
  'begin',
  '  DoIt(procedure begin end);',
  '  DoIt(procedure(var v: word; const c: word; out o: word) begin end);',
  '  DoIt(procedure assembler asm end);',
  '  DoIt(procedure var w:word; begin end);',
  '  DoIt(procedure const c=3; begin end);',
  '  DoIt(procedure type p=procedure; begin end);',
  '  DoIt(procedure begin p:=function:word begin end end);',
  '  DoIt(procedure begin p:=procedure(w:word) begin end; end);',
  'end;',
  'begin',
  '  DoIt(procedure begin end);',
  '  DoIt(procedure begin p:=procedure(w:word) begin end; end);',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseProcAnoArgSubFunc;
begin
  Add([
  'program test1;',
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  'procedure DoIt;',
  'begin',
  '  DoIt(',
  '    procedure',
  '      function Fly: word;',
  '      begin InFly; end;',
  '    begin InAno1;',
  '    end);',
  '  DoIt(',
  '    procedure(v: word)',
  '      function Run: word;',
  '      begin InRun end;',
  '    begin InAno2;',
  '    end);',
  'end;',
  'begin',
  '  DoIt(',
  '    procedure',
  '      function Say: word;',
  '      begin InSay; end;',
  '    begin InAno3;',
  '    end);',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseThreadVar;
begin
  Add([
  'program test1;',
  'type',
  '  TTestClass = class',
  '    private class threadvar',
  '      foo:Boolean;',
  '  end;',
  '',
  'begin',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseMultilineStringFPC;
begin
  Add([
  'program test1;',
  '{$modeswitch multilinestrings}',
  'const',
  '  s = `First',
  'Second',
  'Third`;',
  '  a = ``;',
  '  b = `',
  '`#10`',
  'line`;',
  '  c = ''''``;',
  'begin',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseMultilineStringDelphi;
begin
  Add([
  'program test1;',
  '{$TEXTBLOCK Native comment: could be native/cr/lf/crlf}',
  'const',
  '  s = ''''''',
  '    First',
  '    Second''Lit', // skip single apostroph
  '    Third''''Lit', // skip double apostroph
  '    '''''';', // last line defines ignored indentation. here: cut 4
  '  a = ''''''OneLine'''''';',
  '  b = ''''; // empty string literal',
  '  c = ''''''''; // string literal in string literal',
  'begin',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseUnderscoreIsSeparator;
begin
  Add([
  'program test1;',
  '{$modeswitch underscoreisseparator}',
  'const',
  '  a = 1_000;',
  '  b = 1__0;',
  '  c = 1_0.3_4E5_6;',
  'begin',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseDirective_IF_SizeOf_Char;
begin
  Add([
  'program test1;',
  '{$modeswitch unicodestrings}',
  '{$if sizeof(char)=2}',
  'const t = 2;',
  '{$else}',
  'sizeof failed',
  '{$endif}',
  'begin',
  '']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseObjectSealedAbstract;
begin
  StartProgram;
  Add([
  'type',
  'TFoo = object',
  'end;',
  'TBar = object sealed (TFoo)',
  '  Field1:boolean;',
  'end;',
  'TBar2 = object abstract (TFoo)',
  '  Field1:boolean;',
  'end;',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestParseProcType_OfObjectDeprecated;
begin
  StartProgram;
  Add([
  'type',
  'TDeprecatedEvent = procedure(aUserData: Pointer) of object; deprecated ''DepriTE'';',
  'TDeprecatedProc = procedure(aUserData: Pointer); deprecated ''DepriTP'';',
  'TBird = record',
  '  DeprecatedEvent: procedure(aUserData: Pointer) of object;',
  '  Deprecated: word;',
  'end;',
  'TAnt = record',
  '  DeprecatedProc: procedure;',
  '  Deprecated: word;',
  'end;',
  'begin']);
  ParseModule;
end;

procedure TTestPascalParser.TestBuildSubTreeForProcHead_GenericProc;
// the generic parameters must not be mistaken for the function result

  function NodeAsStr(Tool: TCodeTool; Node: TCodeTreeNode): string;
  begin
    if Node=nil then
      Result:=''
    else
      Result:=Tool.ExtractNode(Node,[]);
  end;

var
  Tool: TCodeTool;
  Node, ResultNode: TCodeTreeNode;
  ProcName, ResultStr: string;
  Cnt: integer;
begin
  StartProgram;
  Add([
  '{$mode delphi}',
  'procedure Run<T>;',
  'begin',
  'end;',
  'function Fly<T>: word;',
  'begin',
  'end;',
  'procedure Walk;',
  'begin',
  'end;',
  'function Swim: boolean;',
  'begin',
  'end;',
  'begin',
  'end.']);
  DoParseModule(Code,Tool);

  Cnt:=0;
  Node:=Tool.Tree.Root;
  while Node<>nil do begin
    if Node.Desc=ctnProcedure then begin
      inc(Cnt);
      ProcName:=Tool.ExtractProcName(Node,[phpWithoutGenericParams]);
      Tool.BuildSubTreeForProcHead(Node,ResultNode);
      ResultStr:=NodeAsStr(Tool,ResultNode);
      if ProcName='Run' then
        AssertEquals('result of "procedure Run<T>"','',ResultStr)
      else if ProcName='Fly' then
        AssertEquals('result of "function Fly<T>: word"','word',ResultStr)
      else if ProcName='Walk' then
        AssertEquals('result of "procedure Walk"','',ResultStr)
      else if ProcName='Swim' then
        AssertEquals('result of "function Swim: boolean"','boolean',ResultStr)
      else
        Fail('unexpected procedure "'+ProcName+'"');
      // GetProcResultNode must return the same
      AssertEquals('GetProcResultNode of "'+ProcName+'"',ResultStr,
                   NodeAsStr(Tool,Tool.GetProcResultNode(Node)));
    end;
    Node:=Node.Next;
  end;
  AssertEquals('number of procedures',4,Cnt);
end;

procedure TTestPascalParser.TestGetProcResultNode;
var
  Tool: TCodeTool;
  Node, ResultNode: TCodeTreeNode;
begin
  StartProgram;
  Add([
  'procedure Fly(a: word);',
  'begin',
  'end;',
  'function Fly(a: boolean): boolean;',
  'begin',
  'end;',
  'operator =() IsEqual: boolean;',
  'begin',
  'end;',
  'begin',
  'end.']);
  DoParseModule(Code,Tool);

  Node:=Tool.Tree.Root;
  while Node<>nil do begin
    if Node.Desc=ctnProcedure then begin
      ResultNode:=Tool.GetProcResultNode(Node);
      debugln('TTestPascalParser.TestGetProcResultNode Proc="',
        Tool.ExtractProcHead(Node,[phpWithStart,phpWithVarModifiers,phpWithParameterNames,
                                   phpWithResultType,phpWithOfObject,phpWithCallingSpecs]),'"');
      debugln('TTestPascalParser.TestGetProcResultNode Result=',ResultNode.DescAsString,'="',
               Tool.ExtractNode(ResultNode,[]),'"');
    end;
    Node:=Node.Next;
  end;
end;

procedure TTestPascalParser.TestVarTypeSectionEndAtGenericProc;
begin
  Add([
  'program Project1;',
  '{$Mode objfpc}',
  'var a: integer;',
  'generic procedure Foo<P>;',
  'begin',
  'end;',
  'begin',
  'specialize Foo<byte>;',
  'end.'
  ]);
  ParseModule;

  Add([
  'program Project1;',
  '{$Mode objfpc}',
  'const a = 1;',
  'generic procedure Foo<P>;',
  'begin',
  'end;',
  'begin',
  'specialize Foo<byte>;',
  'end.'
  ]);
  ParseModule;

  Add([
  'program Project1;',
  '{$Mode objfpc}',
  'type a = integer;',
  'generic procedure Foo;',
  'begin',
  'end;',
  'begin',
  'specialize Foo<byte>;',
  'end.'
  ]);
  ParseModule;
end;

procedure TTestPascalParser.TestVarWithClassOf;
begin
  StartProgram;
  Add([
  'procedure Foo;',
  'const c1:  class of TObject = nil;',
  'type  T1 = class of TObject;',
  'var   v1:  class of TObject;',
  'v2:  class of TObject = nil;',
  'begin',
  'end;',
  '',
  'const c1:  class of TObject = nil;',
  'type  T1 = class of TObject;',
  'var   v1:  class of TObject;',
  'v2:  class of TObject = nil;',
  'begin',
  '',
  'end.'
  ]);
  ParseModule;
end;

procedure TTestPascalParser.TestReadPriorAtom;
var
  Tool: TCodeTool;
  ForwardAtoms: array of TAtomPosition;
  AtomCount, i, OrigRootStartPos: Integer;
  Expected: TAtomPosition;
  AtomText: String;

  procedure CheckSnippetFirstAtom(const Snippet, ExpectedText: string;
    ExpectedFlag: TCommonAtomFlag);
  var
    SubTool: TCodeTool;
  begin
    FCode.Source := Snippet;
    CodeToolBoss.Explore(FCode, SubTool, False);
    AssertNotNull('SubTool for snippet: ' + Snippet, SubTool);
    SubTool.CurNode := nil;
    SubTool.MoveCursorToCleanPos(Length(ExpectedText) + 1);
    SubTool.ReadPriorAtom;
    AssertEquals('Snippet [' + Snippet + '] StartPos', 1, SubTool.CurPos.StartPos);
    AssertEquals('Snippet [' + Snippet + '] EndPos', Length(ExpectedText) + 1, SubTool.CurPos.EndPos);
    AssertEquals('Snippet [' + Snippet + '] Atom', ExpectedText, SubTool.GetAtom);
    AssertEquals('Snippet [' + Snippet + '] Flag',
      CommonAtomFlagNames[ExpectedFlag], CommonAtomFlagNames[SubTool.CurPos.Flag]);
  end;

begin
  Add([
    'program TestPrior;',
    '{$mode objfpc}{$H+}',
    '{$modeswitch underscoreisseparator}',
    'type',
    '  TRange = 0..255;',
    '  TRec = record',
    '    e: Integer;',
    '    e2: Integer;',
    '  end;',
    'const',
    '  F1 = 0.5;',
    '  F2 = 1.25;',
    '  F3 = 1e-5;',
    '  F4 = 1e+5;',
    '  F5 = 1e-10;',
    '  F6 = 12.5e-5;',
    '  F7 = 1.25e+03;',
    '  F8 = 1_000;',
    '  F9 = 1_0.3_4E-5_6;',
    '  F10 = 1_0.3_4E+5_6;',
    '  H1 = $1A2F;',
    '  H2 = $DEAD;',
    '  B1 = %1010;',
    '  O1 = &077;',
    '  C1 = #10;',
    '  C2 = #$0A;',
    '  S1 = ''hi''#13#10;',
    '  S2 = ''hi''#$0D#$0A;',
    '  S3 = `multi`;',
    'var',
    '  Foo1, A_B_, _Lead, &end, &type, &var1: Integer;',
    '  Rec1: TRec;',
    '  P: Pointer;',
    'begin',
    '  Foo1 := 1 + 2;',
    '  &end := Rec1.e + Rec1.e2;',
    '  &var1 := &type;',
    '  P := @Foo1;',
    '  P := @&end;',
    'end.'
  ]);
  DoParseModule(Code, Tool);
  AssertNotNull('Tool parsed', Tool);
  AssertNotNull('Tree.Root', Tool.Tree.Root);

  // Collect all atoms forward
  AtomCount := 0;
  ForwardAtoms := nil;
  Tool.MoveCursorToCleanPos(1);
  repeat
    Tool.ReadNextAtom;
    if Tool.CurPos.StartPos > Tool.SrcLen then
      Break;
    if AtomCount = Length(ForwardAtoms) then
      SetLength(ForwardAtoms, AtomCount * 2 + 32);
    ForwardAtoms[AtomCount] := Tool.CurPos;
    Inc(AtomCount);
  until False;
  AssertTrue('Collected atoms', AtomCount > 50);

  // 1) Continuous backward scan from EOF with CurNode = nil (used not to crash on floats/exponents)
  Tool.CurNode := nil;
  Tool.MoveCursorToCleanPos(Tool.SrcLen + 1);
  for i := AtomCount - 1 downto 0 do
  begin
    Expected := ForwardAtoms[i];
    AtomText := Tool.GetAtom(Expected);
    Tool.ReadPriorAtom;
    AssertEquals('Backward[' + IntToStr(i) + ' "' + AtomText + '"] StartPos',
      Expected.StartPos, Tool.CurPos.StartPos);
    AssertEquals('Backward[' + IntToStr(i) + ' "' + AtomText + '"] EndPos',
      Expected.EndPos, Tool.CurPos.EndPos);
    if Tool.CurPos.Flag <> cafOtherOperator then
      AssertEquals('Backward[' + IntToStr(i) + ' "' + AtomText + '"] Flag',
        CommonAtomFlagNames[Expected.Flag], CommonAtomFlagNames[Tool.CurPos.Flag]);
  end;

  // 2) Fresh random-access backward read at every atom with CurNode <> nil (must not mutate CurNode.StartPos)
  Tool.CurNode := Tool.Tree.Root;
  OrigRootStartPos := Tool.Tree.Root.StartPos;
  for i := AtomCount - 1 downto 0 do
  begin
    Expected := ForwardAtoms[i];
    AtomText := Tool.GetAtom(Expected);
    Tool.MoveCursorToCleanPos(Expected.EndPos);
    Tool.ReadPriorAtom;
    AssertEquals('NodeStartPos preserved at [' + AtomText + ']',
      OrigRootStartPos, Tool.Tree.Root.StartPos);
    AssertEquals('RandomPrior[' + IntToStr(i) + ' "' + AtomText + '"] StartPos',
      Expected.StartPos, Tool.CurPos.StartPos);
    AssertEquals('RandomPrior[' + IntToStr(i) + ' "' + AtomText + '"] EndPos',
      Expected.EndPos, Tool.CurPos.EndPos);
    if Tool.CurPos.Flag <> cafOtherOperator then
      AssertEquals('RandomPrior[' + IntToStr(i) + ' "' + AtomText + '"] Flag',
        CommonAtomFlagNames[Expected.Flag], CommonAtomFlagNames[Tool.CurPos.Flag]);
  end;

  // 3) Edge cases at byte 1 and incomplete live-edit literals
  CheckSnippetFirstAtom('end.', 'end', cafEnd);
  CheckSnippetFirstAtom('&end;', '&end', cafWord);
  CheckSnippetFirstAtom('Foo1;', 'Foo1', cafWord);
  CheckSnippetFirstAtom('1.25;', '1.25', cafNone);
  CheckSnippetFirstAtom('1.5e', '1.5e', cafNone);
  CheckSnippetFirstAtom('''', '''', cafNone);
end;

initialization
  RegisterTest(TTestPascalParser);

end.

