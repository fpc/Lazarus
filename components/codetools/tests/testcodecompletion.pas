{
 Test with:
     ./runtests --format=plain --suite=TTestCodeCompletion
     ./runtests --format=plain --suite=TTestCodeCompletion.TestCompleteLocalVarForLoop

}

unit TestCodeCompletion;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,
  // FPCUnit
  TestRegistry,
  // LazUtils
  LazLoggerBase, LazFileUtils,
  // CodeTools
  CodeToolManager, CodeCache,
  // (project)
  TestFinddeclaration, TestStdCodetools;

type

  { TTestCodeCompletion }

  TTestCodeCompletion = class(TCustomTestCTStdCodetools)
  private
    procedure Test(Title: string; Src: array of string; Line, Col: integer;
      Expected: array of string);
  published
    // class completion: add missing method body
    procedure TestCompleteMethodBody_GenericObjFPC;
    procedure TestCompleteMethodBody_GenericDelphi;
    procedure TestCompleteMethodBody_GenericMethodObjFPC;
    procedure TestCompleteMethodBody_SpecializedFunctionResultObjFPC;
    procedure TestCompleteMethodBody_SpecializedFunctionResultDelphi;
    procedure TestCompleteMethodBody_GenericFunctionResultObjFPC;
    procedure TestCompleteMethodBody_GenericFunctionResultDelphi;
    procedure TestCompleteMethodBody_ParamGenericObjFPC;
    procedure TestCompleteMethodBody_ParamGenericDelphi;
    procedure TestCompleteMethodBody_Record_ClassOperator;
    procedure TestCompleteMethodBody_OverrideOverloadAbstract;
    // class completion: sync method arg name to body
    procedure TestMethodUpdateArgName_GenericObjFPC;
    procedure TestMethodUpdateArgName_GenericDelphi;
    procedure TestCompleteMethodSignature_Def_GenericObjFPC;
    procedure TestCompleteMethodSignature_Body_GenericObjFPC;
    procedure TestCompleteMethodSignature_Def_GenericDelphi;
    procedure TestCompleteMethodSignature_Body_GenericDelphi; // todo
    procedure TestCompleteMethodSignature_SkipAttribute;
    // class completion: sync method parentheses to body
    procedure TestCompleteMethodSignature_Empty_Parentheses;
    procedure TestCompleteMethodSignature_Without_Parentheses;
    // class completion: property
    procedure TestCompleteProperty_TypeWithUnitname;
    procedure TestCompleteProperty_WithReadWriteAsIdentifier;
    procedure TestCompleteProperty_TypeGenericObjFPC;
    procedure TestCompleteProperty_TypeGenericDelphi;
    procedure TestCompleteProperty_GenericObjFPC;
    procedure TestCompleteProperty_GenericDelphi;
    procedure TestCompleteProperty_Pointer;
    // class completion: insert first method body between other classes
    procedure TestCompleteClass_Unit_NewClass;
    procedure TestCompleteClass_Unit_NewClass_BehindOldClass;
    procedure TestCompleteClass_Unit_NewClass_InFrontOfOldClass;
    procedure TestCompleteClass_Unit_NewClass_BetweenOldClasses;
    procedure TestCompleteNestedClass_Unit_NewClass_BehindParentClass;

    // procedure completion
    procedure TestCompleteGenericProcBodyObjFpc;
    procedure TestCompleteGenericProcBodyDelphi;
    procedure TestCompleteGenericForwardProcBodyObjFpc;
    procedure TestCompleteGenericForwardProcBodyDelphi;
    // procedure completion: sync interface procedure to body
    procedure TestIntfProcUpdateArgName;
    procedure TestIntfCompleteMethodBody_ResultGenericObjFPC;
    procedure TestIntfCompleteMethodBody_ResultGenericDelphi;

    // method/procedure completion with constraints
    procedure TestCompleteGenericConstrainedProcBodyObjFpc;
    procedure TestCompleteGenericConstrainedProcBodyDelphi;
    procedure TestCompleteGenericConstrainedProcForwardBodyObjFpc;
    procedure TestCompleteGenericConstrainedProcForwardBodyDelphi;
    procedure TestCompleteGenericConstrainedMethodBodyObjFpc;
    procedure TestCompleteGenericConstrainedMethodBodyDelphi;

    // declare local variable
    procedure TestCompleteVariableWithSpecializedType;
    procedure TestCompleteSpecializedGenericsCollectionsEnumerator;
    procedure TestCompleteLocalVar_ForLoop;
    procedure TestCompleteLocalVar_ForLoopInProc;
    procedure TestCompleteLocalVar_Enum;
    procedure TestCompleteLocalVar_EnumUsedUnit;
    procedure TestCompleteLocalVar_EnumUsedUnitOverload;
    procedure TestCompleteLocalVar_EnumInClass;
    procedure TestCompleteLocalVar_EnumInClass2;
    procedure TestCompleteLocalVar_IfExpr;
    procedure TestCompleteLocalVar_IfExprCommonAncestor;
    procedure TestCompleteLocalVar_CaseExpr;
    procedure TestCompleteLocalVar_TryExpr;
    procedure TestCompleteLocalVar_InlineVar;
    procedure TestCompleteLocalVarForAnonymousFunction1;
    procedure TestCompleteLocalVarForAnonymousFunction2;
    procedure TestCompleteLocalVar_Initialization;
    procedure TestCompleteLocalVar_Finalization;

    // complete event assignment
    procedure TestCompleteEventAssignmentDelphi;
    procedure TestCompleteEventAssignmentObjFPC;
    procedure TestCompleteEventAssignmentObjFPC_AtName;
  end;

implementation

{ TTestCodeCompletion }

procedure TTestCodeCompletion.Test(Title: string; Src: array of string; Line,
  Col: integer; Expected: array of string);
var
  i, NewX, NewY, NewTopLine, BlockTopLine, BlockBottomLine: Integer;
  s: String;
  NewCode, Code: TCodeBuffer;
begin
  Code:=CodeToolBoss.CreateFile('test1.pas');
  try
    s:='';
    for i:=Low(Src) to High(Src) do
      s+=Src[i]+LineEnding;
    Code.Source:=s;

    if not CodeToolBoss.CompleteCode(Code,Col,Line,Line,NewCode,NewX,NewY,NewTopLine,
      BlockTopLine,BlockBottomLine,false)
    and (CodeToolBoss.ErrorDbgMsg<>'') then
    begin
      NewCode:=Code;
      NewY:=Line;
      NewX:=Col;
      if (CodeToolBoss.ErrorCode<>nil) and (CodeToolBoss.ErrorLine>0) then begin
        NewY:=CodeToolBoss.ErrorLine;
        NewX:=CodeToolBoss.ErrorColumn;
        NewCode:=CodeToolBoss.ErrorCode;
      end;
      WriteSource(NewCode.Filename,NewY,NewX);
      Fail(Title+': call CompleteCode failed: "'+CodeToolBoss.ErrorDbgMsg+'"');
    end;
    s:='';
    for i:=Low(Expected) to High(Expected) do
      s+=Expected[i]+LineEnding;
    CheckDiff(Title,s,Code.Source);
  finally
    Code.IsDeleted:=true;
  end;
end;

procedure TTestCodeCompletion.TestIntfProcUpdateArgName;
begin
  Test('TestIntfProcUpdateArgName',
    ['unit test1;'
    ,'interface'
    ,'procedure DoIt(NewName: longint);'
    ,'implementation'
    ,'procedure DoIt(OldName: longint);'
    ,'begin end;'
    ,'end.'],
    3,1,
    ['unit test1;'
    ,'interface'
    ,'procedure DoIt(NewName: longint);'
    ,'implementation'
    ,'procedure DoIt(NewName: longint);'
    ,'begin end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestMethodUpdateArgName_GenericObjFPC;
begin
  Test('TestMethodUpdateArgName_GenericObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  generic TBird<T: class> = class',
    '    procedure DoIt(NewName: string);',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(OldName: string);',
    'begin',
    'end;',
    'end.'],
    9,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  generic TBird<T: class> = class',
    '    procedure DoIt(NewName: string);',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(NewName: string);',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestMethodUpdateArgName_GenericDelphi;
begin
  Test('TestMethodUpdateArgName_GenericDelphi',
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird<T: class> = class',
    '    procedure DoIt(NewName: string);',
    '  end;',
    'implementation',
    'procedure TBird<T>.DoIt(OldName: string);',
    'begin',
    'end;',
    'end.'],
    9,1,
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird<T: class> = class',
    '    procedure DoIt(NewName: string);',
    '  end;',
    'implementation',
    'procedure TBird<T>.DoIt(NewName: string);',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestIntfCompleteMethodBody_ResultGenericObjFPC;
begin
  Test('TestIntfCompleteMethodBody_ResultGenericObjFPC',
    ['unit test1;'
    ,'{$mode objfpc}{$H+}'
    ,'interface'
    ,'type'
    ,'generic TBird<T> = class'
    ,'end;'
    ,'function DoIt: specialize TBird<T>;'
    ,'implementation'
    ,'end.'],
    7,1,
    ['unit test1;'
    ,'{$mode objfpc}{$H+}'
    ,'interface'
    ,'type'
    ,'generic TBird<T> = class'
    ,'end;'
    ,'function DoIt: specialize TBird<T>;'
    ,'implementation'
    ,'function DoIt: specialize TBird<T>;'
    ,'begin'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestIntfCompleteMethodBody_ResultGenericDelphi;
begin
  Test('TestIntfCompleteMethodBody_ResultGenericDelphi',
    ['unit test1;'
    ,'{$mode delphi}{$H+}'
    ,'interface'
    ,'type'
    ,'TBird<T> = class'
    ,'end;'
    ,'function DoIt: TBird<T>;'
    ,'implementation'
    ,'end.'],
    7,1,
    ['unit test1;'
    ,'{$mode delphi}{$H+}'
    ,'interface'
    ,'type'
    ,'TBird<T> = class'
    ,'end;'
    ,'function DoIt: TBird<T>;'
    ,'implementation'
    ,'function DoIt: TBird<T>;'
    ,'begin'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteGenericConstrainedProcBodyObjFpc;
begin
  (* constraints in the interface section must be removed from the declaration in the implementation *)
  Test('TestCompleteGenericConstrainedProcBodyObjFpc',
  ['unit Unit1;',
  '{$mode ObjFPC}',
  'interface',
  'type generic TGen<X> = class end;',
  'generic procedure Foo1<A,B>(p1: A);',
  'generic procedure Foo2<A;B>(p1: A);',
  'generic procedure Foo3<A: TObject;B>(p1: A);',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A);',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A);',
  'generic procedure Foo6<const A: integer;B: TObject;C>(p1: B);',
  'generic procedure Foo7<A;B: TObject;const C: integer>(p1: A);',
  '',
  'implementation',
  '',
  'end.'
  ],
  6,1,
  ['unit Unit1;',
  '{$mode ObjFPC}',
  'interface',
  'type generic TGen<X> = class end;',
  'generic procedure Foo1<A,B>(p1: A);',
  'generic procedure Foo2<A;B>(p1: A);',
  'generic procedure Foo3<A: TObject;B>(p1: A);',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A);',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A);',
  'generic procedure Foo6<const A: integer;B: TObject;C>(p1: B);',
  'generic procedure Foo7<A;B: TObject;const C: integer>(p1: A);',
  '',
  'implementation',
  '',
  'generic procedure Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo6<A; B; C>(p1: B);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo7<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);

  // More const constrains test
  Test('TestCompleteGenericConstrainedProcBodyObjFpc',
  [
  'unit Unit1;',
  '{$mode ObjFPC}',
  'interface',
  'generic procedure Foo1<const A: integer; B>;',
  'generic procedure Foo2<A; const B: integer>;',
  'generic procedure Foo3<const A: word; const B: integer>;',
  'generic procedure Foo4<const A: word; const B,C: integer>;',
  'generic procedure Foo5<const A: word; B; const C: integer>;',
  'generic procedure Foo6<const A: word; B: TObject; const C: integer>;',
  '',
  'implementation',
  '',
  'end.'
  ],
  6,1,
  [
  'unit Unit1;',
  '{$mode ObjFPC}',
  'interface',
  'generic procedure Foo1<const A: integer; B>;',
  'generic procedure Foo2<A; const B: integer>;',
  'generic procedure Foo3<const A: word; const B: integer>;',
  'generic procedure Foo4<const A: word; const B,C: integer>;',
  'generic procedure Foo5<const A: word; B; const C: integer>;',
  'generic procedure Foo6<const A: word; B: TObject; const C: integer>;',
  '',
  'implementation',
  '',
  'generic procedure Foo1<A; B>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo2<A; B>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo3<A; B>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo4<A; B, C>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo5<A; B; C>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo6<A; B; C>;',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteGenericConstrainedProcBodyDelphi;
begin
  (* constraints in the interface section must be removed from the declaration in the implementation *)
  Test('TestCompleteGenericConstrainedProcBodyDelphi',
  ['unit Unit1;',
  '{$mode delphi}',
  'interface',
  'type TGen<X> = class end;',
  'procedure Foo1<A,B>(p1: A);',
  'procedure Foo2<A;B>(p1: A);',
  'procedure Foo3<A: TObject;B>(p1: A);',
  'procedure Foo4<A;B: TGen<byte>>(p1: A);',
  'procedure Foo5<A:TGen<byte>; B: TObject;C>(p1: A);',
  'procedure Foo6<const A: integer;B: TObject;C>(p1: B);',
  'procedure Foo7<A;B: TObject;const C: integer>(p1: A);',
  '',
  'implementation',
  '',
  'end.'
  ],
  6,1,
  ['unit Unit1;',
  '{$mode delphi}',
  'interface',
  'type TGen<X> = class end;',
  'procedure Foo1<A,B>(p1: A);',
  'procedure Foo2<A;B>(p1: A);',
  'procedure Foo3<A: TObject;B>(p1: A);',
  'procedure Foo4<A;B: TGen<byte>>(p1: A);',
  'procedure Foo5<A:TGen<byte>; B: TObject;C>(p1: A);',
  'procedure Foo6<const A: integer;B: TObject;C>(p1: B);',
  'procedure Foo7<A;B: TObject;const C: integer>(p1: A);',
  '',
  'implementation',
  '',
  'procedure Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo6<A; B; C>(p1: B);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo7<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);

  // More const constrains test
  Test('TestCompleteGenericConstrainedProcBodyObjFpc',
  [
  'unit Unit1;',
  '{$mode delphi}',
  'interface',
  'procedure Foo1<const A: integer; B>;',
  'procedure Foo2<A; const B: integer>;',
  'procedure Foo3<const A: word; const B: integer>;',
  'procedure Foo4<const A: word; const B,C: integer>;',
  'procedure Foo5<const A: word; B; const C: integer>;',
  'procedure Foo6<const A: word; B: TObject; const C: integer>;',
  '',
  'implementation',
  '',
  'end.'
  ],
  6,1,
  [
  'unit Unit1;',
  '{$mode delphi}',
  'interface',
  'procedure Foo1<const A: integer; B>;',
  'procedure Foo2<A; const B: integer>;',
  'procedure Foo3<const A: word; const B: integer>;',
  'procedure Foo4<const A: word; const B,C: integer>;',
  'procedure Foo5<const A: word; B; const C: integer>;',
  'procedure Foo6<const A: word; B: TObject; const C: integer>;',
  '',
  'implementation',
  '',
  'procedure Foo1<A; B>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo2<A; B>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo3<A; B>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo4<A; B, C>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo5<A; B; C>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo6<A; B; C>;',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteGenericConstrainedProcForwardBodyObjFpc;
begin
  (* generic procedure P<X: C>; forward;
     constraints should be stripped
     except "const" constraints
  *)

  (* In a UNIT (implementation section)  *)
  Test('TestCompleteGenericConstrainedProcForwardBodyObjFpc',
  ['unit u_genconstraint;',
  '{$mode ObjFPC}',
  'interface',
  'type generic TGen<X> = class end;',
  'implementation',
  'generic procedure Foo1<A,B>(p1: A); forward;',
  'generic procedure Foo2<A;B>(p1: A); forward;',
  'generic procedure Foo3<A: TObject;B>(p1: A); forward;',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A); forward;',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A); forward;',
  'generic procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'generic procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'end.'
  ],
  6,1,
  ['unit u_genconstraint;',
  '{$mode ObjFPC}',
  'interface',
  'type generic TGen<X> = class end;',
  'implementation',
  'generic procedure Foo1<A,B>(p1: A); forward;',
  'generic procedure Foo2<A;B>(p1: A); forward;',
  'generic procedure Foo3<A: TObject;B>(p1: A); forward;',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A); forward;',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A); forward;',
  'generic procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'generic procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'generic procedure Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo6<const A: integer; B; C>(p1: B);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo7<A; B; const C: integer>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);

  (* In a Program  *)
  Test('TestCompleteGenericConstrainedProcForwardBodyObjFpc',
  ['program gen_constraint;',
  '{$mode ObjFPC}',
  'type generic TGen<X> = class end;',
  'generic procedure Foo1<A,B>(p1: A); forward;',
  'generic procedure Foo2<A;B>(p1: A); forward;',
  'generic procedure Foo3<A: TObject;B>(p1: A); forward;',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A); forward;',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A); forward;',
  'generic procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'generic procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'begin',
  '',
  'end.'
  ],
  6,1,
  ['program gen_constraint;',
  '{$mode ObjFPC}',
  'type generic TGen<X> = class end;',
  'generic procedure Foo1<A,B>(p1: A); forward;',
  'generic procedure Foo2<A;B>(p1: A); forward;',
  'generic procedure Foo3<A: TObject;B>(p1: A); forward;',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A); forward;',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A); forward;',
  'generic procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'generic procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'generic procedure Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo6<const A: integer; B; C>(p1: B);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo7<A; B; const C: integer>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'begin',
  '',
  'end.'
  ]);

  // More const constrains test // Unit
  Test('TestCompleteGenericConstrainedProcForwardBodyObjFpc',
  [
  'unit Unit1;',
  '{$mode ObjFPC}',
  'interface',
  'implementation',
  '',
  'generic procedure Foo1<const A: integer; B>; forward;',
  'generic procedure Foo2<A; const B: integer>; forward;',
  'generic procedure Foo3<const A: word; const B: integer>; forward;',
  'generic procedure Foo4<const A: word; const B,C: integer>; forward;',
  'generic procedure Foo5<const A: word; B; const C: integer>; forward;',
  '',
  'end.'
  ],
  6,1,
  [
  'unit Unit1;',
  '{$mode ObjFPC}',
  'interface',
  'implementation',
  '',
  'generic procedure Foo1<const A: integer; B>; forward;',
  'generic procedure Foo2<A; const B: integer>; forward;',
  'generic procedure Foo3<const A: word; const B: integer>; forward;',
  'generic procedure Foo4<const A: word; const B,C: integer>; forward;',
  'generic procedure Foo5<const A: word; B; const C: integer>; forward;',
  '',
  'generic procedure Foo1<const A: integer; B>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo2<A; const B: integer>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo3<const A: word; const B: integer>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo4<const A: word; const B, C: integer>;',
  'begin',
  '',
  'end;',
  '',
  'generic procedure Foo5<const A: word; B; const C: integer>;',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteGenericConstrainedProcForwardBodyDelphi;
begin
  (* generic procedure P<X: C>; forward;
     constraints should be stripped
     except "const" constraints
  *)

  (* In a UNIT (implementation section)  *)
  Test('TestCompleteGenericConstrainedProcForwardBodyObjFpc',
  ['unit u_genconstraint;',
  '{$mode delphi}',
  'interface',
  'type TGen<X> = class end;',
  'implementation',
  'procedure Foo1<A,B>(p1: A); forward;',
  'procedure Foo2<A;B>(p1: A); forward;',
  'procedure Foo3<A: TObject;B>(p1: A); forward;',
  'procedure Foo4<A;B: TGen<byte>>(p1: A); forward;',
  'procedure Foo5<A: TGen<byte>; B: TObject;C>(p1: A); forward;',
  'procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'end.'
  ],
  6,1,
  ['unit u_genconstraint;',
  '{$mode delphi}',
  'interface',
  'type TGen<X> = class end;',
  'implementation',
  'procedure Foo1<A,B>(p1: A); forward;',
  'procedure Foo2<A;B>(p1: A); forward;',
  'procedure Foo3<A: TObject;B>(p1: A); forward;',
  'procedure Foo4<A;B: TGen<byte>>(p1: A); forward;',
  'procedure Foo5<A: TGen<byte>; B: TObject;C>(p1: A); forward;',
  'procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'procedure Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo6<const A: integer; B; C>(p1: B);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo7<A; B; const C: integer>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);


  (* In a Program  *)
  Test('TestCompleteGenericConstrainedProcForwardBodyDelphi',
  ['program gen_constraint;',
  '{$mode delphi}',
  'type TGen<X> = class end;',
  'procedure Foo1<A,B>(p1: A); forward;',
  'procedure Foo2<A;B>(p1: A); forward;',
  'procedure Foo3<A: TObject;B>(p1: A); forward;',
  'procedure Foo4<A;B: TGen<byte>>(p1: A); forward;',
  'procedure Foo5<A: TGen<byte>; B: TObject;C>(p1: A); forward;',
  'procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'begin',
  '',
  'end.'
  ],
  6,1,
  ['program gen_constraint;',
  '{$mode delphi}',
  'type TGen<X> = class end;',
  'procedure Foo1<A,B>(p1: A); forward;',
  'procedure Foo2<A;B>(p1: A); forward;',
  'procedure Foo3<A: TObject;B>(p1: A); forward;',
  'procedure Foo4<A;B: TGen<byte>>(p1: A); forward;',
  'procedure Foo5<A: TGen<byte>; B: TObject;C>(p1: A); forward;',
  'procedure Foo6<const A: integer;B: TObject;C>(p1: B); forward;',
  'procedure Foo7<A;B: TObject;const C: integer>(p1: A); forward;',
  '',
  'procedure Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo6<const A: integer; B; C>(p1: B);',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo7<A; B; const C: integer>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'begin',
  '',
  'end.'
  ]);

  // More const constrains test // Unit
  Test('TestCompleteGenericConstrainedProcForwardBodyDelphi',
  [
  'unit Unit1;',
  '{$mode delphi}',
  'interface',
  'implementation',
  '',
  'procedure Foo1<const A: integer; B>; forward;',
  'procedure Foo2<A; const B: integer>; forward;',
  'procedure Foo3<const A: word; const B: integer>; forward;',
  'procedure Foo4<const A: word; const B,C: integer>; forward;',
  'procedure Foo5<const A: word; B; const C: integer>; forward;',
  '',
  'end.'
  ],
  6,1,
  [
  'unit Unit1;',
  '{$mode delphi}',
  'interface',
  'implementation',
  '',
  'procedure Foo1<const A: integer; B>; forward;',
  'procedure Foo2<A; const B: integer>; forward;',
  'procedure Foo3<const A: word; const B: integer>; forward;',
  'procedure Foo4<const A: word; const B,C: integer>; forward;',
  'procedure Foo5<const A: word; B; const C: integer>; forward;',
  '',
  'procedure Foo1<const A: integer; B>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo2<A; const B: integer>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo3<const A: word; const B: integer>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo4<const A: word; const B, C: integer>;',
  'begin',
  '',
  'end;',
  '',
  'procedure Foo5<const A: word; B; const C: integer>;',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteGenericConstrainedMethodBodyObjFpc;
begin
  (* constraints in the class declaration must be removed from the declaration in the implementation *)

  Test('TestCompleteGenericConstrainedMethodBodyObjFpc',
  ['unit u_genconstraint;',
  '{$mode ObjFPC}',
  'interface',
  'type generic TGen<X> = class end;',
  'TClass = class',
  'generic procedure Foo1<A,B>(p1: A);',
  'generic procedure Foo2<A;B>(p1: A);',
  'generic procedure Foo3<A: TObject;B>(p1: A);',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A);',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A);',
  'end;',
  'implementation',
  '',
  'end.'
  ],
  6,1,
  ['unit u_genconstraint;',
  '{$mode ObjFPC}',
  'interface',
  'type generic TGen<X> = class end;',
  '',
  '{ TClass }',
  '',
  'TClass = class',
  'generic procedure Foo1<A,B>(p1: A);',
  'generic procedure Foo2<A;B>(p1: A);',
  'generic procedure Foo3<A: TObject;B>(p1: A);',
  'generic procedure Foo4<A;B: specialize TGen<byte>>(p1: A);',
  'generic procedure Foo5<A:specialize TGen<byte>; B: TObject;C>(p1: A);',
  'end;',
  'implementation',
  '',
  'generic procedure TClass.Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure TClass.Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure TClass.Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure TClass.Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'generic procedure TClass.Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);

end;

procedure TTestCodeCompletion.TestCompleteGenericConstrainedMethodBodyDelphi;
begin
  (* constraints in the class declaration must be removed from the declaration in the implementation *)

  Test('TestCompleteGenericConstrainedMethodBodyDelphi',
  ['unit u_genconstraint;',
  '{$mode delphi}',
  'interface',
  'type  TGen<X> = class end;',
  'TClass = class',
  'procedure Foo1<A,B>(p1: A);',
  'procedure Foo2<A;B>(p1: A);',
  'procedure Foo3<A: TObject;B>(p1: A);',
  'procedure Foo4<A;B: TGen<byte>>(p1: A);',
  'procedure Foo5<A:TGen<byte>; B: TObject;C>(p1: A);',
  'end;',
  'implementation',
  '',
  'end.'
  ],
  6,1,
  ['unit u_genconstraint;',
  '{$mode delphi}',
  'interface',
  'type  TGen<X> = class end;',
  '',
  '{ TClass }',
  '',
  'TClass = class',
  'procedure Foo1<A,B>(p1: A);',
  'procedure Foo2<A;B>(p1: A);',
  'procedure Foo3<A: TObject;B>(p1: A);',
  'procedure Foo4<A;B: TGen<byte>>(p1: A);',
  'procedure Foo5<A:TGen<byte>; B: TObject;C>(p1: A);',
  'end;',
  'implementation',
  '',
  'procedure TClass.Foo1<A, B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure TClass.Foo2<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure TClass.Foo3<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure TClass.Foo4<A; B>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'procedure TClass.Foo5<A; B; C>(p1: A);',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);

end;

procedure TTestCodeCompletion.TestCompleteMethodSignature_Def_GenericObjFPC;
begin
  Test('TestCompleteMethodSignature_Def_GenericObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TBird<T: class> = class',
    '    procedure DoIt(s: string);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(s: char);',
    'begin',
    'end;',
    'procedure TBird.DoIt;',
    'begin',
    'end;',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  generic TBird<T: class> = class',
    '    procedure DoIt(s: string);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(s: string);',
    'begin',
    'end;',
    'procedure TBird.DoIt;',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodSignature_Body_GenericObjFPC;
begin
  Test('TestCompleteMethodSignature_Body_GenericObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TBird<T: class> = class',
    '    procedure DoIt(s: string);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(s: char);',
    'begin',
    'end;',
    'procedure TBird.DoIt;',
    'begin',
    'end;',
    'end.'],
    10,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TBird<T: class> = class',
    '    procedure DoIt(s: char);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(s: char);',
    'begin',
    'end;',
    'procedure TBird.DoIt;',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodSignature_Def_GenericDelphi;
begin
  Test('TestCompleteMethodSignature_Def_GenericDelphi',
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '  TBird<T: class> = class',
    '    procedure DoIt(s: string);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird<T>.DoIt(s: char);',
    'begin',
    'end;',
    'procedure TBird<T>.DoIt;',
    'begin',
    'end;',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird<T: class> = class',
    '    procedure DoIt(s: string);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird<T>.DoIt(s: string);',
    'begin',
    'end;',
    'procedure TBird<T>.DoIt;',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodSignature_Body_GenericDelphi;
begin
  exit;
  Test('TestCompleteMethodSignature_Body_GenericDelphi',
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '  TBird<T: class> = class',
    '    procedure DoIt(s: string);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird<T>.DoIt(s: char);',
    'begin',
    'end;',
    'procedure TBird<T>.DoIt;',
    'begin',
    'end;',
    'end.'],
    10,1,
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '  TBird<T: class> = class',
    '    procedure DoIt(s: char);',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'procedure TBird<T>.DoIt(s: char);',
    'begin',
    'end;',
    'procedure TBird<T>.DoIt;',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodSignature_SkipAttribute;
begin
  Test('TestCompleteMethodSignature_SkipAttribute',
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '  TBird = class',
    '    procedure DoIt([Ref] o: TObject);',
    '    procedure DoIt(const [Ref]b: TBird);',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(o : TObject);',
    'begin',
    'end;',
    'procedure TBird.DoIt(const b: TBird);',
    'begin',
    'end;',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '    procedure DoIt([Ref] o: TObject);',
    '    procedure DoIt(const [Ref]b: TBird);',
    '  end;',
    'implementation',
    'procedure TBird.DoIt(o: TObject);',
    'begin',
    'end;',
    'procedure TBird.DoIt(const b: TBird);',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_GenericObjFPC;
begin
  Test('TestCompleteMethodBody_GenericObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TBird<T: class> = class',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  generic TBird<T: class> = class',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    '',
    'procedure TBird.DoIt;',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_GenericDelphi;
begin
  Test('TestCompleteMethodBody_GenericDelphi',
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '  TBird<T: class;U> = class',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird<T: class;U> = class',
    '    procedure DoIt;',
    '  end;',
    'implementation',
    '',
    'procedure TBird<T, U>.DoIt;',
    'begin',
    '',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_GenericMethodObjFPC;
begin
  Test('TestCompleteMethodBody_GenericMethodObjFPC',
    ['unit test1;',
    '{$mode objfpc}',
    'interface',
    'type',
    '  TBird = class',
    '    generic class procedure DoIt<P>(i: P);',
    '  end;',
    'implementation',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode objfpc}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '    generic class procedure DoIt<P>(i: P);',
    '  end;',
    'implementation',
    '',
    'generic class procedure TBird.DoIt<P>(i: P);',
    'begin',
    '',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_SpecializedFunctionResultObjFPC;
begin
  Test('TestCompleteMethodBody_SpecializedFunctionResultObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TBird<T: class> = class',
    '    function DoIt: specialize TBird<T>;',
    '  end;',
    'implementation',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  generic TBird<T: class> = class',
    '    function DoIt: specialize TBird<T>;',
    '  end;',
    'implementation',
    '',
    'function TBird.DoIt: specialize TBird<T>;',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_SpecializedFunctionResultDelphi;
begin
  Test('TestCompleteMethodBody_SpecializedFunctionResultDelphi',
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '  TBird<T: class> = class',
    '    function DoIt: TBird<T>;',
    '  end;',
    'implementation',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird<T: class> = class',
    '    function DoIt: TBird<T>;',
    '  end;',
    'implementation',
    '',
    'function TBird<T>.DoIt: TBird<T>;',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_GenericFunctionResultObjFPC;
begin
  Test('TestCompleteMethodBody_GenericFunctionResultObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    '{$ModeSwitch advancedrecords}',
    'interface',
    'type',
    '  TBird = class',
    '    Generic Function Fly<T> : T;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    '{$ModeSwitch advancedrecords}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '    Generic Function Fly<T> : T;',
    '  end;',
    'implementation',
    '',
    'generic function TBird.Fly<T>: T;',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_GenericFunctionResultDelphi;
begin
  Test('TestCompleteMethodBody_GenericFunctionResultDelphi',
    ['unit test1;',
    '{$mode delphi}{$H+}',
    '{$ModeSwitch advancedrecords}',
    'interface',
    'type',
    '  TBird = record',
    '    Function Fly<T> : T;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode delphi}{$H+}',
    '{$ModeSwitch advancedrecords}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = record',
    '    Function Fly<T> : T;',
    '  end;',
    'implementation',
    '',
    'function TBird.Fly<T> : T;',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_ParamGenericObjFPC;
begin
  Test('TestCompleteMethodBody_ParamGenericObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  TBird = class',
    '    procedure DoIt(i: specialize TGenList<longint>);',
    '    procedure DoIt2(i: specialize TGenList<specialize TGenObject<integer>>);',
    '  end;',
    'implementation',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '    procedure DoIt(i: specialize TGenList<longint>);',
    '    procedure DoIt2(i: specialize TGenList<specialize TGenObject<integer>>);',
    '  end;',
    'implementation',
    '',
    'procedure TBird.DoIt(i: specialize TGenList<longint>);',
    'begin',
    'end;',
    '',
    'procedure TBird.DoIt2(i: specialize TGenList<specialize TGenObject<integer>>);',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_ParamGenericDelphi;
begin
  Test('TestCompleteMethodBody_ParamGenericDelphi',
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '  TBird = class',
    '    procedure DoIt(i: TGenList<longint>);',
    '    procedure DoIt2(i: TGenList<TGenObject<longint>>);',
    '  end;',
    'implementation',
    'end.'],
    6,1,
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '    procedure DoIt(i: TGenList<longint>);',
    '    procedure DoIt2(i: TGenList<TGenObject<longint>>);',
    '  end;',
    'implementation',
    '',
    'procedure TBird.DoIt(i: TGenList<longint>);',
    'begin',
    'end;',
    '',
    'procedure TBird.DoIt2(i: TGenList<TGenObject<longint>>);',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_Record_ClassOperator;
begin
  Test('TestCompleteMethodBody_Record_ClassOperator',
    ['unit test1;',
    '{$mode objfpc}',
    '{$ModeSwitch advancedrecords}',
    'interface',
    'type',
    '  TBird = record',
    '    Foo: Integer;',
    '    class operator + (a,b:TBird):TBird; inline;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode objfpc}',
    '{$ModeSwitch advancedrecords}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = record',
    '    Foo: Integer;',
    '    class operator + (a,b:TBird):TBird; inline;',
    '  end;',
    'implementation',
    '',
    'class operator TBird.+(a,b:TBird):TBird;',
    'begin',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodBody_OverrideOverloadAbstract;
// issue 25618: no inherited call when the overridden overload is abstract
begin
  Test('TestCompleteMethodBody_OverrideOverloadAbstract',
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '  TA = class',
    '  public',
    '    procedure Foo(AItem: Int8); virtual; abstract; overload;',
    '    procedure Foo; overload;',
    '    function Bar(const s: string): integer; virtual; overload;',
    '    function Bar(i: integer): integer; virtual; abstract; overload;',
    '  end;',
    '  TB = class(TA)',
    '    procedure Foo(AItem: Int8); override; overload;',
    '    function Bar(const s: string): integer; override; overload;',
    '  end;',
    'implementation',
    'procedure TA.Foo;',
    'begin',
    'end;',
    'function TA.Bar(const s: string): integer;',
    'begin',
    'end;',
    'end.'],
    13,1,
    ['unit test1;',
    '{$mode delphi}',
    'interface',
    'type',
    '  TA = class',
    '  public',
    '    procedure Foo(AItem: Int8); virtual; abstract; overload;',
    '    procedure Foo; overload;',
    '    function Bar(const s: string): integer; virtual; overload;',
    '    function Bar(i: integer): integer; virtual; abstract; overload;',
    '  end;',
    '',
    '  { TB }',
    '',
    '  TB = class(TA)',
    '    procedure Foo(AItem: Int8); override; overload;',
    '    function Bar(const s: string): integer; override; overload;',
    '  end;',
    'implementation',
    'procedure TA.Foo;',
    'begin',
    'end;',
    'function TA.Bar(const s: string): integer;',
    'begin',
    'end;',
    '',
    'procedure TB.Foo(AItem: Int8);',
    'begin',
    'end;',
    '',
    'function TB.Bar(const s: string): integer;',
    'begin',
    '  Result:=inherited Bar(s);',
    'end;',
    '',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteProperty_TypeWithUnitname;
begin
  Test('TestCompleteProperty_TypeWithUnitname',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  TBird = class',
    '  public',
    '    property Wing: system.string;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '  private',
    '    fWing: system.string;',
    '    procedure SetWing(AValue: system.string);',
    '  public',
    '    property Wing: system.string read fWing write SetWing;',
    '  end;',
    'implementation',
    'procedure TBird.SetWing(AValue: system.string);',
    'begin',
    '  if fWing=AValue then Exit;',
    '  fWing:=AValue;',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteProperty_WithReadWriteAsIdentifier;
begin
  Test('TestCompleteProperty_WithReadWriteAsIdentifier',
  ['program project1;',
  'const stored = 2;',
  'type',
  'read = class',
  'public const',
  'default = nil;',
  'index = 1;',
  'public type',
  'read=read;',
  'write=read;',
  'end;',
  'index = record',
  'read:read;',
  'write:read;',
  'end;',
  'write=integer;',
  '',
  '{ TFoo }',
  '',
  'TFoo=class',
  'private',
  'default: index;',
  'FAbc: integer;',
  'function GetIa(AIndex: Integer): index;',
  'function IsBarStored: Boolean;',
  'public',
  'property Prop: index read  default write  default ;',
  'property i1: index index read.index read  GetIa;',
  'property i2: index index stored read  GetIa;',
  'property Bar: read.read read  default.read write default.write stored IsBarStored default read.default;',
  'end;',
  '',
  'begin',
  '',
  'end.'
  ],
  30,10,
  ['program project1;',
  'const stored = 2;',
  'type',
  'read = class',
  'public const',
  'default = nil;',
  'index = 1;',
  'public type',
  'read=read;',
  'write=read;',
  'end;',
  'index = record',
  'read:read;',
  'write:read;',
  'end;',
  'write=integer;',
  '',
  '{ TFoo }',
  '',
  'TFoo=class',
  'private',
  'default: index;',
  'FAbc: integer;',
  'function GetIa(AIndex: Integer): index;',
  'function IsBarStored: Boolean;',
  'public',
  'property Prop: index read  default write  default ;',
  'property i1: index index read.index read  GetIa;',
  'property i2: index index stored read  GetIa;',
  'property Bar: read.read read  default.read write default.write stored IsBarStored default read.default;',
  'end;',
  '',
  'function TFoo.GetIa(AIndex: Integer): index;',
  'begin',
  '',
  'end;',
  '',
  'function TFoo.IsBarStored: Boolean;',
  'begin',
  '',
  'end;',
  '',
  'begin',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteProperty_TypeGenericObjFPC;
begin
  Test('TestCompleteProperty_TypeGenericObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TLimb<T> = class end;',
    '  TBird = class',
    '  public',
    '    property Wing: specialize TLimb<string>;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TLimb<T> = class end;',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '  private',
    '    fWing: specialize TLimb<string>;',
    '    procedure SetWing(AValue: specialize TLimb<string>);',
    '  public',
    '    property Wing: specialize TLimb<string> read fWing write SetWing;',
    '  end;',
    'implementation',
    'procedure TBird.SetWing(AValue: specialize TLimb<string>);',
    'begin',
    '  if fWing=AValue then Exit;',
    '  fWing:=AValue;',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteProperty_TypeGenericDelphi;
begin
  Test('TestCompleteProperty_TypeGenericDelphi',
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '  TLimb<T> = class end;',
    '  TBird = class',
    '  public',
    '    property Wing: TLimb<string>;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '  TLimb<T> = class end;',
    '',
    '  { TBird }',
    '',
    '  TBird = class',
    '  private',
    '    fWing: TLimb<string>;',
    '    procedure SetWing(AValue: TLimb<string>);',
    '  public',
    '    property Wing: TLimb<string> read fWing write SetWing;',
    '  end;',
    'implementation',
    'procedure TBird.SetWing(AValue: TLimb<string>);',
    'begin',
    '  if fWing=AValue then Exit;',
    '  fWing:=AValue;',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteProperty_GenericObjFPC;
begin
  Test('TestCompleteProperty_GenericObjFPC',
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '  generic TBird<T> = class',
    '  public',
    '    property Wing: string;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode objfpc}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  generic TBird<T> = class',
    '  private',
    '    fWing: string;',
    '    procedure SetWing(AValue: string);',
    '  public',
    '    property Wing: string read fWing write SetWing;',
    '  end;',
    'implementation',
    'procedure TBird.SetWing(AValue: string);',
    'begin',
    '  if fWing=AValue then Exit;',
    '  fWing:=AValue;',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteProperty_Pointer;
begin
  Test('TestCompleteProperty_Pointer',
    ['program test1;',
    '{$mode delphi}{$H+}',
    '{$ModeSwitch AUTODEREF+}',
    'type',
    '  TTest = class',
    '    function GetMyInt(const aIndex: Integer): PInteger;',
    '    property MyInt[const aIndex: Integer]: PInteger read GetMyInt;',
    '  end;',
    'var t: TTest;',
    'begin',
    '  p := t.MyInt[1];',
    'end.'],
    11,3,
    ['program test1;',
    '{$mode delphi}{$H+}',
    '{$ModeSwitch AUTODEREF+}',
    'type',
    '  TTest = class',
    '    function GetMyInt(const aIndex: Integer): PInteger;',
    '    property MyInt[const aIndex: Integer]: PInteger read GetMyInt;',
    '  end;',
    'var t: TTest;',
    '  p: PInteger;',
    'begin',
    '  p := t.MyInt[1];',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteProperty_GenericDelphi;
begin
  Test('TestCompleteProperty_GenericDelphi',
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '  TBird<T> = class',
    '  public',
    '    function Fly(w: TArray<T>): TArray<T>;',
    '    property Wing: string;',
    '  end;',
    'implementation',
    'end.'],
    7,1,
    ['unit test1;',
    '{$mode delphi}{$H+}',
    'interface',
    'type',
    '',
    '  { TBird }',
    '',
    '  TBird<T> = class',
    '  private',
    '    fWing: string;',
    '    procedure SetWing(AValue: string);',
    '  public',
    '    function Fly(w: TArray<T>): TArray<T>;',
    '    property Wing: string read fWing write SetWing;',
    '  end;',
    'implementation',
    'procedure TBird<T>.SetWing(AValue: string);',
    'begin',
    '  if fWing=AValue then Exit;',
    '  fWing:=AValue;',
    'end;',
    'function TBird<T>.Fly(w: TArray<T>): TArray<T>;',
    'begin',
    'end;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteVariableWithSpecializedType;
begin
  Test('TestCompleteVariableWithSpecializedType',
    ['program Project1;',
    '{$mode objfpc}',
    'uses',
    '  Generics.Collections;',
    '',
    'type',
    '  TDict= specialize TDictionary<String, integer>;',
    '',
    'var',
    '  dict: TDict;',
    '',
    'begin',
    '  dict := TDict.Create();',
    '  dict.Add(''one'', 1);',
    '  dict.Add(''two'', 2);',
    '  apair:=dict.ExtractPair(''one'');',
    '  dict.free;',
    'end.'],
    16,3,
    ['program Project1;',
    '{$mode objfpc}',
    'uses',
    '  Generics.Collections;',
    '',
    'type',
    '  TDict= specialize TDictionary<String, integer>;',
    '',
    'var',
    '  dict: TDict;',
    '  apair: specialize TPair<String, integer>;',
    '',
    'begin',
    '  dict := TDict.Create();',
    '  dict.Add(''one'', 1);',
    '  dict.Add(''two'', 2);',
    '  apair:=dict.ExtractPair(''one'');',
    '  dict.free;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteSpecializedGenericsCollectionsEnumerator;
begin
  Test('TestCompleteSpecializedGenericsCollectionsEnumerator',
    ['program Project1;',
    '{$mode objfpc}',
    'uses',
    '  Generics.Collections;',
    '',
    'type',
    '  TDict= specialize TDictionary<String, integer>;',
    'var',
    '  dict: TDict;',
    '',
    'begin',
    '  dict := TDict.Create();',
    '  dict.Add(''two'', 2);',
    '  dict.Add(''three'', 3);',
    '  dict.Add(''one'', 1);',
    '',
    '  for xx in dict do begin',
    '    writeln(xx.Key,'' '',xx.Value);',
    '  end;',
    '  dict.free;',
    'end.'],
    17,7,
    ['program Project1;',
    '{$mode objfpc}',
    'uses',
    '  Generics.Collections;',
    '',
    'type',
    '  TDict= specialize TDictionary<String, integer>;',
    'var',
    '  dict: TDict;',
    '  xx: TDict.TDictionaryPair;',
    '',
    'begin',
    '  dict := TDict.Create();',
    '  dict.Add(''two'', 2);',
    '  dict.Add(''three'', 3);',
    '  dict.Add(''one'', 1);',
    '',
    '  for xx in dict do begin',
    '    writeln(xx.Key,'' '',xx.Value);',
    '  end;',
    '  dict.free;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_ForLoop;
begin
  Test('TestCompleteLocalVar_ForLoop',
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'begin',
    '  for i:=1 to 3 do ;',
    'end.'],
    4,7,
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'var',
    '  i: Integer;',
    'begin',
    '  for i:=1 to 3 do ;',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_ForLoopInProc;
begin
  Test('TestCompleteLocalVarFor_LoopInProc',
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'procedure Fly;',
    'begin',
    '  for i:=1 to 3 do ;',
    'end;',
    'begin',
    'end.'],
    5,7,
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'procedure Fly;',
    'var',
    '  i: Integer;',
    'begin',
    '  for i:=1 to 3 do ;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_Enum;
begin
  Test('TestCompleteLocalVar_Enum',
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'type TColor = (red,blue);',
    'procedure Fly;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.'],
    6,3,
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'type TColor = (red,blue);',
    'procedure Fly;',
    'var',
    '  c: TColor;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_IfExpr;
begin
  Test('TestCompleteLocalVar_IfExpr',
    ['program Project1;',
    '{$mode delphi}',
    'type TColor = (red,blue);',
    'procedure Fly(b: boolean);',
    'begin',
    '  c:=if b then red else blue;',
    'end;',
    'begin',
    'end.'],
    6,3,
    ['program Project1;',
    '{$mode delphi}',
    'type TColor = (red,blue);',
    'procedure Fly(b: boolean);',
    'var',
    '  c: TColor;',
    'begin',
    '  c:=if b then red else blue;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_IfExprCommonAncestor;
begin
  Test('TestCompleteLocalVar_IfExprCommonAncestor',
    ['program Project1;',
    '{$mode delphi}',
    'type',
    '  TAnimal = class end;',
    '  TAnt = class(TAnimal) end;',
    '  TBird = class(TAnimal) end;',
    'procedure Fly(b: boolean; Ant: TAnt; Bird: TBird);',
    'begin',
    '  a:=if b then Ant else Bird;',
    'end;',
    'begin',
    'end.'],
    9,3,
    ['program Project1;',
    '{$mode delphi}',
    'type',
    '  TAnimal = class end;',
    '  TAnt = class(TAnimal) end;',
    '  TBird = class(TAnimal) end;',
    'procedure Fly(b: boolean; Ant: TAnt; Bird: TBird);',
    'var',
    '  a: TAnimal;',
    'begin',
    '  a:=if b then Ant else Bird;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_CaseExpr;
begin
  Test('TestCompleteLocalVar_CaseExpr',
    ['program Project1;',
    '{$mode delphi}',
    'type TColor = (red,green,blue);',
    'procedure Fly(i: integer);',
    'begin',
    '  c:=case i of 1: red; 2: green; else blue end;',
    'end;',
    'begin',
    'end.'],
    6,3,
    ['program Project1;',
    '{$mode delphi}',
    'type TColor = (red,green,blue);',
    'procedure Fly(i: integer);',
    'var',
    '  c: TColor;',
    'begin',
    '  c:=case i of 1: red; 2: green; else blue end;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_TryExpr;
begin
  Test('TestCompleteLocalVar_TryExpr',
    ['program Project1;',
    '{$mode delphi}',
    'type TColor = (red,green,blue);',
    'procedure Fly(i: integer);',
    'begin',
    '  c:=try red except on E: TObject do green; else blue end;',
    'end;',
    'begin',
    'end.'],
    6,3,
    ['program Project1;',
    '{$mode delphi}',
    'type TColor = (red,green,blue);',
    'procedure Fly(i: integer);',
    'var',
    '  c: TColor;',
    'begin',
    '  c:=try red except on E: TObject do green; else blue end;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_EnumUsedUnit;
var
  RedUnit: TCodeBuffer;
begin
  RedUnit:=CodeToolBoss.CreateFile('unit1.pas');
  try
    RedUnit.Source:=
      'unit unit1;'+LineEnding
      +'interface'+LineEnding
      +'type TColor = (red,blue);'+LineEnding
      +'implementation'+LineEnding
      +'end.'+LineEnding;

  Test('TestCompleteLocalVar_EnumUsedUnit',
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'uses Unit1;',
    'procedure Fly;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.'],
    6,3,
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'uses Unit1;',
    'procedure Fly;',
    'var',
    '  c: TColor;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.']);
  finally
    RedUnit.IsDeleted:=true;
  end;
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_EnumUsedUnitOverload;
var
  RedUnit: TCodeBuffer;
begin
  RedUnit:=CodeToolBoss.CreateFile('unit1.pas');
  try
    RedUnit.Source:=
      'unit Unit1;'+LineEnding
      +'interface'+LineEnding
      +'type TColor = (red,blue);'+LineEnding
      +'implementation'+LineEnding
      +'end.'+LineEnding;

  Test('TestCompleteLocalVar_EnumUsedUnitOverload',
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'uses Unit1;',
    'type TColor = word;',
    'procedure Fly;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.'],
    7,3,
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'uses Unit1;',
    'type TColor = word;',
    'procedure Fly;',
    'var',
    '  c: Unit1.TColor;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.']);
  finally
    RedUnit.IsDeleted:=true;
  end;
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_EnumInClass;
begin
  Test('TestCompleteLocalVar_EnumInClass',
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'type',
    '  TBird = class',
    '  public type TColor = (red,green);',
    '  end;',
    'procedure Fly;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.'],
    9,3,
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'type',
    '  TBird = class',
    '  public type TColor = (red,green);',
    '  end;',
    'procedure Fly;',
    'var',
    '  c: TBird.TColor;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_EnumInClass2;
begin
  Test('TestCompleteLocalVar_EnumInClass2',
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'type',
    '  TBird = class',
    '  public',
    '    type TColor = (red,green);',
    '    procedure Fly;',
    '  end;',
    'procedure TBird.Fly;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.'],
    11,3,
    ['program Project1;',
    '{$mode objfpc}{$H+}',
    'type',
    '  TBird = class',
    '  public',
    '    type TColor = (red,green);',
    '    procedure Fly;',
    '  end;',
    'procedure TBird.Fly;',
    'var',
    '  c: TColor;',
    'begin',
    '  c:=Red;',
    'end;',
    'begin',
    'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodSignature_Empty_Parentheses;
begin
  Test('TestCompleteMethodSignature_Empty_Parentheses',
    ['unit SomeUnit;'
    ,'{$MODE OBJFPC}'
    ,'interface'
    ,'procedure Foo();'
    ,'implementation'
    ,'end.'],
    4,1,
    ['unit SomeUnit;'
    ,'{$MODE OBJFPC}'
    ,'interface'
    ,'procedure Foo();'
    ,'implementation'
    ,'procedure Foo();'
    ,'begin'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteMethodSignature_Without_Parentheses;
begin
  Test('TestCompleteMethodSignature_Without_Parentheses',
    ['unit SomeUnit;'
    ,'{$MODE OBJFPC}'
    ,'interface'
    ,'procedure Foo;'
    ,'implementation'
    ,'end.'],
    4,1,
    ['unit SomeUnit;'
    ,'{$MODE OBJFPC}'
    ,'interface'
    ,'procedure Foo;'
    ,'implementation'
    ,'procedure Foo;'
    ,'begin'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteEventAssignmentDelphi;
begin
  Test('TestCompleteEventAssignmentDelphi',
    ['unit SomeUnit;'
    ,'{$MODE DELPHI}'
    ,'interface'
    ,'type'
    ,'  TNotifyEvent = procedure(Sender: TObject) of object;'
    ,'  TBird = class'
    ,'  private'
    ,'  public'
    ,'    Eagle: TBird;'
    ,'    OnClick: TNotifyEvent;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,'procedure TBird.Fly;'
    ,'begin;'
    ,'  Eagle.OnClick:='
    ,'end;'
    ,'end.'],
    16,18,
    ['unit SomeUnit;'
    ,'{$MODE DELPHI}'
    ,'interface'
    ,'type'
    ,'  TNotifyEvent = procedure(Sender: TObject) of object;'
    ,'  { TBird }'
    ,'  TBird = class'
    ,'  private'
    ,'    procedure EagleClick(Sender: TObject);'
    ,'  public'
    ,'    Eagle: TBird;'
    ,'    OnClick: TNotifyEvent;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.EagleClick(Sender: TObject);'
    ,'begin'
    ,''
    ,'end;'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin;'
    ,'  Eagle.OnClick:=EagleClick;'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteEventAssignmentObjFPC;
begin
  Test('TestCompleteEventAssignmentDelphi',
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TNotifyEvent = procedure(Sender: TObject) of object;'
    ,'  TBird = class'
    ,'  private'
    ,'  public'
    ,'    Eagle: TBird;'
    ,'    OnClick: TNotifyEvent;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,'procedure TBird.Fly;'
    ,'begin;'
    ,'  Eagle.OnClick:='
    ,'end;'
    ,'end.'],
    16,18,
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TNotifyEvent = procedure(Sender: TObject) of object;'
    ,'  { TBird }'
    ,'  TBird = class'
    ,'  private'
    ,'    procedure EagleClick(Sender: TObject);'
    ,'  public'
    ,'    Eagle: TBird;'
    ,'    OnClick: TNotifyEvent;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.EagleClick(Sender: TObject);'
    ,'begin'
    ,''
    ,'end;'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin;'
    ,'  Eagle.OnClick:=@EagleClick;'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteEventAssignmentObjFPC_AtName;
begin
  Test('TestCompleteEventAssignmentDelphi',
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TNotifyEvent = procedure(Sender: TObject) of object;'
    ,'  TBird = class'
    ,'  private'
    ,'  public'
    ,'    Eagle: TBird;'
    ,'    OnClick: TNotifyEvent;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,'procedure TBird.Fly;'
    ,'begin;'
    ,'  Eagle.OnClick:=@OnEagled'
    ,'end;'
    ,'end.'],
    16,18,
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TNotifyEvent = procedure(Sender: TObject) of object;'
    ,'  { TBird }'
    ,'  TBird = class'
    ,'  private'
    ,'    procedure OnEagled(Sender: TObject);'
    ,'  public'
    ,'    Eagle: TBird;'
    ,'    OnClick: TNotifyEvent;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.OnEagled(Sender: TObject);'
    ,'begin'
    ,''
    ,'end;'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin;'
    ,'  Eagle.OnClick:=@OnEagled;'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteClass_Unit_NewClass;
// test creating the first method body of a class
begin
  Test('TestCompleteClass_Unit_NewClass',
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,'end.'],
    6,4,
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,''
    ,'  { TBird }'
    ,''
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteClass_Unit_NewClass_BehindOldClass;
// test if a new class is created behind
begin
  Test('TestCompleteClass_Unit_NewClass_BehindOldClass',
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  TCheetah = class'
    ,'    procedure Run;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'end.'],
    9,4,
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  { TCheetah }'
    ,'  TCheetah = class'
    ,'    procedure Run;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TCheetah.Run;'
    ,'begin'
    ,'end;'
    ,''
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteClass_Unit_NewClass_InFrontOfOldClass;
begin
  Test('TestCompleteClass_Unit_NewClass_BehindOldClass',
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  TCheetah = class'
    ,'    procedure Run;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TCheetah.Run;'
    ,'begin'
    ,'end;'
    ,''
    ,'end.'],
    6,4,
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  { TBird }'
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  TCheetah = class'
    ,'    procedure Run;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TCheetah.Run;'
    ,'begin'
    ,'end;'
    ,''
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteClass_Unit_NewClass_BetweenOldClasses;
begin
  Test('TestCompleteClass_Unit_NewClass_BetweenOldClasses',
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  TCheetah = class'
    ,'    procedure Run;'
    ,'  end;'
    ,'  TFish = class'
    ,'    procedure Swim;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TFish.Swim;'
    ,'begin'
    ,'end;'
    ,'end.'],
    9,4,
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  { TCheetah }'
    ,'  TCheetah = class'
    ,'    procedure Run;'
    ,'  end;'
    ,'  TFish = class'
    ,'    procedure Swim;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TCheetah.Run;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TFish.Swim;'
    ,'begin'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.
  TestCompleteNestedClass_Unit_NewClass_BehindParentClass;
begin
  Test('TestCompleteNestedClass_Unit_NewClass_BehindParentClass',
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'  type'
    ,'    TWing = class'
    ,'      procedure Flap;'
    ,'    end;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  TFish = class'
    ,'    procedure Swim;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TFish.Swim;'
    ,'begin'
    ,'end;'
    ,'end.'],
    8,4,
    ['unit SomeUnit;'
    ,'{$MODE ObjFPC}'
    ,'interface'
    ,'type'
    ,'  TBird = class'
    ,'  type'
    ,'    { TWing }'
    ,'    TWing = class'
    ,'      procedure Flap;'
    ,'    end;'
    ,'    procedure Fly;'
    ,'  end;'
    ,'  TFish = class'
    ,'    procedure Swim;'
    ,'  end;'
    ,'implementation'
    ,''
    ,'procedure TBird.Fly;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TBird.TWing.Flap;'
    ,'begin'
    ,'end;'
    ,''
    ,'procedure TFish.Swim;'
    ,'begin'
    ,'end;'
    ,'end.']);
end;

procedure TTestCodeCompletion.TestCompleteGenericProcBodyObjFpc;
begin
  Test('TestCompleteGenericProcBodyObjFpc',
  ['unit Unit1;',
  '{$mode objfpc}',
  'interface',
  'generic function MyFunc<T1,T2>(a: T1): T2;',
  'implementation',
  '',
  'end.'
  ],
  4,1,
  ['unit Unit1;',
  '{$mode objfpc}',
  'interface',
  'generic function MyFunc<T1,T2>(a: T1): T2;',
  'implementation',
  '',
  'generic function MyFunc<T1, T2>(a: T1): T2;',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteLocalVarForAnonymousFunction1;
begin
  Test('CompleteLocalVarForAnonymousFunction1',
  ['unit Unit1;',
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  '{$modeswitch functionreferences}',
  'interface',
  'type',
  'TProc = reference to procedure;',
  'procedure DoSomething(aProc: TProc);',
  'implementation',
  'begin',
  '  DoSomething(',
  '    procedure',
  '    begin',
  '      I := 1;',
  '    end);',
  'end.'
  ],
  14,6,
  ['unit Unit1;',
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  '{$modeswitch functionreferences}',
  'interface',
  'type',
  'TProc = reference to procedure;',
  'procedure DoSomething(aProc: TProc);',
  'implementation',
  'begin',
  '  DoSomething(',
  '    procedure',
  '    var',
  '      I: Integer;',
  '    begin',
  '      I := 1;',
  '    end);',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteLocalVarForAnonymousFunction2;
begin
  Test('CompleteLocalVarForAnonymousFunction2',
  ['unit Unit1;',
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  '{$modeswitch functionreferences}',
  'interface',
  'type',
  'TProc = reference to procedure;',
  'procedure DoSomething(aProc: TProc);',
  'implementation',
  'begin',
  '  DoSomething(',
  '    procedure',
  '    begin',
  '      DoSomething(',
  '        procedure',
  '        begin',
  '          begin',
  '            I := 1;',
  '          end',
  '        end);',
  '    end);',
  'end.'
  ],
  18,13,
  ['unit Unit1;',
  '{$mode objfpc}',
  '{$modeswitch anonymousfunctions}',
  '{$modeswitch functionreferences}',
  'interface',
  'type',
  'TProc = reference to procedure;',
  'procedure DoSomething(aProc: TProc);',
  'implementation',
  'begin',
  '  DoSomething(',
  '    procedure',
  '    begin',
  '      DoSomething(',
  '        procedure',
  '        var',
  '          I: Integer;',
  '        begin',
  '          begin',
  '            I := 1;',
  '          end',
  '        end);',
  '    end);',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_Initialization;
begin
  Test('TestCompleteLocalVar_Initialization',
  ['unit Unit1;',
  'interface',
  'implementation',
  'initialization',
  '  s := '''';',
  'end.'
  ],
  5,3,
  ['unit Unit1;',
  'interface',
  'implementation',
  '',
  'var',
  '  s: String;',
  '',
  'initialization',
  '  s := '''';',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_Finalization;
begin
  Test('TestCompleteLocalVar_Finalization',
  ['unit Unit1;',
  'interface',
  'implementation',
  'finalization',
  '  s := '''';',
  'end.'
  ],
  5,3,
  ['unit Unit1;',
  'interface',
  'implementation',
  '',
  'var',
  '  s: String;',
  '',
  'finalization',
  '  s := '''';',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteGenericProcBodyDelphi;
begin
  Test('TestCompleteGenericProcBodyDelphi',
  ['unit Unit1;',
  '{$mode delphi}',
  'interface',
  'function MyFunc<T1,T2>(a: T1): T2;',
  'implementation',
  '',
  'end.'
  ],
  4,1,
  [
  'unit Unit1;',
  '{$mode delphi}',
  'interface',
  'function MyFunc<T1,T2>(a: T1): T2;',
  'implementation',
  '',
  'function MyFunc<T1, T2>(a: T1): T2;',
  'begin',
  '',
  'end;',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteGenericForwardProcBodyObjFpc;
begin
  Test('TestCompleteGenericForwardProcBodyObjFpc',
  ['program Project1;',
  '{$mode objfpc}',
  'generic function MyFunc<T1,T2>(a: T1): T2; forward;',
  '',
  'begin',
  '',
  'end.'
  ],
  3,1,
  ['program Project1;',
  '{$mode objfpc}',
  'generic function MyFunc<T1,T2>(a: T1): T2; forward;',
  '',
  'generic function MyFunc<T1, T2>(a: T1): T2;',
  'begin',
  '',
  'end;',
  '',
  'begin',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteGenericForwardProcBodyDelphi;
begin
  Test('TestCompleteGenericForwardProcBodyDelphi',
  ['program Project1;',
  '{$mode delphi}',
  'function MyFunc<T1,T2>(a: T1): T2; forward;',
  '',
  'begin',
  '',
  'end.'
  ],
  3,1,
  ['program Project1;',
  '{$mode delphi}',
  'function MyFunc<T1,T2>(a: T1): T2; forward;',
  '',
  'function MyFunc<T1, T2>(a: T1): T2;',
  'begin',
  '',
  'end;',
  '',
  'begin',
  '',
  'end.'
  ]);
end;

procedure TTestCodeCompletion.TestCompleteLocalVar_InlineVar;
begin
  // cursor on the inline variable: nothing to declare
  Test('TestCompleteLocalVar_InlineVar',
    ['program Project1;',
    '{$mode objfpc}{$modeswitch inlinevars}',
    'procedure Fly;',
    'begin',
    '  var i := 3;',
    '  j:=i;',
    'end;',
    'begin',
    'end.'],
    5,7,
    ['program Project1;',
    '{$mode objfpc}{$modeswitch inlinevars}',
    'procedure Fly;',
    'begin',
    '  var i := 3;',
    '  j:=i;',
    'end;',
    'begin',
    'end.']);
  // use inferred type
  Test('TestCompleteLocalVar_InlineVar assign',
    ['program Project1;',
    '{$mode objfpc}{$modeswitch inlinevars}',
    'procedure Fly;',
    'begin',
    '  var i := 3;',
    '  j:=i;',
    'end;',
    'begin',
    'end.'],
    6,3,
    ['program Project1;',
    '{$mode objfpc}{$modeswitch inlinevars}',
    'procedure Fly;',
    'var',
    '  j: LongInt;',
    'begin',
    '  var i := 3;',
    '  j:=i;',
    'end;',
    'begin',
    'end.']);
end;

initialization
  RegisterTests([TTestCodeCompletion]);
end.

