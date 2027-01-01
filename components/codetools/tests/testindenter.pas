{
 Test all with:
   ./runtestscodetools --format=plain --suite=TTestIndenter

 Test specific with:
   ./runtestscodetools --format=plain --suite=TestIndent_InlineVar
}
unit TestIndenter;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,
  // FPCUnit
  fpcunit, TestRegistry,
  // CodeTools
  CodeBeautifier;

type

  { TTestIndenter }

  TTestIndenter = class(TTestCase)
  private
    procedure CheckIndent(const Lines: array of string; Expected: integer);
  published
    procedure TestIndent_InlineVar;
    procedure TestIndent_InlineVar_Typed;
    procedure TestIndent_InlineVar_Nested;
    procedure TestIndent_InlineVar_Const;
    procedure TestIndent_InlineVar_For;
    procedure TestIndent_InlineVar_NextEnd;
    procedure TestIndent_InlineVar_NextFinally;
    procedure TestIndent_InlineVar_NextUntil;
    procedure TestIndent_InlineVar_NextProc;
    procedure TestIndent_InlineVar_Initialization;
    procedure TestIndent_VarSection;
    procedure TestIndent_VarSection_AfterDanglingBegin;
    procedure TestIndent_Begin_Main;
    procedure TestIndent_Begin_Proc;
    procedure TestIndent_Begin_Nested;
    procedure TestIndent_Begin_NextBegin;
    procedure TestIndent_Begin_NextEnd;
    procedure TestIndent_Try;
    procedure TestIndent_Try_Statement;
    procedure TestIndent_Try_NextFinally;
    procedure TestIndent_Try_NextExcept;
    procedure TestIndent_Finally;
    procedure TestIndent_Finally_NextEnd;
    procedure TestIndent_Finally_AfterEnd;
    procedure TestIndent_Except;
    procedure TestIndent_Except_NextEnd;
    procedure TestIndent_Except_AfterEnd;
    procedure TestIndent_WhileDo;
    procedure TestIndent_WhileDo_Begin;
    procedure TestIndent_WhileDo_NextBegin_Learned;
    procedure TestIndent_WhileDo_AfterStatement;
    procedure TestIndent_Repeat;
    procedure TestIndent_Repeat_Statement;
    procedure TestIndent_Repeat_NextUntil;
    procedure TestIndent_Repeat_AfterUntil;
    procedure TestIndent_IfThen;
    procedure TestIndent_IfThen_Begin;
    procedure TestIndent_IfThen_NextBegin;
    procedure TestIndent_IfThen_AfterStatement;
    procedure TestIndent_IfThen_NextElse;
    procedure TestIndent_IfElse;
    procedure TestIndent_CaseOf;
    procedure TestIndent_CaseOf_AfterLabel;
    procedure TestIndent_CaseOf_Colon;
    procedure TestIndent_CaseOf_NextElse;
    procedure TestIndent_CaseOf_Else;
    procedure TestIndent_CaseOf_NextEnd;
    procedure TestIndent_WhileDo_NextBegin;
    procedure TestIndent_WhileDo_NextBegin_AfterSingleStatement;
    procedure TestIndent_WhileDo_NextBegin_LearnedIndent;
    procedure TestIndent_ForDo;
    procedure TestIndent_ForDo_NextBegin;
    procedure TestIndent_ForDo_NextBegin_AfterSingleStatement;
    procedure TestIndent_ForDo_NextBegin_LearnedIndent;
    procedure TestIndent_WithDo;
    procedure TestIndent_WithDo_NextBegin;
    procedure TestIndent_WithDo_NextBegin_AfterSingleStatement;
    procedure TestIndent_WithDo_NextBegin_LearnedIndent;
    procedure TestIndent_IfThen_NextBegin_AfterSingleStatement;
    procedure TestIndent_IfThen_NextBegin_LearnedIndent;
    procedure TestIndent_IfElse_NextBegin;
    procedure TestIndent_WhileDo_MultiLine;
    procedure TestIndent_WhileDo_MultiLine_NextBegin;
    procedure TestIndent_ForDo_MultiLine;
    procedure TestIndent_ForDo_MultiLine_NextBegin;
    procedure TestIndent_WithDo_MultiLine;
    procedure TestIndent_WithDo_MultiLine_NextBegin;
    procedure TestIndent_IfThen_MultiLine;
    procedure TestIndent_IfThen_MultiLine_NextBegin;
    procedure TestIndent_IfThen_MultiLine_Begin;
    procedure TestIndent_IfThen_MultiLine_NextEnd;
    procedure TestIndent_IfThen_MultiLine_NextElse;
    procedure TestIndent_IfThen_AfterStatementInLine;
    procedure TestIndent_CaseOf_MultiLine;
  end;

implementation

{ TTestIndenter }

procedure TTestIndenter.CheckIndent(const Lines: array of string;
  Expected: integer);
// the cursor position is marked with |
var
  Indenter: TFullyAutomaticBeautifier;
  Indent: TFABIndentationPolicy;
  Src: string;
  i, p: integer;
begin
  Src:='';
  for i:=Low(Lines) to High(Lines) do
    Src:=Src+Lines[i]+LineEnding;
  p:=Pos('|',Src);
  AssertTrue('missing cursor marker |',p>0);
  Delete(Src,p,1);

  Indenter:=TFullyAutomaticBeautifier.Create;
  try
    AssertTrue('GetIndent failed',Indenter.GetIndent(Src,p,true,true,Indent));
    AssertTrue('IndentValid',Indent.IndentValid);
    AssertEquals('Indent',Expected,Indent.Indent);
  finally
    Indenter.Free;
  end;
end;

procedure TTestIndenter.TestIndent_InlineVar;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  var i:=3;',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_InlineVar_Typed;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  var a: array[1..2] of integer;',
    '|',
    'end;',
    'begin',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_InlineVar_Nested;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  if true then begin',
    '    var i: integer:=3;',
    '|',
    '  end;',
    'end;',
    'begin',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_InlineVar_Const;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  const c = 3;',
    '|',
    'end;',
    'begin',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_InlineVar_For;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  for var i:=1 to 3 do',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_InlineVar_NextEnd;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  var i:=3;',
    '|end;',
    'begin',
    'end.'
    ],0);
end;

procedure TTestIndenter.TestIndent_InlineVar_NextFinally;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  try',
    '    var i:=3;',
    '|finally',
    '  end;',
    'end;',
    'begin',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_InlineVar_NextUntil;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  repeat',
    '    var i:=3;',
    '    inc(i);',
    '|until i>3;',
    'end;',
    'begin',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_InlineVar_NextProc;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  var i:=3;',
    'end;',
    '',
    'procedure DoSome;',
    'begin',
    '|',
    'end;',
    'begin',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_InlineVar_Initialization;
begin
  CheckIndent([
    'unit Foo;',
    'interface',
    'implementation',
    'initialization',
    '  var i:=3;',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_VarSection;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'var',
    '  i: integer;',
    '|',
    'begin',
    'end;',
    'begin',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_VarSection_AfterDanglingBegin;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '  if true then begin',
    '    Some;',
    '',
    'var',
    '  i: integer;',
    '|'
    ],2);
end;

procedure TTestIndenter.TestIndent_Begin_Main;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Begin_Proc;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    'begin',
    '|',
    'end;',
    'begin',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Begin_Nested;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  begin',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_Begin_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'procedure DoIt;',
    '|begin',
    'end;',
    'begin',
    'end.'
    ],0);
end;

procedure TTestIndenter.TestIndent_Begin_NextEnd;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  Some;',
    '|end.'
    ],0);
end;

procedure TTestIndenter.TestIndent_Try;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '|',
    '  finally',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_Try_Statement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '|',
    '  finally',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_Try_NextFinally;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '|finally',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Try_NextExcept;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '|except',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Finally;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '  finally',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_Finally_NextEnd;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '  finally',
    '    Some;',
    '|end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Finally_AfterEnd;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '  finally',
    '    Some;',
    '  end;',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Except;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '  except',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_Except_NextEnd;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '  except',
    '    Some;',
    '|end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Except_AfterEnd;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  try',
    '    Some;',
    '  except',
    '    Some;',
    '  end;',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WhileDo;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while true do',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_WhileDo_Begin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while true do begin',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_WhileDo_NextBegin_Learned;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while true do',
    '  begin',
    '    Some;',
    '  end;',
    '  while true do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WhileDo_AfterStatement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while true do',
    '    Some;',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Repeat;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  repeat',
    '|',
    '  until true;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_Repeat_Statement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  repeat',
    '    Some;',
    '|',
    '  until true;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_Repeat_NextUntil;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  repeat',
    '    Some;',
    '|until true;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_Repeat_AfterUntil;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  repeat',
    '    Some;',
    '  until true;',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_IfThen_Begin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then begin',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_IfThen_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen_AfterStatement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '    Some;',
    '|',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen_NextElse;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '    Some',
    '|else',
    '    Some;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfElse;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '    Some',
    '  else',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_CaseOf;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  case i of',
    '|',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_CaseOf_AfterLabel;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  case i of',
    '    1: Some;',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_CaseOf_Colon;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  case i of',
    '  1:',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_CaseOf_NextElse;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  case i of',
    '  1: Some;',
    '|else',
    '    Some;',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_CaseOf_Else;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  case i of',
    '  1: Some;',
    '  else',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_CaseOf_NextEnd;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  case i of',
    '    1: Some;',
    '|end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WhileDo_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while true do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WhileDo_NextBegin_AfterSingleStatement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while true do',
    '    Some;',
    '  while true do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WhileDo_NextBegin_LearnedIndent;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while true do',
    '    begin',
    '      Some;',
    '    end;',
    '  while true do',
    '|begin',
    '    end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_ForDo;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  for i:=1 to 3 do',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_ForDo_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  for i:=1 to 3 do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_ForDo_NextBegin_AfterSingleStatement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  for i:=1 to 3 do',
    '    Some;',
    '  for i:=1 to 3 do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_ForDo_NextBegin_LearnedIndent;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  for i:=1 to 3 do',
    '    begin',
    '      Some;',
    '    end;',
    '  for i:=1 to 3 do',
    '|begin',
    '    end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_WithDo;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  with Foo do',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_WithDo_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  with Foo do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WithDo_NextBegin_AfterSingleStatement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  with Foo do',
    '    Some;',
    '  with Foo do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WithDo_NextBegin_LearnedIndent;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  with Foo do',
    '    begin',
    '      Some;',
    '    end;',
    '  with Foo do',
    '|begin',
    '    end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_IfThen_NextBegin_AfterSingleStatement;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '    Some;',
    '  if true then',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen_NextBegin_LearnedIndent;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '    begin',
    '      Some;',
    '    end;',
    '  if true then',
    '|begin',
    '    end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_IfElse_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if true then',
    '    Some',
    '  else',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WhileDo_MultiLine;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while a',
    '      and b do',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_WhileDo_MultiLine_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  while a',
    '      and b do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_ForDo_MultiLine;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  for i:=1',
    '      to 3 do',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_ForDo_MultiLine_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  for i:=1',
    '      to 3 do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_WithDo_MultiLine;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  with Foo,',
    '      Bar do',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_WithDo_MultiLine_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  with Foo,',
    '      Bar do',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen_MultiLine;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if a',
    '      and b then',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_IfThen_MultiLine_NextBegin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if a',
    '      and b then',
    '|begin',
    '  end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen_MultiLine_Begin;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if a',
    '      and b then begin',
    '|',
    '  end;',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_IfThen_MultiLine_NextEnd;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if a',
    '      and b then begin',
    '    Some;',
    '|end;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen_MultiLine_NextElse;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  if a',
    '      and b then',
    '    Some',
    '|else',
    '    Some;',
    'end.'
    ],2);
end;

procedure TTestIndenter.TestIndent_IfThen_AfterStatementInLine;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  Some; if a then',
    '|',
    'end.'
    ],4);
end;

procedure TTestIndenter.TestIndent_CaseOf_MultiLine;
begin
  CheckIndent([
    'program Foo;',
    'begin',
    '  case a',
    '      +b of',
    '|',
    '  end;',
    'end.'
    ],2);
end;

initialization
  RegisterTest(TTestIndenter);

end.
