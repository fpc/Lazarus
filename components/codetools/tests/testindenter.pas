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

initialization
  RegisterTest(TTestIndenter);

end.
