{
  Tests for the shadow text used for incremental document synchronization.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.shadow.test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, lsp.types, lsp.document;

Type

  { TLSPShadowTest }

  TLSPShadowTest = class(TTestCase)
  private
    FShadow : TLSPTextShadow;
    FServerText : String;
    function OffsetOf(const aText : String; const aPos : TLSPPosition) : Integer;
    procedure Edit(aLinePos, aBytePos, aCount, aLineBrkCnt : Integer; const aText : String);
    procedure AssertRange(const aMsg : String; aStartLine, aStartChar, aEndLine, aEndChar : Integer);
    procedure AssertSynced(const aMsg : String);
  protected
    FLastRange : TLSPRange;
    FLastText : String;
    FLastResult : TLSPShadowResult;
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInsertText;
    procedure TestDeleteText;
    procedure TestDeletePastEndOfLine;
    procedure TestDeleteAfterEndOfLine;
    procedure TestSplitLine;
    procedure TestSplitAtLineStart;
    procedure TestInsertLines;
    procedure TestInsertLinesAtEnd;
    procedure TestJoinLines;
    procedure TestDeleteLines;
    procedure TestDeleteLastLines;
    procedure TestUTF16Columns;
    procedure TestUTF8Columns;
    procedure TestInvalidUntilSetText;
    procedure TestFailureInvalidates;
    procedure TestSameAs;
  end;

implementation

procedure TLSPShadowTest.SetUp;

begin
  FShadow:=TLSPTextShadow.Create;
  FServerText:='first'#10'second line'#10'third'#10;
  FShadow.SetText(FServerText);
end;


procedure TLSPShadowTest.TearDown;

begin
  FreeAndNil(FShadow);
end;


function TLSPShadowTest.OffsetOf(const aText: String; const aPos: TLSPPosition): Integer;

var
  lLine,lEnd : Integer;

begin
  Result:=1;
  For lLine:=1 to aPos.Line do
    begin
    While (Result<=Length(aText)) and (aText[Result]<>#10) do
      Inc(Result);
    Inc(Result);
    end;
  lEnd:=Result;
  While (lEnd<=Length(aText)) and (aText[lEnd]<>#10) do
    Inc(lEnd);
  if FShadow.UTF8 then
    Inc(Result,aPos.Character)
  else
    Inc(Result,LSPUTF16ToUTF8Offset(Copy(aText,Result,lEnd-Result),aPos.Character));
end;


procedure TLSPShadowTest.Edit(aLinePos, aBytePos, aCount, aLineBrkCnt: Integer; const aText: String);

var
  lStart,lEnd : Integer;

begin
  FLastResult:=FShadow.ApplyEdit(aLinePos,aBytePos,aCount,aLineBrkCnt,aText,FLastRange,FLastText);
  if FLastResult<>srChanged then
    exit;
  lStart:=OffsetOf(FServerText,FLastRange.StartPos);
  lEnd:=OffsetOf(FServerText,FLastRange.EndPos);
  FServerText:=Copy(FServerText,1,lStart-1)+FLastText+Copy(FServerText,lEnd,Length(FServerText));
end;


procedure TLSPShadowTest.AssertRange(const aMsg: String; aStartLine, aStartChar, aEndLine, aEndChar: Integer);

begin
  AssertTrue(aMsg+': result is a change',FLastResult=srChanged);
  AssertEquals(aMsg+': start line',aStartLine,FLastRange.StartPos.Line);
  AssertEquals(aMsg+': start character',aStartChar,FLastRange.StartPos.Character);
  AssertEquals(aMsg+': end line',aEndLine,FLastRange.EndPos.Line);
  AssertEquals(aMsg+': end character',aEndChar,FLastRange.EndPos.Character);
end;


procedure TLSPShadowTest.AssertSynced(const aMsg: String);

begin
  AssertTrue(aMsg+': shadow is valid',FShadow.Valid);
  AssertEquals(aMsg+': server text equals shadow text',StringReplace(FShadow.Lines.Text,LineEnding,#10,[rfReplaceAll]),FServerText);
end;


procedure TLSPShadowTest.TestInsertText;

begin
  Edit(2,8,4,0,'big ');
  AssertRange('insert',1,7,1,7);
  AssertEquals('inserted text','big ',FLastText);
  AssertEquals('line after insert','second big line',FShadow.Lines[1]);
  AssertSynced('insert');
end;


procedure TLSPShadowTest.TestDeleteText;

begin
  Edit(2,1,-7,0,'');
  AssertRange('delete',1,0,1,7);
  AssertEquals('deleted text is empty','',FLastText);
  AssertEquals('line after delete','line',FShadow.Lines[1]);
  AssertSynced('delete');
end;


procedure TLSPShadowTest.TestDeletePastEndOfLine;

begin
  Edit(1,3,-10,0,'');
  AssertRange('delete clamped to line end',0,2,0,5);
  AssertEquals('line after delete','fi',FShadow.Lines[0]);
  AssertSynced('delete past end');
end;


procedure TLSPShadowTest.TestDeleteAfterEndOfLine;

begin
  Edit(1,9,-2,0,'');
  AssertTrue('delete after line end changes nothing',FLastResult=srNoChange);
  AssertSynced('delete after end');
end;


procedure TLSPShadowTest.TestSplitLine;

begin
  Edit(2,7,0,1,'');
  AssertRange('split',1,6,1,6);
  AssertEquals('split inserts a line break',#10,FLastText);
  AssertEquals('first part','second',FShadow.Lines[1]);
  AssertEquals('second part',' line',FShadow.Lines[2]);
  AssertSynced('split');
end;


procedure TLSPShadowTest.TestSplitAtLineStart;

begin
  Edit(3,1,0,1,'');
  AssertRange('split at start',2,0,2,0);
  AssertEquals('empty line inserted','',FShadow.Lines[2]);
  AssertEquals('line moved down','third',FShadow.Lines[3]);
  AssertSynced('split at start');
end;


procedure TLSPShadowTest.TestInsertLines;

begin
  Edit(2,1,0,3,'');
  AssertRange('insert lines',1,0,1,0);
  AssertEquals('three line breaks',#10#10#10,FLastText);
  AssertEquals('line count',6,FShadow.Lines.Count);
  Edit(2,1,5,0,'hello');
  AssertSynced('insert lines and text');
end;


procedure TLSPShadowTest.TestInsertLinesAtEnd;

begin
  Edit(4,1,0,2,'');
  AssertRange('insert lines at end',3,0,3,0);
  AssertEquals('line count',5,FShadow.Lines.Count);
  AssertSynced('insert lines at end');
end;


procedure TLSPShadowTest.TestJoinLines;

begin
  Edit(1,6,0,-1,'');
  AssertRange('join',0,5,1,0);
  AssertEquals('joined line','firstsecond line',FShadow.Lines[0]);
  AssertEquals('line count',2,FShadow.Lines.Count);
  AssertSynced('join');
end;


procedure TLSPShadowTest.TestDeleteLines;

begin
  Edit(1,1,-5,0,'');
  Edit(2,1,-11,0,'');
  Edit(1,1,0,-2,'');
  AssertRange('delete lines',0,0,2,0);
  AssertEquals('remaining line','third',FShadow.Lines[0]);
  AssertSynced('delete lines');
end;


procedure TLSPShadowTest.TestDeleteLastLines;

begin
  Edit(2,1,-11,0,'');
  Edit(3,1,-5,0,'');
  Edit(2,1,0,-2,'');
  AssertRange('delete last lines',1,0,3,0);
  AssertEquals('line count',1,FShadow.Lines.Count);
  AssertSynced('delete last lines');
end;


procedure TLSPShadowTest.TestUTF16Columns;

begin
  FShadow.UTF8:=False;
  FServerText:='caf'#$C3#$A9' '#$F0#$9F#$98#$80' x'#10;
  FShadow.SetText(FServerText);
  Edit(1,11,1,0,'y');
  AssertRange('insert after emoji (UTF-16)',0,7,0,7);
  Edit(1,1,-5,0,'');
  AssertRange('delete with accent (UTF-16)',0,0,0,4);
  AssertSynced('UTF-16');
end;


procedure TLSPShadowTest.TestUTF8Columns;

begin
  FServerText:='caf'#$C3#$A9' x'#10;
  FShadow.SetText(FServerText);
  Edit(1,7,1,0,'y');
  AssertRange('insert after accent (UTF-8)',0,6,0,6);
  AssertSynced('UTF-8');
end;


procedure TLSPShadowTest.TestInvalidUntilSetText;

var
  lShadow : TLSPTextShadow;
  lRange : TLSPRange;
  lText : String;

begin
  lShadow:=TLSPTextShadow.Create;
  try
    AssertFalse('new shadow is not valid',lShadow.Valid);
    AssertTrue('edit on new shadow fails',lShadow.ApplyEdit(1,1,1,0,'a',lRange,lText)=srFailed);
  finally
    lShadow.Free;
  end;
end;


procedure TLSPShadowTest.TestFailureInvalidates;

begin
  Edit(9,1,1,0,'x');
  AssertTrue('edit after last line fails',FLastResult=srFailed);
  AssertFalse('shadow is invalid after failure',FShadow.Valid);
  Edit(1,1,1,0,'x');
  AssertTrue('edits fail until SetText',FLastResult=srFailed);
end;


procedure TLSPShadowTest.TestSameAs;

var
  lLines : TStringList;

begin
  lLines:=TStringList.Create;
  try
    lLines.Text:=FServerText;
    AssertTrue('same lines',FShadow.SameAs(lLines));
    lLines[1]:='second line  ';
    AssertFalse('trailing spaces differ',FShadow.SameAs(lLines));
    AssertTrue('trailing spaces ignored',FShadow.SameAs(lLines,True));
    lLines[1]:=' second line';
    AssertFalse('leading space is compared',FShadow.SameAs(lLines,True));
    lLines[1]:='other';
    AssertFalse('different line',FShadow.SameAs(lLines));
    lLines.Delete(1);
    AssertFalse('different count',FShadow.SameAs(lLines));
  finally
    lLines.Free;
  end;
end;


initialization
  RegisterTest(TLSPShadowTest);
end.
