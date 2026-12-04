{
  Runs random editor commands on a TSynEdit and checks the incremental LSP changes against the editor text.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
program lspsynctest;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Classes, SysUtils, Forms, Controls, LCLType, LazUTF8, SynEdit, SynEditKeyCmds, SynEditTypes,
  lsp.types, lsp.document, lsp.ide.sync;

Type

  { TSyncChecker }

  TSyncChecker = class
  private
    FEdit : TSynEdit;
    FPlugin : TLSPSyncPlugin;
    FShadow : TLSPTextShadow;
    FServerText : String;
    FChanges, FFailures, FMismatches, FSteps, FInvalid, FUndoSpaces : Integer;
    FLastCommand : String;
    FEvents : TStringList;
    FBefore : String;
    procedure DoLineEdit(Sender : TObject; aLinePos, aBytePos, aCount, aLineBrkCnt : Integer; const aText : String);
    function OffsetOf(const aText : String; const aPos : TLSPPosition) : Integer;
    function ViewedText : String;
    procedure Resync;
    procedure Check;
    procedure RandomCommand;
  public
    constructor Create(aOwner : TComponent; aUTF8 : Boolean);
    destructor Destroy; override;
    procedure Run(aSteps : Integer);
  end;

constructor TSyncChecker.Create(aOwner: TComponent; aUTF8: Boolean);

begin
  FEdit:=TSynEdit.Create(aOwner);
  FEdit.Parent:=aOwner as TWinControl;
  FEdit.Options:=FEdit.Options+[eoTrimTrailingSpaces,eoAutoIndent,eoTabsToSpaces];
  FEdit.Text:='int main(void) {'#10'  int caf'#$C3#$A9' = 1;'#10'  return 0;'#10'}'#10;
  FPlugin:=TLSPSyncPlugin.Create(FEdit);
  FPlugin.OnLineEdit:=@DoLineEdit;
  FShadow:=TLSPTextShadow.Create;
  FShadow.UTF8:=aUTF8;
  FEvents:=TStringList.Create;
  Resync;
end;


destructor TSyncChecker.Destroy;

begin
  FreeAndNil(FShadow);
  FreeAndNil(FEvents);
  inherited Destroy;
end;


function TSyncChecker.ViewedText: String;

begin
  Result:=StringReplace(FPlugin.Lines.Text,LineEnding,#10,[rfReplaceAll]);
end;


procedure TSyncChecker.Resync;

begin
  FServerText:=ViewedText;
  FShadow.SetText(FServerText);
end;


function TSyncChecker.OffsetOf(const aText: String; const aPos: TLSPPosition): Integer;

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


procedure TSyncChecker.DoLineEdit(Sender: TObject; aLinePos, aBytePos, aCount, aLineBrkCnt: Integer; const aText: String);

var
  lRange : TLSPRange;
  lText : String;
  lStart,lEnd : Integer;

begin
  FEvents.Add(Format('    event line=%d byte=%d count=%d breaks=%d text="%s"',[aLinePos,aBytePos,aCount,aLineBrkCnt,StringReplace(aText,#10,'|',[rfReplaceAll])]));
  if not FShadow.Valid then
    exit;
  case FShadow.ApplyEdit(aLinePos,aBytePos,aCount,aLineBrkCnt,aText,lRange,lText) of
    srChanged :
      begin
      Inc(FChanges);
      lStart:=OffsetOf(FServerText,lRange.StartPos);
      lEnd:=OffsetOf(FServerText,lRange.EndPos);
      FServerText:=Copy(FServerText,1,lStart-1)+lText+Copy(FServerText,lEnd,Length(FServerText));
      end;
    srFailed :
      begin
      Inc(FFailures);
      Writeln('  fallback after ',FLastCommand,': edit line=',aLinePos,' byte=',aBytePos,' count=',aCount,' breaks=',aLineBrkCnt);
      end;
  else
    ;
  end;
end;


procedure TSyncChecker.Check;

var
  lViewed : String;

begin
  if not FShadow.Valid then
    begin
    Resync;
    exit;
    end;
  lViewed:=ViewedText;
  if (FindInvalidUTF8Codepoint(PChar(lViewed),Length(lViewed))>=0)
     or (FindInvalidUTF8Codepoint(PChar(FBefore),Length(FBefore))>=0) then
    begin
    Inc(FInvalid);
    Resync;
    exit;
    end;
  if (FServerText=StringReplace(FShadow.Lines.Text,LineEnding,#10,[rfReplaceAll]))
     and not FShadow.SameAs(FPlugin.Lines,False) and FShadow.SameAs(FPlugin.Lines,True)
     and ((FLastCommand='undo') or (FLastCommand='redo')) then
    begin
    Inc(FUndoSpaces);
    Resync;
    end
  else if (FServerText<>StringReplace(FShadow.Lines.Text,LineEnding,#10,[rfReplaceAll])) or not FShadow.SameAs(FPlugin.Lines,False) then
    begin
    Inc(FMismatches);
    Writeln('  MISMATCH after ',FLastCommand);
    if GetEnvironmentVariable('LSPSYNCDEBUG')<>'' then
      begin
      Writeln('    before: ',StringReplace(FBefore,#10,'|',[rfReplaceAll]));
      Write(FEvents.Text);
      Writeln('    editor: ',StringReplace(lViewed,#10,'|',[rfReplaceAll]));
      Writeln('    server: ',StringReplace(FServerText,#10,'|',[rfReplaceAll]));
      end;
    Resync;
    end;
end;


procedure TSyncChecker.RandomCommand;

const
  Chars : array[0..9] of String = ('a','b',' ',' ','x','(',';',#$C3#$A9,#$F0#$9F#$98#$80,'z');
  Moves : array[0..7] of TSynEditorCommand = (ecLeft,ecRight,ecUp,ecDown,ecLineStart,ecLineEnd,ecWordRight,ecEditorTop);
  Edits : array[0..9] of TSynEditorCommand = (ecDeleteChar,ecDeleteLastChar,ecDeleteWord,ecDeleteLastWord,ecDeleteBOL,
                                               ecDeleteEOL,ecDeleteLine,ecInsertLine,ecLineBreak,ecTab);

var
  lChar : TUTF8Char;
  lKind : Integer;
  lCmd : TSynEditorCommand;

begin
  lKind:=Random(100);
  lChar:='';
  if lKind<35 then
    begin
    lChar:=Chars[Random(Length(Chars))];
    FLastCommand:='type "'+lChar+'"';
    FEdit.CommandProcessor(ecChar,lChar,Nil);
    end
  else if lKind<55 then
    begin
    lCmd:=Moves[Random(Length(Moves))];
    FLastCommand:='move '+IntToStr(lCmd);
    FEdit.CommandProcessor(lCmd,lChar,Nil);
    end
  else if lKind<80 then
    begin
    lCmd:=Edits[Random(Length(Edits))];
    FLastCommand:='edit '+IntToStr(lCmd);
    FEdit.CommandProcessor(lCmd,lChar,Nil);
    end
  else if lKind<86 then
    begin
    FLastCommand:='undo';
    FEdit.CommandProcessor(ecUndo,lChar,Nil);
    end
  else if lKind<89 then
    begin
    FLastCommand:='redo';
    FEdit.CommandProcessor(ecRedo,lChar,Nil);
    end
  else if lKind<94 then
    begin
    FLastCommand:='replace selection with lines';
    FEdit.CommandProcessor(ecSelRight,lChar,Nil);
    FEdit.CommandProcessor(ecSelDown,lChar,Nil);
    FEdit.SelText:='one'#10'  two '#10'three';
    end
  else if lKind<97 then
    begin
    FLastCommand:='block indent';
    FEdit.CommandProcessor(ecSelDown,lChar,Nil);
    FEdit.CommandProcessor(ecBlockIndent,lChar,Nil);
    end
  else
    begin
    FLastCommand:='text replace';
    FEdit.TextBetweenPoints[Point(1,1),Point(3,2)]:='/* new */'#10'x';
    end;
end;


procedure TSyncChecker.Run(aSteps: Integer);

var
  I : Integer;

begin
  aSteps:=StrToIntDef(GetEnvironmentVariable('LSPSYNCSTEPS'),aSteps);
  For I:=1 to aSteps do
    begin
    Inc(FSteps);
    FEvents.Clear;
    FBefore:=ViewedText;
    RandomCommand;
    Check;
    end;
  Writeln(Format('UTF8=%s steps=%d changes=%d fallbacks=%d mismatches=%d undo-trailing-spaces=%d invalid-utf8=%d lines=%d',
                 [BoolToStr(FShadow.UTF8,True),FSteps,FChanges,FFailures,FMismatches,FUndoSpaces,FInvalid,FEdit.Lines.Count]));
end;


var
  lForm : TForm;
  lChecker : TSyncChecker;
  lMismatches : Integer;

begin
  RandSeed:=StrToIntDef(ParamStr(1),12345);
  Application.Initialize;
  lForm:=TForm.CreateNew(Nil);
  try
    lMismatches:=0;
    lChecker:=TSyncChecker.Create(lForm,True);
    try
      lChecker.Run(20000);
      Inc(lMismatches,lChecker.FMismatches);
    finally
      lChecker.Free;
    end;
    lChecker:=TSyncChecker.Create(lForm,False);
    try
      lChecker.Run(20000);
      Inc(lMismatches,lChecker.FMismatches);
    finally
      lChecker.Free;
    end;
  finally
    lForm.Free;
  end;
  if lMismatches>0 then
    Halt(1);
end.
