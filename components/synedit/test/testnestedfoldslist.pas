unit TestNestedFoldsList;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, TestBase, testregistry, SynEdit, SynHighlighterPas,
  SynEditHighlighterFoldBase, LazLoggerBase, LazEditFoldHighlighter, TestHighlightPas;

type

  { TTestNestedFoldsList }

  TTestNestedFoldsList = class(TTestBaseHighlighterPas)
  private
    FNestList: TLazEditNestedFoldsList;
  protected
    procedure TearDown; override;
    procedure ReCreateEdit; reintroduce;
    procedure ReCreateList;
    function TestText1: TStringArray;
    function TestText2: TStringArray;
  published
    procedure Test1;
    procedure TestIncomplete;
  end;


implementation

{ TTestNestedFoldsList }

procedure TTestNestedFoldsList.TearDown;
begin
  FreeAndNil(FNestList);
  inherited TearDown;
end;

procedure TTestNestedFoldsList.ReCreateEdit;
begin
  FreeAndNil(FNestList);
  inherited ReCreateEdit;
  ReCreateList;
end;

procedure TTestNestedFoldsList.ReCreateList;
begin
  FreeAndNil(FNestList);
  FNestList := TLazEditNestedFoldsList.Create(SynEdit.TextBuffer, PasHighLighter);
  FNestList.ResetFilter;
  FNestList.FoldGroup := 0;
  FNestList.FoldFlags := [sfbIncludeDisabled];
  FNestList.IncludeOpeningOnLine := True;
end;

function TTestNestedFoldsList.TestText1: TStringArray;
begin
  SetLength(Result, 36);
  Result[0]  := 'program Foo;';
  Result[1]  := 'begin';            // 33
  Result[2]  := '  while FTheDebugger.DebugProcessRunning and not(FTheDebugger.State in [dsError, dsDestroying]) do';
  Result[3]  := '  begin';          // 32
  Result[4]  := '';
  Result[5]  := '    {$IFDEF DBG_ASYNC_WAIT}';
  Result[6]  := '    if GotPrompt > 0 then begin';  // 23
  Result[7]  := '    {$ENDIF}';
  Result[8]  := '';
  Result[9]  := '      if (S = ''(gdb) '') or';
  Result[10] := '         ( (S = '') and FDidKillNow )';
  Result[11] := '      then';
  Result[12] := '        {$IFDEF DBG_ASYNC_WAIT}';  // 19
  Result[13] := '        begin';                    // 18
  Result[14] := '          if (not FGotStopped) and (not FDidKillNow) and (GotPrompt = 0) then';
  Result[15] := '            GotPrompt := 1';
  Result[16] := '          else';
  Result[17] := '            break;';
  Result[18] := '        end;';
  Result[19] := '        {$ELSE}';      // 21
  Result[20] := '        Break;';
  Result[21] := '        {$ENDIF}';
  Result[22] := '';
  Result[23] := '    end;';
  Result[24] := '';
  Result[25] := '    begin begin begin';  // 30, 29, 27
  Result[26] := '';
  Result[27] := '    end';
  Result[28] := '';
  Result[29] := '    end';
  Result[30] := '    end;';
  Result[31] := '';
  Result[32] := '  end;';
  Result[33] := 'end.';
  Result[34] := '';
  Result[35] := '';
end;

function TTestNestedFoldsList.TestText2: TStringArray;
begin
  SetLength(Result, 13);
  Result[ 0]  := 'program Foo;';
  Result[ 1]  := 'procedure a;';
  Result[ 2]  := 'begin';
  Result[ 3]  := '  sleep;';
  Result[ 4]  := '  repeat';
  Result[ 5]  := '';
  Result[ 6]  := '  until {';
  Result[ 7]  := 'end;';
  Result[ 8]  := '';
  Result[ 9]  := 'finalization.';
  Result[10]  := '';
  Result[11]  := 'end.';
  Result[12]  := '';

end;

procedure TTestNestedFoldsList.Test1;
var
  start, start2, nth, grp, i, j, IncLine: Integer;
  FirstCheckLine: integer;

  procedure CheckForLine(ALine: integer);
  var
    IncLineExtra: integer;

    procedure CheckCount(AExpCnt: integer);
    begin
      AssertEquals('Line %d (%d, %d, %d, %d, %d)', [ALine, start, start2, nth, grp, IncLine], AExpCnt+IncLineExtra, FNestList.Count);
      if IncLine = 1 then
        AssertEquals('Line(inc o) %d (%d, %d, %d, %d, %d)', [ALine, start, start2, nth, grp, IncLine], IncLineExtra, FNestList.OpeningOnLineCount)
      else
        AssertEquals('Line(inc o) %d (%d, %d, %d, %d, %d)', [ALine, start, start2, nth, grp, IncLine], 0, FNestList.OpeningOnLineCount);
    end;
    procedure CheckCount(AExpCnt: integer; AExpAt: array of integer);
    var i: integer;
    begin
      CheckCount(AExpCnt);
      for i := High(AExpAt) downto 0 do
        if i >= FirstCheckLine then
        AssertEquals('Line(at %d) %d (%d, %d, %d, %d, %d)', [i, ALine, start, start2, nth, grp, IncLine], AExpAt[i], FNestList.NodeLine[i]);
      for i := FNestList.Count - 1 downto High(AExpAt)+1 do
        if i >= FirstCheckLine then
        AssertEquals('Line(OpenOn at %d) %d (%d, %d, %d, %d, %d)', [i, ALine, start, start2, nth, grp, IncLine], ALine, FNestList.NodeLine[i]);
    end;
    procedure CheckCount(AExpCnt: integer; AExpAt: array of integer; AExpEnd, AExpEndOnLine: array of integer);
    var i: integer;
    begin
      CheckCount(AExpCnt, AExpAt);
      if IncLine = 1 then
      for i := High(AExpEndOnLine) downto 0 do
        if i >= FirstCheckLine then
        AssertEquals('Line(end OpenOn %d) %d (%d, %d, %d, %d, %d)', [i, ALine, start, start2, nth, grp, IncLine],
                     AExpEndOnLine[i], FNestList.NodeEndLine[i+length(AExpEnd)]);
      for i := High(AExpEnd) downto 0 do
        if i >= FirstCheckLine then
        AssertEquals('Line(end %d) %d (%d, %d, %d, %d, %d)', [i, ALine, start, start2, nth, grp, IncLine],
                     AExpEnd[i], FNestList.NodeEndLine[i]);
    end;
  begin
    IncLineExtra := 0;
    if IncLine = 1 then begin
      case ALine of
        0,1:    IncLineExtra := 1;
        3:      IncLineExtra := 1;
        5:      if grp=0 then IncLineExtra := 1;
        6:      IncLineExtra := 1;
        12:     if grp=0 then IncLineExtra := 1;
        13:     IncLineExtra := 1;
        19:     if grp=0 then IncLineExtra := 1;
        25:     IncLineExtra := 3;
      end;
    end;

    case grp of
    0:  case ALine of
          0: CheckCount(0, [],              [],[33]                 );                //
          1: CheckCount(1, [0],             [33],[33]               );   // program
          2: CheckCount(2, [0,1],           [33,33],[]              );   // program begin
          3: CheckCount(2, [0,1],           [33,33],[32]            );   // program begin
          4: CheckCount(3, [0,1,3],         [33,33,32],[]           );   // program begin begin
          5: CheckCount(3, [0,1,3],         [33,33,32],[7]          );   // program begin begin
          6: CheckCount(4, [0,1,3,5],       [33,33,32,7],[23]       );   // program begin begin IFDEF
          7: CheckCount(5, [0,1,3,5,6],     [33,33,32,7,23],[]      );   // program begin begin IFDEF begin
          8,9,10,11:
             CheckCount(4, [0,1,3,6],       [33,33,32,23],[]        );   // program begin begin       begin
          12:CheckCount(4, [0,1,3,6],       [33,33,32,23],[19]      );   // program begin begin       begin
          13:CheckCount(5, [0,1,3,6,12],    [33,33,32,23,19],[18]   );   // program begin begin       begin IFDEF
          14,15,16,17,18:
             CheckCount(6, [0,1,3,6,12,13], [33,33,32,23,19,18],[]  );   // program begin begin       begin IFDEF begin
          19:CheckCount(5, [0,1,3,6,12],    [33,33,32,23,19],[21]   );   // program begin begin       begin IFDEF
          20,21:
             CheckCount(5, [0,1,3,6,19],    [33,33,32,23,21],[]     );   // program begin begin       begin ELSE
          22,23:
             CheckCount(4, [0,1,3,6],       [33,33,32,23],[]        );   // program begin begin       begin
          24:CheckCount(3, [0,1,3],         [33,33,32],[]           );   // program begin begin       begin
          25:CheckCount(3, [0,1,3],         [33,33,32],[30,29,27]   );   // program begin begin       begin
          26,27:
             CheckCount(6, [0,1,3,25,25,25],[33,33,32,30,29,27],[]  );   // program begin begin       begin   begin begin begin
          28,29:
             CheckCount(5, [0,1,3,25,25],   [33,33,32,30,29],[]     );   // program begin begin       begin   begin begin begin
          30:CheckCount(4, [0,1,3,25],      [33,33,32,30],[]        );   // program begin begin       begin   begin begin begin
          31,32:
             CheckCount(3, [0,1,3],         [33,33,32],[]           );   // program begin begin       begin   begin begin begin
          33:CheckCount(2, [0,1],           [33,33],[]              );   // program begin begin       begin   begin begin begin
          34:CheckCount(0, [],              [],[]                   );   // program begin begin       begin   begin begin begin

        end;

    1:  case ALine of
          0: CheckCount(0, [],              [],[33]                 );                //
          1: CheckCount(1, [0],             [33],[33]               );   // program
          2: CheckCount(2, [0,1],           [33,33],[]              );   // program begin
          3: CheckCount(2, [0,1],           [33,33],[32]            );   // program begin
          4: CheckCount(3, [0,1,3],         [33,33,32],[]           );   // program begin begin
          5: CheckCount(3, [0,1,3],         [33,33,32],[]           );   // program begin begin
          6: CheckCount(3, [0,1,3],         [33,33,32],[23]         );   // program begin begin -
          7: CheckCount(4, [0,1,3,6],       [33,33,32,23],[]        );   // program begin begin - begin
          8,9,10,11,12:
             CheckCount(4, [0,1,3,6],       [33,33,32,23],[]        );   // program begin begin       begin
          13:CheckCount(4, [0,1,3,6],       [33,33,32,23],[18]      );   // program begin begin       begin -
          14,15,16,17,18:
             CheckCount(5, [0,1,3,6,13],    [33,33,32,23,18],[]     );   // program begin begin       begin - begin
          19,20,21,22,23:
             CheckCount(4, [0,1,3,6],       [33,33,32,23],[]        );   // program begin begin       begin
          24,25:
             CheckCount(3, [0,1,3],         [33,33,32],[]           );   // program begin begin       begin
          26,27:
             CheckCount(6, [0,1,3,25,25,25],[33,33,32,30,29,27],[]  );   // program begin begin       begin   begin begin begin
          28,29:
             CheckCount(5, [0,1,3,25,25],   [33,33,32,30,29],[]     );   // program begin begin       begin   begin begin begin
          30:CheckCount(4, [0,1,3,25],      [33,33,32,30],[]        );   // program begin begin       begin   begin begin begin
          31,32:
             CheckCount(3, [0,1,3],         [33,33,32],[]           );   // program begin begin       begin   begin begin begin
          33:CheckCount(2, [0,1],           [33,33],[]              );   // program begin begin       begin   begin begin begin
          34:CheckCount(0, [],              [],[]                   );   // program begin begin       begin   begin begin begin

        end;
    end;

  end;

begin
  // this test currently only checks that no ASSERT is triggered

//  PushBaseName('');
  for start := 0 to 24 do
  for start2 := 0 to 3  do
  for nth := 1 to 5 do         // 5 and 6 for CheckLines
  for grp := 0 to 1 do
  for IncLine := 0 to 1 do
  begin
    if (nth = 5)  and (start2 > 0) then Continue;  // start2 isn't used
    if (nth = 6)  and (start2 = 0) then Continue;  // if start2 is 0 then this is the same as nth=5
    FirstCheckLine := 0;
    if nth <= 4 then FirstCheckLine := start2*2;

    ReCreateEdit;
    //PopPushBaseName('Text 1 -- [cfbtBeginEnd..cfbtNone], [], 0');
    SetLines(TestText1);
    EnableFolds([cfbtBeginEnd..cfbtNone], []);
    FNestList.Clear;
    FNestList.IncludeOpeningOnLine := IncLine = 1;
    FNestList.FoldGroup := grp;
    FNestList.FoldFlags := [];

    for i := start to 34 do begin
      FNestList.Line := i;
      if (nth <= 4) and (i mod nth = 0) then begin
        for j := FirstCheckLine to FNestList.Count - 1 do begin
          FNestList.HLNode[j];
          FNestList.NodeEndLine[j];
        end;
        CheckForLine(i); // check every line (above FirstCheckLine)
      end
      else
      if (nth = 5) or ( (nth = 6) and (i mod 3 = 0) ) then
        CheckForLine(i); // check every line (above FirstCheckLine)
    end;

    FNestList.Clear;
    FNestList.IncludeOpeningOnLine := IncLine = 1;
    FNestList.FoldGroup := grp;
    for i := 34 - start downto 0 do begin
      FNestList.Line := i;
      if (nth <= 4) and (i mod nth = 0) then begin
        for j := FirstCheckLine to FNestList.Count - 1 do begin
          FNestList.HLNode[j];
          FNestList.NodeEndLine[j];
        end;
        CheckForLine(i); // check every line (above FirstCheckLine)
      end
      else
      if (nth = 5) or ( (nth = 6) and (i mod 3 = 0) ) then
        CheckForLine(i); // check every line (above FirstCheckLine)
    end;

    if nth >= 5 then Continue; // no checklines (yet)

    ReCreateEdit;
    //PopPushBaseName('Text 1 -- [cfbtBeginEnd..cfbtNone], [], 0');
    SetLines(TestText1);
    EnableFolds([cfbtBeginEnd..cfbtNone], []);
    FNestList.Clear;
    FNestList.IncludeOpeningOnLine := IncLine = 1;
    FNestList.FoldGroup := grp;
    FNestList.FoldFlags := [sfbIncludeDisabled];

    for i := start to 34 do begin
      FNestList.Line := i;
      if i mod nth = 0 then
        for j := FirstCheckLine to FNestList.Count - 1 do begin
          FNestList.HLNode[j];
          FNestList.NodeEndLine[j];
        end;
    end;


  end;

end;

procedure TTestNestedFoldsList.TestIncomplete;
var
  FirstCheckLine, IncLine, IncLineExtra: Integer;
  i,j: Integer;

  procedure CheckForLine(ALine: integer);
  var
    IncLineExtra: integer;

    procedure CheckCount(AExpCnt: integer);
    begin
      AssertEquals('Line %d (%d)', [ALine, IncLine], AExpCnt+IncLineExtra, FNestList.Count);
      if IncLine = 1 then
        AssertEquals('Line(inc o) %d (%d)', [ALine, IncLine], IncLineExtra, FNestList.OpeningOnLineCount)
      else
        AssertEquals('Line(inc o) %d (%d)', [ALine, IncLine], 0, FNestList.OpeningOnLineCount);
    end;
    procedure CheckCount(AExpCnt: integer; AExpAt: array of integer);
    var i: integer;
    begin
      CheckCount(AExpCnt);
      for i := High(AExpAt) downto 0 do
        if i >= FirstCheckLine then
        AssertEquals('Line(at %d) %d (%d)', [i, ALine, IncLine], AExpAt[i], FNestList.NodeLine[i]);
      for i := FNestList.Count - 1 downto High(AExpAt)+1 do
        if i >= FirstCheckLine then
        AssertEquals('Line(OpenOn at %d) %d (%d)', [i, ALine, IncLine], ALine, FNestList.NodeLine[i]);
    end;
    procedure CheckCount(AExpCnt: integer; AExpAt: array of integer; AExpEnd, AExpEndOnLine: array of integer);
    var i: integer;
    begin
      CheckCount(AExpCnt, AExpAt);
      if IncLine = 1 then
      for i := High(AExpEndOnLine) downto 0 do
        if i >= FirstCheckLine then
        AssertEquals('Line(end OpenOn %d) %d (%d)', [i, ALine, IncLine],
                     AExpEndOnLine[i], FNestList.NodeEndLine[i+length(AExpEnd)]);
      for i := High(AExpEnd) downto 0 do
        if i >= FirstCheckLine then
        AssertEquals('Line(end %d) %d (%d)', [i, ALine, IncLine],
                     AExpEnd[i], FNestList.NodeEndLine[i]);
    end;
  begin
    IncLineExtra := 0;
    if (IncLine = 1) and (ALine in [0,1,2,4]) then
      IncLineExtra := 1;

    case ALine of
      0: CheckCount(0, [],              [],[11]                 );                //
      1: CheckCount(1, [0],             [11],[11]               );                //
      2: CheckCount(2, [0,1],           [11,11],[11]            );                //
      3: CheckCount(3, [0,1,2],         [11,11,11],[]           );                //
      4: CheckCount(3, [0,1,2],         [11,11,11],[6]          );                //
      5: CheckCount(4, [0,1,2,4],       [11,11,11,6],[]         );                //
      6: CheckCount(4, [0,1,2,4],       [11,11,11,6],[]         );                //
      7..11:
         CheckCount(3, [0,1,2],         [11,11,11],[]           );                //

    end;


  end;

begin
  FirstCheckLine := 0;
  for IncLine := 0 to 1 do
  begin
    ReCreateEdit;
    SetLines(TestText2);
    EnableFolds([cfbtBeginEnd..cfbtNone]-[cfbtBorCommand], []);
    FNestList.Clear;
    FNestList.IncludeOpeningOnLine := IncLine = 1;
    FNestList.FoldGroup := 0;
    FNestList.FoldFlags := [];

    for i := 0 to 11 do begin
      FNestList.Line := i;
      for j := 0 to FNestList.Count - 1 do begin
        FNestList.HLNode[j];
        FNestList.NodeEndLine[j];
        CheckForLine(i);
      end;
    end;

    // backwards (inner loop)
    ReCreateEdit;
    SetLines(TestText2);
    EnableFolds([cfbtBeginEnd..cfbtNone]-[cfbtBorCommand], []);
    FNestList.Clear;
    FNestList.IncludeOpeningOnLine := IncLine = 1;
    FNestList.FoldGroup := 0;
    FNestList.FoldFlags := [];

    for i := 0 to 11 do begin
      FNestList.Line := i;
      for j := FNestList.Count - 1 downto 0 do begin
        FNestList.HLNode[j];
        FNestList.NodeEndLine[j];
        CheckForLine(i);
      end;
    end;
  end;
end;


initialization

  RegisterTest(TTestNestedFoldsList);

end.

