program BreakPointThread2Prg;
{$asmMode intel}
{$INLINE OFF}
uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  {$IFDEF Linux} BaseUnix, {$ENDIF}
  sysutils, Classes;

type

  { TTestThread }

  TTestThread = class(TThread)
    procedure Execute; override;
  end;

  { TTestThread2 }

  TTestThread2 = class(TThread)
    procedure Execute; override;
  end;


var
  T1, x, BreakDummy: Integer;

label
testasmlbl1;

{ TTestThread }

procedure TTestThread.Execute;
var
  i: Integer;
  t: array [0..5] of TTestThread2;
begin
  for i := 0 to high(t) do
    t[i] := TTestThread2.Create(False);
  InterLockedIncrement(T1);
  while not Terminated do
    for i := 0 to high(t) do begin
      t[i].WaitFor;
      t[i].Free;
      t[i] := TTestThread2.Create(False);
    end;
end;

{ TTestThread2 }

procedure TTestThread2.Execute;
begin
  //
end;

procedure CallMe(a: integer);
begin
  BreakDummy := a;
end;

function f1: integer; begin result := BreakDummy +1; end;
function f2: integer; begin result := BreakDummy -1; end;
function f3(a,b: integer): integer; begin result := a xor b; end;

// Signal handler must use the cdecl calling convention
{$IFnDEF Linux}
type cint = integer;
{$ENDIF}
procedure HandleSignal(sig: cint); cdecl;
begin
  inc(BreakDummy); // TEST_BREAKPOINT=BrkNever
end;

procedure SetupSignals;
{$IFDEF Linux}
var
  NewAction, OldAction: SigActionRec;
{$ENDIF}
begin
{$IFDEF Linux}
  FillChar(NewAction, SizeOf(NewAction), 0);
  NewAction.sa_Handler := SigActionHandler(@HandleSignal);
  FpSigEmptySet(NewAction.sa_Mask);
  NewAction.sa_Flags := 0;
  NewAction.sa_Restorer := nil;

  if fpSigAction(SIGCONT, @NewAction, @OldAction) <> 0 then
    Writeln(StdErr, 'Failed to register SIGINT handler: ', fpgeterrno);
{$ENDIF}
end;


label
  testasmbl1, testasmlbl2, testasmlbl3;


begin
  SetupSignals;
  TTestThread.Create(False);
  TTestThread.Create(False);
  TTestThread.Create(False);
  TTestThread.Create(False);
  TTestThread.Create(False);
  while InterLockedExchangeAdd(T1, 0) < 4 do
    sleep(10);

  BreakDummy := 1;

  asm
    nop  // TEST_BREAKPOINT=BrkMainBegin
    xor eax, eax
    xor ebx, ebx
    add eax, 20 // TEST_BREAKPOINT=BrkLoopBefore
testasmlbl1:
    sub eax, 20 // TEST_BREAKPOINT=BrkLoopStart
    add eax, 1 // TEST_BREAKPOINT=BrkMain0
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain1
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain2
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain3
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain4
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain5
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain6
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain7
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain8
    add eax, 1
    add eax, 1 // TEST_BREAKPOINT=BrkMain9
    add eax, 1 // TEST_BREAKPOINT=BrkMain10
    nop        // TEST_BREAKPOINT=BrkMain11
    nop        // TEST_BREAKPOINT=BrkMain12
    add eax, 1 // TEST_BREAKPOINT=BrkMain13
    add eax, 1
    xor ecx, ecx
    add ecx, 1
    add ecx, 1
    call testasmlbl2
    add ebx, 1
  end; Inc(BreakDummy); if BreakDummy > 5 then inc(BreakDummy);
  inc(BreakDummy); CallMe(f3(f1,f2)+f3(f2,f1)+f1+f2);  asm  // keep all on one line
    jmp testasmlbl1  // TEST_BREAKPOINT=BrkLoopEnd

    align 16
testasmlbl2:
    nop
    test ecx, ecx
    jz  testasmlbl3

    sub ecx, 1
    call testasmlbl2

testasmlbl3:
    ret       // TEST_BREAKPOINT=BrkSub1

    nop
    nop  // TEST_BREAKPOINT=BrkMainEnd
  end;

  HandleSignal(1); // never reached / just ensure code is included
end.

