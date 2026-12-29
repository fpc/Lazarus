unit TestWorkerQueue;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FpDbgUtil, fpcunit, testregistry;

type

  { TTestWorkerQueue
    Note: If a worker thread is terminated before Execute starts and fails to
    unregister itself from FQueue, TerminateAllThreads(True) / Destroy waits
    indefinitely (so a regression manifests as a hang rather than an assertion
    failure). }

  TTestWorkerQueue = class(TTestCase)
  published
    procedure TestImmediateTerminateAllThreads;
    procedure TestImmediateDestroy;
    procedure TestExecuteItemsAndTerminate;
  end;

implementation

type

  { TTestCounterWorkItem }

  TTestCounterWorkItem = class(TFpThreadWorkerItem)
  private
    FCounterPtr: PLongInt;
  protected
    procedure DoExecute; override;
  public
    constructor Create(ACounterPtr: PLongInt);
  end;

constructor TTestCounterWorkItem.Create(ACounterPtr: PLongInt);
begin
  inherited Create;
  FCounterPtr := ACounterPtr;
end;

procedure TTestCounterWorkItem.DoExecute;
begin
  InterLockedIncrement(FCounterPtr^);
end;

{ TTestWorkerQueue }

procedure TTestWorkerQueue.TestImmediateTerminateAllThreads;
var
  i: Integer;
  Q: TFpThreadWorkerQueue;
begin
  for i := 1 to 25 do begin
    Q := TFpThreadWorkerQueue.Create;
    try
      Q.ThreadCount := 8;
      Q.TerminateAllThreads(True);
      AssertEquals('ThreadCount after TerminateAllThreads', 0, Q.ThreadCount);
    finally
      Q.Free;
    end;
  end;
end;

procedure TTestWorkerQueue.TestImmediateDestroy;
var
  i: Integer;
  Q: TFpThreadWorkerQueue;
begin
  for i := 1 to 25 do begin
    Q := TFpThreadWorkerQueue.Create;
    Q.ThreadCount := 8;
    Q.Free;
  end;
end;

procedure TTestWorkerQueue.TestExecuteItemsAndTerminate;
const
  ItemCount = 16;
var
  Q: TFpThreadWorkerQueue;
  Items: array[0..ItemCount - 1] of TTestCounterWorkItem;
  Counter: LongInt;
  i: Integer;
begin
  Counter := 0;
  Q := TFpThreadWorkerQueue.Create;
  try
    Q.ThreadCount := 4;
    for i := 0 to ItemCount - 1 do begin
      Items[i] := TTestCounterWorkItem.Create(@Counter);
      Items[i].AddRef;
      Q.PushItem(Items[i]);
    end;
    for i := 0 to ItemCount - 1 do begin
      Q.WaitForItem(Items[i], True);
      Items[i].DecRef;
    end;
    AssertEquals('Executed item count', ItemCount, Counter);
    Q.TerminateAllThreads(True);
    AssertEquals('ThreadCount after work + TerminateAllThreads', 0, Q.ThreadCount);
  finally
    Q.Free;
  end;
end;

initialization
  RegisterTest(TTestWorkerQueue);

end.
