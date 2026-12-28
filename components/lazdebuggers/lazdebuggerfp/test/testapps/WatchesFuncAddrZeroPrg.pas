program WatchesFuncAddrZeroPrg;
{$mode objfpc}{$H+}

// DroppedFn and the methods of TObjD are never called, so a linker that
// removes unused code leaves them out. Their debug info stays, with the entry
// point at address 0.
// KeptFn and the methods of TObjK are the same, but called.

type
  TObjD = class
  public
    FVal: Integer;
    function GetValPub(A: Integer): Integer;
  end;

  TObjK = class
  public
    FVal: Integer;
    function GetValPub(A: Integer): Integer;
  end;

function TObjD.GetValPub(A: Integer): Integer;
begin
  Result := FVal + A;
end;

function TObjK.GetValPub(A: Integer): Integer;
begin
  Result := FVal + A;
end;

function KeptFn(A: Integer): Integer;
begin
  Result := A + 1;
end;

function DroppedFn(A: Integer): Integer;
begin
  Result := A * 5;
end;

var
  Dummy: Integer;
  KeptObj: TObjK;
  DropObj: TObjD;

begin
  KeptObj := TObjK.Create;
  KeptObj.FVal := 10;
  DropObj := TObjD.Create;
  DropObj.FVal := 20;
  Dummy := KeptFn(1) + KeptObj.GetValPub(1);
  Dummy := Dummy + DropObj.FVal; // TEST_BREAKPOINT=Prg
  WriteLn(Dummy);
  DropObj.Free;
  KeptObj.Free;
end.
