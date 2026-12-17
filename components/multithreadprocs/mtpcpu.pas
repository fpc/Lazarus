{
 **********************************************************************
  This file is part of the Free Pascal run time library.

  See the file COPYING.FPC, included in this distribution,
  for details about the license.
 **********************************************************************

  System depending code for light weight threads.

  Copyright (C) 2008 Mattias Gaertner mattias@freepascal.org

}
unit MTPCPU;

{$mode objfpc}{$H+}
{$inline on}

interface

// The same as GetSystemThreadCount in LazUtils' UTF8Process, kept here for
// code that uses MTPCPU
function GetSystemThreadCount: integer;

procedure CallLocalProc(AProc, Frame: Pointer; Param1: PtrInt;
  Param2, Param3: Pointer); inline;

implementation

uses
  UTF8Process;

function GetSystemThreadCount: integer;
// returns a good default for the number of threads on this system
begin
  Result := UTF8Process.GetSystemThreadCount;
end;

procedure CallLocalProc(AProc, Frame: Pointer; Param1: PtrInt;
  Param2, Param3: Pointer); inline;
type
  PointerLocal = procedure(_EBP: Pointer; Param1: PtrInt;
                           Param2, Param3: Pointer);
begin
  PointerLocal(AProc)(Frame, Param1, Param2, Param3);
end;

end.

