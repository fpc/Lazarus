unit TestShellCtrls;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Forms, ShellCtrls;

type
  TTestShellCtrls = class(TTestCase)
  private
    FCalled: Boolean;
    procedure OnQueuedCall(Data: PtrInt);
  published
    procedure TestEnumerationDefersQueuedCalls;
  end;

implementation

procedure TTestShellCtrls.OnQueuedCall(Data: PtrInt);
begin
  FCalled := True;
end;

procedure TTestShellCtrls.TestEnumerationDefersQueuedCalls;
const
  FolderCount = 201;
var
  Dir: String;
  Files: TStringList;
  I: Integer;
  Id: TGUID;
begin
  CreateGUID(Id);
  Dir := IncludeTrailingPathDelimiter(GetTempDir(False)) + GUIDToString(Id);
  AssertTrue(CreateDir(Dir));
  Files := TStringList.Create;
  try
    for I := 1 to FolderCount do
      AssertTrue(CreateDir(Dir + PathDelim + IntToStr(I)));
    FCalled := False;
    Application.QueueAsyncCall(@OnQueuedCall, 0);
    TCustomShellTreeView.GetFilesInDir(Dir, '*', [otFolders], Files);
    AssertEquals(FolderCount, Files.Count);
    AssertFalse('A queued call ran inside directory enumeration', FCalled);
    Application.ProcessMessages;
    AssertTrue('The call must still be pending after enumeration', FCalled);
  finally
    Application.RemoveAsyncCalls(Self);
    for I := 0 to Files.Count - 1 do
      Files.Objects[I].Free;
    Files.Free;
    for I := 1 to FolderCount do
      RemoveDir(Dir + PathDelim + IntToStr(I));
    RemoveDir(Dir);
  end;
end;

initialization
  RegisterTest(TTestShellCtrls);
end.
