program TestLazUtils;

{$mode objfpc}{$H+}

uses
  Classes, ConsoleTestRunner, TestMasks, TestLazXmlConf;

type
  TMyTestRunner = class(TTestRunner)
  protected
    // override protected methods for customization
  end;

var
  Application: TMyTestRunner;

begin
  DefaultRunAllTests := true;
  DefaultFormat := fXML;
  Application := TMyTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'FPCUnit console test runner';
  Application.Run;
  Application.Free;
end.

