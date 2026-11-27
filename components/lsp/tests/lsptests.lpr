{
  Test runner for the LSP client package.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
program lsptests;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes, consoletestrunner, lsp.transport.test, lsp.types.test, lsp.client.test, lsp.integration.test, lsp.shadow.test;

var
  Application : TTestRunner;

begin
  DefaultRunAllTests:=True;
  DefaultFormat:=fPlain;
  Application:=TTestRunner.Create(Nil);
  Application.Initialize;
  Application.Title:='LSP client tests';
  Application.Run;
  Application.Free;
end.
