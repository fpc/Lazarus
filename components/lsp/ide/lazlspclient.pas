{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit lazlspclient;

{$warn 5023 off : no warning about unused units}
interface

uses
  reglazlspclient, lsp.ide.strings, lsp.ide.config, lsp.ide.markup, 
  lsp.ide.controller, lsp.ide.completion, lsp.ide.optionsframe, lsp.ide.sync, 
  lsp.ide.quickfix, lsp.ide.outline, LazarusPackageIntf;

implementation

procedure Register;
begin
  RegisterUnit('reglazlspclient', @reglazlspclient.Register);
end;

initialization
  RegisterPackage('lazlspclient', @Register);
end.
