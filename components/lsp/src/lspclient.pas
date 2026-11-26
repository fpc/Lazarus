{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit lspclient;

{$warn 5023 off : no warning about unused units}
interface

uses
  lsp.transport, lsp.types, lsp.document, lsp.client.calls, lsp.client, 
  LazarusPackageIntf;

implementation

procedure Register;
begin
end;

initialization
  RegisterPackage('lspclient', @Register);
end.
