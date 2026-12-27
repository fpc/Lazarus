unit TestLazXmlConf;
{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testutils, testregistry,
  Masks, Laz2_XMLCfg;

type

  { TTestLazXmlConf }

  TTestLazXmlConf = class(TTestCase)
  private
  published
    procedure TestItemList;
  end;

implementation

{ TTestLazXmlConf }

procedure TTestLazXmlConf.TestItemList;
var
  Config: TXMLConfig;

  procedure WriteList(p: string; v: array of string);
  var
    i: Integer;
  begin
    for i := 1 to Length(v) do
      Config.SetDeleteValue(Format(p, [i]), v[i-1], '');
  end;

  procedure AssertList(p: string; v: array of string);
  var
    i: Integer;
    s: String;
  begin
    for i := 1 to Length(v) do begin
      s := Config.GetValue(Format('Root/Data[%d]/Val', [i]), '');
      AssertEquals('Got a1', v[i-1], s);
    end;
  end;

var
  SaveStream: TStringStream;
  path, s: String;
begin
  Config := TXMLConfig.CreateClean('');

  path := 'Root/Data[%d]/Val';
  WriteList(path, ['a1', '', 'a3']);

  AssertEquals('Count', 3, Config.GetListItemCount('Root', 'Data', False));
  AssertEquals('Count', 3, Config.GetListItemCount('Root/', 'Data', False));
  AssertList(path, ['a1', '', 'a3']);


  Config.DeletePath(Format('Root/Data[%d]', [1]));
  AssertEquals('Count', 2, Config.GetListItemCount('Root', 'Data', False));
  AssertList(path, ['', 'a3']);

  Config.SetValue(Format('Root/Data[%d]/Val', [1]), 'a42');
  AssertList(path, ['a42', 'a3']);

  SaveStream := TStringStream.Create;
  Config.WriteToStream(SaveStream);
  s := SaveStream.DataString;

  AssertTrue('Has a2', pos('a42', s) > 1);
  AssertTrue('Has a3', pos('a3', s) > 1);

  Config.Free;

  Config := TXMLConfig.CreateClean('');
  SaveStream.Position := 0;
  Config.ReadFromStream(SaveStream);
  AssertList(path, ['a42', 'a3']);
  Config.Free;

  SaveStream.Free;
end;

initialization

  RegisterTest(TTestLazXmlConf);

end.


