program lazdatadesktop;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}{$IFDEF UseCThreads}
  cthreads,
  {$ENDIF}{$ENDIF}
  Interfaces, // this includes the LCL widgetset
  Forms, frmmain, dicteditor, DBFLaz, dmImages, frmimportdd,
  frmgeneratesql, RunTimeTypeInfoControls, frmSQLConnect,
  ddfiles, frmselectconnectiontype,
  lazdatadeskstr, fraquery, fradata, fraconnection,
  reglddfeatures, lazddsqlutils, fraparams
  {$IFDEF VER3_2}, fpddwrappers{$ENDIF};

{$R *.res}

begin
  Application.Scaled:=True;
  Application.Title:='Lazarus Data Desktop';
  Application.Initialize;
  Application.CreateForm(TImgDatamodule, ImgDataModule);
  Application.CreateForm(TMainForm, MainForm);
  Application.Run;
end.

