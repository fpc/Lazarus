unit TestAlignControls;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, Controls, ExtCtrls, Forms, Interfaces, TestGlobals;

type

  { TTestAlignControls }

  TTestAlignControls = class(TTestCase)
  private
    FForm: TForm;
    FHost: TPanel;
    procedure AddPanel(aName: string; aAlign: TAlign; aPos: integer);
    function GetOrder: string;
    procedure SetHostSize(aSize: integer; Vertical: boolean);
    procedure ShrinkAndGrow(Vertical: boolean);
    procedure CheckOrder(aAlign: TAlign);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // issues #36187, #32934: the order must be the same after a resize
    procedure TestKeepOrderAlLeft;
    procedure TestKeepOrderAlRight;
    procedure TestKeepOrderAlTop;
    procedure TestKeepOrderAlBottom;
    // issue #36186: InvalidatePreferredSize loop detected
    procedure TestNoLoopWithBorderSpacing;
  end;

implementation

const
  FullSize = 500;

{ TTestAlignControls }

procedure TTestAlignControls.SetUp;
begin
  inherited SetUp;
  FForm:=TForm.CreateNew(nil);
  FForm.SetBounds(0,0,FullSize+50,FullSize+50);
  FHost:=TPanel.Create(FForm);
  FHost.SetBounds(0,0,FullSize,FullSize);
  FHost.Parent:=FForm;
end;

procedure TTestAlignControls.TearDown;
begin
  FreeAndNil(FForm);
  inherited TearDown;
end;

procedure TTestAlignControls.AddPanel(aName: string; aAlign: TAlign; aPos: integer);
var
  APanel: TPanel;
begin
  APanel:=TPanel.Create(FForm);
  APanel.Name:=aName;
  APanel.SetBounds(aPos,aPos,75,75);
  APanel.Align:=aAlign;
  APanel.Parent:=FHost;
end;

function TTestAlignControls.GetOrder: string;
// the names of the controls from left to right and from top to bottom
var
  List: TStringList;
  i: Integer;
  AControl: TControl;
begin
  Result:='';
  List:=TStringList.Create;
  try
    for i:=0 to FHost.ControlCount-1 do begin
      AControl:=FHost.Controls[i];
      List.Add(Format('%.6d%s',[100000+AControl.Left+AControl.Top,AControl.Name]));
    end;
    List.Sort;
    for i:=0 to List.Count-1 do
      Result:=Result+copy(List[i],7,100);
  finally
    List.Free;
  end;
end;

procedure TTestAlignControls.SetHostSize(aSize: integer; Vertical: boolean);
begin
  if Vertical then
    FHost.Height:=aSize
  else
    FHost.Width:=aSize;
end;

procedure TTestAlignControls.ShrinkAndGrow(Vertical: boolean);
// pixel by pixel, as when a user drags the edge of a form
var
  i: Integer;
begin
  for i:=FullSize downto 0 do
    SetHostSize(i,Vertical);
  for i:=0 to FullSize do
    SetHostSize(i,Vertical);
end;

procedure TTestAlignControls.CheckOrder(aAlign: TAlign);
var
  i: Integer;
begin
  FForm.DisableAutoSizing;
  for i:=1 to 4 do
    AddPanel(chr(ord('A')+i-1),aAlign,i*80);
  for i:=0 to FHost.ControlCount-1 do
    FHost.Controls[i].BorderSpacing.Around:=2;
  // one control with more space on the side it is aligned to
  with FHost.Controls[2].BorderSpacing do
    case aAlign of
      alLeft: Left:=4;
      alRight: Right:=4;
      alTop: Top:=4;
      alBottom: Bottom:=4;
    end;
  FForm.EnableAutoSizing;
  FForm.Show;
  AssertEquals('order before the resize','ABCD',GetOrder);
  ShrinkAndGrow(aAlign in [alTop,alBottom]);
  AssertEquals('order after the resize','ABCD',GetOrder);
end;

procedure TTestAlignControls.TestKeepOrderAlLeft;
begin
  CheckOrder(alLeft);
end;

procedure TTestAlignControls.TestKeepOrderAlRight;
begin
  CheckOrder(alRight);
end;

procedure TTestAlignControls.TestKeepOrderAlTop;
begin
  CheckOrder(alTop);
end;

procedure TTestAlignControls.TestKeepOrderAlBottom;
begin
  CheckOrder(alBottom);
end;

procedure TTestAlignControls.TestNoLoopWithBorderSpacing;
var
  i: Integer;
begin
  FForm.DisableAutoSizing;
  for i:=1 to 4 do
    AddPanel(chr(ord('A')+i-1),alLeft,i*80);
  FHost.Controls[0].BorderSpacing.Right:=100;
  for i:=1 to 3 do
    FHost.Controls[i].BorderSpacing.Left:=20;
  FForm.EnableAutoSizing;
  FForm.Show;
  ShrinkAndGrow(false);
  AssertEquals('order after the resize','ABCD',GetOrder);
end;

initialization
  AddToLCLTestSuite(TTestAlignControls);

end.

