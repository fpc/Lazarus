{
    FPReport drill-down demo: a customer list whose rows link to a report
    with the orders of the clicked customer, shown in a second preview.
}
unit frmDrillDown;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, fpreport;

type

  { TDrillDownForm }

  TDrillDownForm = class(TForm)
    BShowCustomers: TButton;
    LInfo: TLabel;
    procedure BShowCustomersClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
  private
    FCustomerData: TFPReportUserData;
    FOrderData: TFPReportUserData;
    FOrders: array of Integer;
    procedure CustomerEOF(Sender: TObject; var aEOF: Boolean);
    procedure CustomerNames(Sender: TObject; aList: TStrings);
    procedure CustomerValue(Sender: TObject; const aName: String; var aValue: Variant);
    procedure OrderEOF(Sender: TObject; var aEOF: Boolean);
    procedure OrderNames(Sender: TObject; aList: TStrings);
    procedure OrderValue(Sender: TObject; const aName: String; var aValue: Variant);
    procedure DoOpenURL(Sender: TObject; const aURL: String);
    function CreateReport(const aTitle: String; aData: TFPReportUserData; out aDataBand: TFPReportDataBand): TFPReport;
    procedure AddMemo(aBand: TFPReportCustomBand; aLeft, aWidth: TFPReportUnits; const aText: String);
    procedure ShowReport(aReport: TFPReport);
  public
    // Show the list of customers in a preview window
    procedure ShowCustomers;
    // Show the orders of customer aCustomerID in a preview window
    procedure ShowOrders(aCustomerID: Integer);
  end;

var
  DrillDownForm: TDrillDownForm;

implementation

{$R *.lfm}

uses
  LCLIntf, fpTTF, fpreportformexport, fpreportpreview;

type
  TCustomer = record
    ID: Integer;
    Name: String;
    City: String;
  end;

  TOrder = record
    CustomerID: Integer;
    OrderNo: Integer;
    Date: String;
    Amount: Double;
  end;

const
  OrdersScheme = 'orders:';

  Customers: array[0..4] of TCustomer = (
    (ID: 1; Name: 'Alpha Supplies'; City: 'Antwerp'),
    (ID: 2; Name: 'Bravo Trading'; City: 'Berlin'),
    (ID: 3; Name: 'Charlie Tools'; City: 'Cork'),
    (ID: 4; Name: 'Delta Foods'; City: 'Dublin'),
    (ID: 5; Name: 'Echo Systems'; City: 'Eindhoven')
  );

  Orders: array[0..11] of TOrder = (
    (CustomerID: 1; OrderNo: 1001; Date: '2026-01-12'; Amount: 1250.00),
    (CustomerID: 1; OrderNo: 1004; Date: '2026-02-03'; Amount: 310.50),
    (CustomerID: 2; OrderNo: 1002; Date: '2026-01-15'; Amount: 99.95),
    (CustomerID: 3; OrderNo: 1003; Date: '2026-01-20'; Amount: 4800.00),
    (CustomerID: 3; OrderNo: 1006; Date: '2026-02-11'; Amount: 720.00),
    (CustomerID: 3; OrderNo: 1009; Date: '2026-03-02'; Amount: 65.20),
    (CustomerID: 4; OrderNo: 1005; Date: '2026-02-07'; Amount: 1530.75),
    (CustomerID: 5; OrderNo: 1007; Date: '2026-02-18'; Amount: 210.00),
    (CustomerID: 5; OrderNo: 1008; Date: '2026-02-25'; Amount: 2999.00),
    (CustomerID: 5; OrderNo: 1010; Date: '2026-03-09'; Amount: 18.40),
    (CustomerID: 1; OrderNo: 1011; Date: '2026-03-14'; Amount: 640.00),
    (CustomerID: 2; OrderNo: 1012; Date: '2026-03-21'; Amount: 1105.10)
  );

// Index of the customer with ID aID in Customers, -1 if not found
function IndexOfCustomer(aID: Integer): Integer;

begin
  Result:=High(Customers);
  while (Result>=0) and (Customers[Result].ID<>aID) do
    Dec(Result);
end;


{ TDrillDownForm }

procedure TDrillDownForm.FormCreate(Sender: TObject);

var
  lDir: String;

begin
  lDir:=ExtractFilePath(ParamStr(0));
  gTTFontCache.SearchPath.Add(lDir+'fonts');
  gTTFontCache.SearchPath.Add(lDir+'..'+PathDelim+'fonts');
{$IFDEF UNIX}
  gTTFontCache.SearchPath.Add(GetUserDir+'.fonts');
  gTTFontCache.SearchPath.Add('/usr/share/fonts/truetype/liberation');
{$ENDIF}
  gTTFontCache.BuildFontCache;
  if PaperManager.PaperCount=0 then
    PaperManager.RegisterStandardSizes;
  FCustomerData:=TFPReportUserData.Create(Self);
  FCustomerData.OnGetEOF:=@CustomerEOF;
  FCustomerData.OnGetNames:=@CustomerNames;
  FCustomerData.OnGetValue:=@CustomerValue;
  FOrderData:=TFPReportUserData.Create(Self);
  FOrderData.OnGetEOF:=@OrderEOF;
  FOrderData.OnGetNames:=@OrderNames;
  FOrderData.OnGetValue:=@OrderValue;
end;


procedure TDrillDownForm.BShowCustomersClick(Sender: TObject);

begin
  ShowCustomers;
end;


procedure TDrillDownForm.CustomerEOF(Sender: TObject; var aEOF: Boolean);

begin
  aEOF:=FCustomerData.RecNo>Length(Customers);
end;


procedure TDrillDownForm.CustomerNames(Sender: TObject; aList: TStrings);

begin
  aList.Add('ID');
  aList.Add('Name');
  aList.Add('City');
end;


procedure TDrillDownForm.CustomerValue(Sender: TObject; const aName: String; var aValue: Variant);

begin
  with Customers[FCustomerData.RecNo-1] do
    case aName of
      'ID': aValue:=IntToStr(ID);
      'Name': aValue:=Name;
      'City': aValue:=City;
    end;
end;


procedure TDrillDownForm.OrderEOF(Sender: TObject; var aEOF: Boolean);

begin
  aEOF:=FOrderData.RecNo>Length(FOrders);
end;


procedure TDrillDownForm.OrderNames(Sender: TObject; aList: TStrings);

begin
  aList.Add('OrderNo');
  aList.Add('Date');
  aList.Add('Amount');
end;


procedure TDrillDownForm.OrderValue(Sender: TObject; const aName: String; var aValue: Variant);

begin
  with Orders[FOrders[FOrderData.RecNo-1]] do
    case aName of
      'OrderNo': aValue:=IntToStr(OrderNo);
      'Date': aValue:=Date;
      'Amount': aValue:=FormatFloat('#,##0.00',Amount);
    end;
end;


procedure TDrillDownForm.DoOpenURL(Sender: TObject; const aURL: String);

begin
  if SameText(Copy(aURL,1,Length(OrdersScheme)),OrdersScheme) then
    ShowOrders(StrToIntDef(Copy(aURL,Length(OrdersScheme)+1,MaxInt),-1))
  else
    OpenURL(aURL);
end;


function TDrillDownForm.CreateReport(const aTitle: String; aData: TFPReportUserData; out aDataBand: TFPReportDataBand): TFPReport;

var
  lPage: TFPReportPage;
  lTitle: TFPReportTitleBand;
  lMemo: TFPReportMemo;

begin
  Result:=TFPReport.Create(nil);
  Result.Title:=aTitle;
  lPage:=TFPReportPage.Create(Result);
  lPage.PageSize.PaperName:='A4';
  lPage.Margins.Left:=20;
  lPage.Margins.Top:=20;
  lPage.Margins.Right:=20;
  lPage.Margins.Bottom:=20;
  lPage.Font.Name:='LiberationSans';
  lPage.Data:=aData;
  lTitle:=TFPReportTitleBand.Create(lPage);
  lTitle.Layout.Height:=20;
  lMemo:=TFPReportMemo.Create(lTitle);
  lMemo.Layout.SetPosition(0,2,170,10);
  lMemo.UseParentFont:=False;
  lMemo.Font.Name:='LiberationSans-Bold';
  lMemo.Font.Size:=16;
  lMemo.Text:=aTitle;
  aDataBand:=TFPReportDataBand.Create(lPage);
  aDataBand.Layout.Height:=8;
  aDataBand.Data:=aData;
end;


procedure TDrillDownForm.AddMemo(aBand: TFPReportCustomBand; aLeft, aWidth: TFPReportUnits; const aText: String);

var
  lMemo: TFPReportMemo;

begin
  lMemo:=TFPReportMemo.Create(aBand);
  lMemo.Layout.SetPosition(aLeft,1,aWidth,6);
  lMemo.Text:=aText;
end;


procedure TDrillDownForm.ShowReport(aReport: TFPReport);

var
  lPreview: TFPreportPreviewExport;

begin
  lPreview:=TFPreportPreviewExport.Create(nil);
  try
    lPreview.OnOpenURL:=@DoOpenURL;
    aReport.RunReport;
    aReport.RenderReport(lPreview);
  finally
    lPreview.Free;
  end;
end;


procedure TDrillDownForm.ShowCustomers;

var
  lReport: TFPReport;
  lBand: TFPReportDataBand;

begin
  lReport:=CreateReport('Customers - click a customer to see its orders',FCustomerData,lBand);
  try
    AddMemo(lBand,0,15,'[ID]');
{$IF FPC_FULLVERSION>=30301}
    // The whole band links to the orders of the customer
    lBand.Hyperlink:=OrdersScheme+'[ID]';
    AddMemo(lBand,15,80,'[Name]');
{$ELSE}
    // Older fcl-report: link from an HTML anchor in a memo
    AddMemo(lBand,15,80,'<a href="'+OrdersScheme+'[ID]">[Name]</a>');
    TFPReportMemo(lBand.Child[1]).Options:=[moAllowHTML];
{$ENDIF}
    AddMemo(lBand,95,75,'[City]');
    ShowReport(lReport);
  finally
    lReport.Free;
  end;
end;


procedure TDrillDownForm.ShowOrders(aCustomerID: Integer);

var
  lReport: TFPReport;
  lBand: TFPReportDataBand;
  lIdx, lCustomer: Integer;

begin
  lCustomer:=IndexOfCustomer(aCustomerID);
  if lCustomer<0 then
    exit;
  SetLength(FOrders,0);
  for lIdx:=0 to High(Orders) do
    if Orders[lIdx].CustomerID=aCustomerID then
      Insert(lIdx,FOrders,Length(FOrders));
  lReport:=CreateReport('Orders of '+Customers[lCustomer].Name,FOrderData,lBand);
  try
    AddMemo(lBand,0,30,'[OrderNo]');
    AddMemo(lBand,30,40,'[Date]');
    AddMemo(lBand,70,40,'[Amount]');
    TFPReportMemo(lBand.Child[2]).TextAlignment.Horizontal:=taRightJustified;
    ShowReport(lReport);
  finally
    lReport.Free;
  end;
end;


end.
