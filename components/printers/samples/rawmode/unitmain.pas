unit unitmain;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, LResources, Forms, Controls, Graphics, Dialogs, StdCtrls,
  Buttons, Printers, LConvEncoding;

type

  { TForm1 }

  TForm1 = class(TForm)
    btnESCPOS: TButton;
    Button1: TButton;
    btnZPL: TButton;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    ListBox1: TListBox;
    Memo1: TMemo;
    procedure btnESCPOSClick(Sender: TObject);
    procedure btnZPLClick(Sender: TObject);
    procedure Button1Click(Sender: TObject);
    procedure FormCreate(Sender: TObject);
  private
    { private declarations }
    procedure PrintString(S:String);
    procedure PrintStream(St:TStream);
    procedure PrintSample;
    procedure PrintZebraSample;
    procedure PrintEscPosSample;
    function SetCurrentPrinter: boolean;
  public
    { public declarations }
  end; 

var
  Form1: TForm1; 

implementation

{$R *.lfm}

const
  CRLF = #13#10;
  ESC = #$1B;
  GS = #29;

{ TForm1 }

procedure TForm1.FormCreate(Sender: TObject);
begin
  // fill in the printer list
  Listbox1.Items.Assign(Printer.Printers);
end;

procedure TForm1.PrintString(S: String);
var
  Written: Integer;
begin
  Printer.Write(S[1], Length(S), Written);
end;

const
  MaxBufSize = 256;

procedure TForm1.PrintStream(St: TStream);
var
  Written: Integer;
  Buffer: array[0..MaxBufSize-1] of byte;
begin
  while St.Position<St.Size do begin
    Written := St.Read(Buffer, MaxBufSize);
    Printer.Write(Buffer, Written, Written);
  end;
end;

procedure TForm1.PrintSample;
var
  S: TStringStream;
begin
  // print a plain string
  PrintString('===   FIRST A STRING   ==='+LineEnding);
  PrintString(Memo1.Text);
  PrintString('=== NOW USING A STREAM ==='+LineEnding);
  // print using a stream
  S := TStringStream.Create(Memo1.Text);
  PrintStream(S);
  S.Free;
end;

procedure TForm1.PrintZebraSample;
var
  s: String;
begin
  // sample code taken from the Online ZPL viewer
  // http://labelary.com/viewer.html
  s :=
    '^XA' + CRLF +
    '^FX Top section with company logo, name and address.' + CRLF +
    '^CF0,60' + CRLF +
    '^FO50,50^GB100,100,100^FS' + CRLF +
    '^FO75,75^FR^GB100,100,100^FS' + CRLF +
    '^FO88,88^GB50,50,50^FS' + CRLF +
    '^FO220,50^FDInternational Shipping, Inc.^FS' + CRLF +
    '^CF0,40' + CRLF +
    '^FO220,100^FD1000 Shipping Lane^FS' + CRLF +
    '^FO220,135^FDShelbyville TN 38102^FS' + CRLF +
    '^FO220,170^FDUnited States (USA)^FS' + CRLF +
    '^FO50,250^GB700,1,3^FS' + CRLF +
    '^FX Second section with recipient address and permit information.' + CRLF +
    '^CFA,30' + CRLF +
    '^FO50,300^FDJohn Doe^FS' + CRLF +
    '^FO50,340^FD100 Main Street^FS' + CRLF +
    '^FO50,380^FDSpringfield TN 39021^FS' + CRLF +
    '^FO50,420^FDUnited States (USA)^FS' + CRLF +
    '^CFA,15' + CRLF +
    '^FO600,300^GB150,150,3^FS' + CRLF +
    '^FO638,340^FDPermit^FS' + CRLF +
    '^FO638,390^FD123456^FS' + CRLF +
    '^FO50,500^GB700,1,3^FS' + CRLF +
    '^FX Third section with barcode.' + CRLF +
    '^BY5,2,270' + CRLF +
    '^FO100,550^BC^FD12345678^FS' + CRLF +
    '^FX Fourth section (the two boxes on the bottom).' + CRLF +
    '^FO50,900^GB700,250,3^FS' + CRLF +
    '^FO400,900^GB1,250,3^FS' + CRLF +
    '^CF0,40' + CRLF +
    '^FO100,960^FDShipping Ctr. X34B-1^FS' + CRLF +
    '^FO100,1010^FDREF1 F00B47^FS' + CRLF +
    '^FO100,1060^FDREF2 BL4H8^FS' + CRLF +
    '^CF0,190' + CRLF +
    '^FO485,965^FDCA^FS' + CRLF +
    '^XZ' + CRLF;
  PrintString(s);
end;

procedure TForm1.PrintEscPosSample;
var
  s: string;
begin

  // these codes are for a Easy Time 80mm Series printer
  // May also be known as SPRT 80mm Series
  // Configured with WCP1252 encoding but using 58mm paper
  // (therefore it's using at most 32 characters, so not
  //  using 'centered' commands)

  s :=
    ESC + '@' +                                                   // reinitialize
    ESC + 'p' + #0 + #25 + #250 +                                 // open cash drawer
    ESC + 'd' + #3 +                                              // feed 3 lines
    UTF8ToCP1252('Normal áéíóúñöüç ÁÉÍÓÚÑÖÜÇ') + CRLF +
    ESC + 'E' + #1 +                                              // bold on
    UTF8ToCP1252('Negritas áéíóúñöüç ÁÉÍÓÚÑÖÜÇ') + CRLF +
    ESC + 'E' + #0 +                                              // bold off
    GS + '!' + #1 +                                               // double height on
    UTF8ToCP1252('Doble Alto áéíóúñöüç ÁÉÍÓÚÑÖÜÇ') + CRLF +
    GS + '!' + #0 +                                               // double height off
    ESC + '-' + #2 +                                              // underline on
    UTF8ToCP1252('Subrayado áéíóúñöüç ÁÉÍÓÚÑÖÜÇ') + CRLF +
    ESC + '-' + #0 +                                              // underline off
    GS + 'B' + #1 +                                               // inverted on
    UTF8ToCP1252('Invertido áéíóúñöüç ÁÉÍÓÚÑÖÜÇ') + CRLF +
    GS + 'B' + #0 +                                               // inverted off
    ESC + 'M' + #1 +                                              // condensed (font B) on
    UTF8ToCP1252('Condensado áéíóúñöüç ÁÉÍÓÚÑÖÜÇ') + CRLF +
    ESC + 'M' + #0 +                                              // condensed off
    GS + 'k' + #2 + '7702018998807' + #0 +                        // EAN 13 barcode
    '7702018998807' + CRLF +
    //ESC + 'd' + #3 +                                              // feed 3 lines
    GS + 'V' + #66 + #0;                                          // half-Cut paper

  PrintString(s);
end;

function TForm1.SetCurrentPrinter: boolean;
begin
  result := false;
  if Listbox1.ItemIndex<0 then begin
    ShowMessage('Select a printer from the list');
    exit;
  end;

  // on a freshly retrieved printer list, either method could
  // be used to select a printer: SetPrinter or PrinterIndex
  //Printer.PrinterIndex := Listbox1.ItemIndex;
  Printer.SetPrinter(ListBox1.Items[Listbox1.ItemIndex]);
  result := true;
end;

procedure TForm1.Button1Click(Sender: TObject);
begin
  if not SetCurrentPrinter then
    exit;

  Printer.Title := Caption;
  Printer.RawMode := True;
  Printer.BeginDoc;
  PrintSample;
  Printer.EndDoc;
end;

procedure TForm1.btnZPLClick(Sender: TObject);
begin
  if not SetCurrentPrinter then
    exit;

  Printer.Title := 'Zebra test';
  Printer.RawMode := True;
  Printer.BeginDoc;
  PrintZebraSample;
  Printer.EndDoc;
end;

procedure TForm1.btnESCPOSClick(Sender: TObject);
begin
  if not SetCurrentPrinter then
    exit;

  Printer.Title := 'ESC/POS test';
  Printer.RawMode := True;
  Printer.BeginDoc;
  PrintEscPosSample;
  Printer.EndDoc;

end;

end.

