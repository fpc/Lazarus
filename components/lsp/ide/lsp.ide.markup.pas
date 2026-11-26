{
  SynEdit markup drawing wavy underlines under language server diagnostics.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.ide.markup;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Graphics, LazEditTextAttributes, SynEditMarkup, SynEditMiscClasses,
  SynEdit, lsp.types;

Type

  { TLSPMarkSpan }

  // Underlined part of one editor line; columns are 1-based byte positions, EndX exclusive
  TLSPMarkSpan = record
    Line : Integer;
    StartX : Integer;
    EndX : Integer;
    Severity : TLSPDiagnosticSeverity;
    Message : String;
  end;
  TLSPMarkSpanArray = array of TLSPMarkSpan;

  { TLSPDiagnosticMarkup }

  TLSPDiagnosticMarkup = class(TSynEditMarkup)
  private
    FSpans : TLSPMarkSpanArray;
    FRowSpans : TLSPMarkSpanArray;
    FAttributes : array[TLSPDiagnosticSeverity] of TSynSelectedColor;
    FNextIdx : Integer;
  public
    constructor Create(aSynEdit : TSynEdit);
    destructor Destroy; override;
    // Replace the underlined spans and repaint the affected lines
    procedure SetSpans(const aSpans : TLSPMarkSpanArray);
    // Return the message of the first span covering the 1-based byte position, empty if none
    function MessageAt(aLine, aX : Integer) : String;
    procedure PrepareMarkupForRow(aRow : Integer); override;
    procedure GetNextMarkupColAfterRowCol(const aRow : Integer; const aStartCol : TLazSynDisplayTokenBound;
      const AnRtlInfo : TLazSynDisplayRtlInfo; out ANextPhys, ANextLog : Integer); override;
    function GetMarkupAttributeAtRowCol(const aRow : Integer; const aStartCol : TLazSynDisplayTokenBound;
      const AnRtlInfo : TLazSynDisplayRtlInfo) : TLazEditTextAttributeModifier; override;
    // Spans currently shown
    property Spans : TLSPMarkSpanArray Read FSpans;
  end;

// Return the diagnostic markup of aSynEdit, Nil if none was added
function FindDiagnosticMarkup(aSynEdit : TSynEdit) : TLSPDiagnosticMarkup;
// Return the diagnostic markup of aSynEdit, adding one if needed
function GetDiagnosticMarkup(aSynEdit : TSynEdit) : TLSPDiagnosticMarkup;

implementation

const
  SeverityColors : array[TLSPDiagnosticSeverity] of TColor = (clGray, clRed, $0080FF, clBlue, clGray);

function FindDiagnosticMarkup(aSynEdit: TSynEdit): TLSPDiagnosticMarkup;

begin
  Result:=TLSPDiagnosticMarkup(aSynEdit.MarkupByClass[TLSPDiagnosticMarkup]);
end;


function GetDiagnosticMarkup(aSynEdit: TSynEdit): TLSPDiagnosticMarkup;

begin
  Result:=FindDiagnosticMarkup(aSynEdit);
  if Result=Nil then
    begin
    Result:=TLSPDiagnosticMarkup.Create(aSynEdit);
    aSynEdit.MarkupManager.AddMarkUp(Result);
    end;
end;


{ TLSPDiagnosticMarkup }

constructor TLSPDiagnosticMarkup.Create(aSynEdit: TSynEdit);

var
  lSeverity : TLSPDiagnosticSeverity;

begin
  inherited Create(aSynEdit);
  for lSeverity in TLSPDiagnosticSeverity do
    begin
    FAttributes[lSeverity]:=TSynSelectedColor.Create;
    FAttributes[lSeverity].Clear;
    FAttributes[lSeverity].FrameColor:=SeverityColors[lSeverity];
    FAttributes[lSeverity].FrameStyle:=LazEditTextAttributes.slsWaved;
    FAttributes[lSeverity].FrameEdges:=LazEditTextAttributes.sfeBottom;
    end;
end;


destructor TLSPDiagnosticMarkup.Destroy;

var
  lSeverity : TLSPDiagnosticSeverity;

begin
  for lSeverity in TLSPDiagnosticSeverity do
    FreeAndNil(FAttributes[lSeverity]);
  inherited Destroy;
end;


procedure TLSPDiagnosticMarkup.SetSpans(const aSpans: TLSPMarkSpanArray);

var
  lMin,lMax,I : Integer;

begin
  lMin:=MaxInt;
  lMax:=0;
  For I:=0 to Length(FSpans)-1 do
    begin
    if FSpans[I].Line<lMin then lMin:=FSpans[I].Line;
    if FSpans[I].Line>lMax then lMax:=FSpans[I].Line;
    end;
  For I:=0 to Length(aSpans)-1 do
    begin
    if aSpans[I].Line<lMin then lMin:=aSpans[I].Line;
    if aSpans[I].Line>lMax then lMax:=aSpans[I].Line;
    end;
  FSpans:=Copy(aSpans);
  if lMax>=lMin then
    InvalidateSynLines(lMin,lMax);
end;


function TLSPDiagnosticMarkup.MessageAt(aLine, aX: Integer): String;

var
  lSpan : TLSPMarkSpan;

begin
  Result:='';
  for lSpan in FSpans do
    if (lSpan.Line=aLine) and (aX>=lSpan.StartX) and (aX<lSpan.EndX) then
      exit(lSpan.Message);
end;


procedure TLSPDiagnosticMarkup.PrepareMarkupForRow(aRow: Integer);

var
  I,J,lCount : Integer;
  lSpan : TLSPMarkSpan;

begin
  inherited PrepareMarkupForRow(aRow);
  FNextIdx:=0;
  SetLength(FRowSpans,Length(FSpans));
  lCount:=0;
  for lSpan in FSpans do
    if lSpan.Line=aRow then
      begin
      J:=lCount;
      While (J>0) and (FRowSpans[J-1].StartX>lSpan.StartX) do
        begin
        FRowSpans[J]:=FRowSpans[J-1];
        Dec(J);
        end;
      FRowSpans[J]:=lSpan;
      Inc(lCount);
      end;
  SetLength(FRowSpans,lCount);
  For I:=1 to lCount-1 do
    if FRowSpans[I].StartX<FRowSpans[I-1].EndX then
      FRowSpans[I].StartX:=FRowSpans[I-1].EndX;
end;


procedure TLSPDiagnosticMarkup.GetNextMarkupColAfterRowCol(const aRow: Integer; const aStartCol: TLazSynDisplayTokenBound;
  const AnRtlInfo: TLazSynDisplayRtlInfo; out ANextPhys, ANextLog: Integer);

var
  I : Integer;

begin
  ANextPhys:=-1;
  ANextLog:=-1;
  For I:=FNextIdx to Length(FRowSpans)-1 do
    begin
    if FRowSpans[I].StartX>aStartCol.Logical then
      begin
      ANextLog:=FRowSpans[I].StartX;
      FNextIdx:=I;
      exit;
      end;
    if FRowSpans[I].EndX>aStartCol.Logical then
      begin
      ANextLog:=FRowSpans[I].EndX;
      FNextIdx:=I;
      exit;
      end;
    end;
  FNextIdx:=Length(FRowSpans);
end;


function TLSPDiagnosticMarkup.GetMarkupAttributeAtRowCol(const aRow: Integer; const aStartCol: TLazSynDisplayTokenBound;
  const AnRtlInfo: TLazSynDisplayRtlInfo): TLazEditTextAttributeModifier;

var
  I : Integer;

begin
  Result:=Nil;
  For I:=0 to Length(FRowSpans)-1 do
    if (aStartCol.Logical>=FRowSpans[I].StartX) and (aStartCol.Logical<FRowSpans[I].EndX) then
      exit(FAttributes[FRowSpans[I].Severity]);
end;


end.
