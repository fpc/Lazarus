unit dmImages;

{$mode ObjFPC}{$H+}

interface

uses
  Classes,
  Controls;

// Some selected image indices to simplify updating images.
const
  iiConnection   = 0;
  iiTables       = 1;
  iiTable        = 2;
  iiFields       = 3;
  iiField        = 4;
  iiIndexes      = 5;
  iiIndex        = 27;
  iiTableData    = 7;
  iiIndexFields  = 8;
  iiIndexOptions = 9;
  iiConnections  = 30;
  iiDataDict     = 32;
  iiSequences    = 6;
  iiSequence     = 23;
  iiForeignKeys  = 46;
  iiForeignKey   = 25;
  iiDomains      = 47;
  iiDomain       = 21;
  iiDelete       = 16;
  iiView         = 50;
  iiViews        = 51;
  iiProcedure    = 52;
  iiProcedures   = 53;
  iiProcedureParam  = 54;
  iiProcedureParams = 55;
  iiTrigger      = 56;
  iiTriggers     = 57;
  iiException    = 58;
  iiExceptions   = 59;
  iiRole         = 60;
  iiRoles        = 61;
  iiGrant        = 62;
  iiGrants       = 63;
  iiSchema       = 64;
  iiSchemas      = 65;
  iiUserType     = 66;
  iiUserTypes    = 67;
  iiCheckConstraint   = 68;
  iiCheckConstraints  = 69;
  iiUniqueConstraint  = 70;
  iiUniqueConstraints = 71;
  iiDDLScript    = 72;
  iiCompare      = 73;

type

  { TImgDatamodule }

  TImgDatamodule = class(TDataModule)
    AppImages: TImageList;
    DBNavigatorImages: TImageList;
  private

  public

  end;

var
  ImgDatamodule: TImgDatamodule;

implementation

{$R *.lfm}

end.

