unit DebuggerPropertiesBase;

{$mode objfpc}{$H+}

interface

uses
  Laz2_XMLCfg;

type
  { TDbgConfStringList }

  // A string list that can be used as a property of debugger properties.
  // It is a subclass, so that the IDE can register its own property editor for it.
  TDbgConfStringList = class(TRttiXmlConfStringList)
  end;

  TXmlConfStringList = TDbgConfStringList deprecated 'Use TDbgConfStringList. To be removed in Lazarus 7.99';

implementation

end.
