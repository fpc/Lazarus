{
 *****************************************************************************
  See the file COPYING.modifiedLGPL.txt, included in this distribution,
  for details about the license.
 *****************************************************************************
}
unit SearchResultsIntf;

{$mode objfpc}{$H+}

interface

uses
  Classes;

type

  { TIDESearchResultsInterface }

  // Adds pages with matches to the IDE Search Results window
  TIDESearchResultsInterface = class
  public
    // Add a results page for aSearchText and return its page index; refresh and search again are disabled on it
    function AddSearch(const aSearchText: string): integer; virtual; abstract;
    // Start adding matches to page aPageIndex
    procedure BeginUpdate(aPageIndex: integer); virtual; abstract;
    // Add a match from aStartPos to aEndPos (byte,line, 1-based) in aFilename; aLineText is the source line,
    // the match is aMatchLen bytes from aMatchStart (1-based) in it
    procedure AddMatch(aPageIndex: integer; const aFilename: string; const aStartPos, aEndPos: TPoint;
      const aLineText: string; aMatchStart, aMatchLen: integer); virtual; abstract;
    // Finish adding matches to page aPageIndex, aCaption replaces the page caption if not empty
    procedure EndUpdate(aPageIndex: integer; const aCaption: string = ''); virtual; abstract;
    // Show the Search Results window
    procedure Show; virtual; abstract;
  end;

var
  IDESearchResults: TIDESearchResultsInterface = nil; // set by the IDE

implementation

end.
