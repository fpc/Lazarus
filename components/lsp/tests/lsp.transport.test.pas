{
  Tests for the Content-Length message framer.
  This file is part of the Lazarus Component Library (LCL).
  See the file COPYING.modifiedLGPL.txt, included in this distribution, for details about the license.
}
unit lsp.transport.test;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, lsp.transport;

Type

  { TLSPFramerTest }

  TLSPFramerTest = class(TTestCase)
  private
    FFramer : TLSPMessageFramer;
    procedure FeedString(const aData : RawByteString);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSingleMessage;
    procedure TestTwoMessagesInOneChunk;
    procedure TestByteByByte;
    procedure TestSplitHeader;
    procedure TestIncompleteBody;
    procedure TestExtraHeaders;
    procedure TestHeaderCaseInsensitive;
    procedure TestNonASCIIBody;
    procedure TestEmptyBody;
    procedure TestMissingContentLengthRaises;
    procedure TestHeaderTooLargeRaises;
    procedure TestFrame;
    procedure TestLargeMessage;
  end;

implementation

const
  CRLF = #13#10;

procedure TLSPFramerTest.FeedString(const aData: RawByteString);

begin
  if Length(aData)>0 then
    FFramer.Feed(aData[1],Length(aData));
end;


procedure TLSPFramerTest.SetUp;

begin
  FFramer:=TLSPMessageFramer.Create;
end;


procedure TLSPFramerTest.TearDown;

begin
  FreeAndNil(FFramer);
end;


procedure TLSPFramerTest.TestSingleMessage;

var
  lMsg : TJSONStringType;

begin
  FeedString('Content-Length: 2'+CRLF+CRLF+'{}');
  AssertTrue('Message available',FFramer.NextMessage(lMsg));
  AssertEquals('Body','{}',lMsg);
  AssertFalse('No second message',FFramer.NextMessage(lMsg));
  AssertEquals('Nothing pending',0,FFramer.Pending);
end;


procedure TLSPFramerTest.TestTwoMessagesInOneChunk;

var
  lMsg : TJSONStringType;

begin
  FeedString('Content-Length: 3'+CRLF+CRLF+'[1]Content-Length: 4'+CRLF+CRLF+'true');
  AssertTrue('First message',FFramer.NextMessage(lMsg));
  AssertEquals('First body','[1]',lMsg);
  AssertTrue('Second message',FFramer.NextMessage(lMsg));
  AssertEquals('Second body','true',lMsg);
  AssertFalse('No third message',FFramer.NextMessage(lMsg));
end;


procedure TLSPFramerTest.TestByteByByte;

var
  lData : RawByteString;
  lMsg : TJSONStringType;
  I,lFound : Integer;

begin
  lData:='Content-Length: 7'+CRLF+CRLF+'"hello"'+'Content-Length: 1'+CRLF+CRLF+'1';
  lFound:=0;
  For I:=1 to Length(lData) do
    begin
    FFramer.Feed(lData[I],1);
    While FFramer.NextMessage(lMsg) do
      begin
      Inc(lFound);
      if lFound=1 then
        AssertEquals('First body','"hello"',lMsg)
      else
        AssertEquals('Second body','1',lMsg);
      end;
    end;
  AssertEquals('Both messages found',2,lFound);
end;


procedure TLSPFramerTest.TestSplitHeader;

var
  lMsg : TJSONStringType;

begin
  FeedString('Content-Len');
  AssertFalse('Header incomplete',FFramer.NextMessage(lMsg));
  FeedString('gth: 2'+#13);
  AssertFalse('Header still incomplete',FFramer.NextMessage(lMsg));
  FeedString(#10#13#10'{}');
  AssertTrue('Message after header completed',FFramer.NextMessage(lMsg));
  AssertEquals('Body','{}',lMsg);
end;


procedure TLSPFramerTest.TestIncompleteBody;

var
  lMsg : TJSONStringType;

begin
  FeedString('Content-Length: 9'+CRLF+CRLF+'{"a":');
  AssertFalse('Body incomplete',FFramer.NextMessage(lMsg));
  FeedString('123}');
  AssertTrue('Body complete',FFramer.NextMessage(lMsg));
  AssertEquals('Body','{"a":123}',lMsg);
end;


procedure TLSPFramerTest.TestExtraHeaders;

var
  lMsg : TJSONStringType;

begin
  FeedString('Content-Type: application/vscode-jsonrpc; charset=utf-8'+CRLF+'Content-Length: 2'+CRLF+CRLF+'[]');
  AssertTrue('Message available',FFramer.NextMessage(lMsg));
  AssertEquals('Body','[]',lMsg);
end;


procedure TLSPFramerTest.TestHeaderCaseInsensitive;

var
  lMsg : TJSONStringType;

begin
  FeedString('content-length:2'+CRLF+CRLF+'{}');
  AssertTrue('Message available',FFramer.NextMessage(lMsg));
  AssertEquals('Body','{}',lMsg);
end;


procedure TLSPFramerTest.TestNonASCIIBody;

var
  lBody : UTF8String;
  lMsg : TJSONStringType;

begin
  lBody:='"caf'#$C3#$A9' '#$E2#$82#$AC' '#$F0#$9F#$98#$80'"';
  FeedString('Content-Length: '+IntToStr(Length(lBody))+CRLF+CRLF);
  FeedString(lBody);
  AssertTrue('Message available',FFramer.NextMessage(lMsg));
  AssertEquals('Byte length kept',Length(lBody),Length(lMsg));
  AssertTrue('Bytes kept',CompareByte(lBody[1],lMsg[1],Length(lBody))=0);
end;


procedure TLSPFramerTest.TestEmptyBody;

var
  lMsg : TJSONStringType;

begin
  FeedString('Content-Length: 0'+CRLF+CRLF+'Content-Length: 2'+CRLF+CRLF+'{}');
  AssertTrue('Empty message',FFramer.NextMessage(lMsg));
  AssertEquals('Empty body','',lMsg);
  AssertTrue('Next message',FFramer.NextMessage(lMsg));
  AssertEquals('Second body','{}',lMsg);
end;


procedure TLSPFramerTest.TestMissingContentLengthRaises;

var
  lMsg : TJSONStringType;
  lRaised : Boolean;

begin
  FeedString('Content-Type: x'+CRLF+CRLF+'Content-Length: 2'+CRLF+CRLF+'{}');
  lRaised:=False;
  try
    FFramer.NextMessage(lMsg);
  except
    on E : ELSPFraming do
      lRaised:=True;
  end;
  AssertTrue('Header without Content-Length raises ELSPFraming',lRaised);
  AssertTrue('Following message still found',FFramer.NextMessage(lMsg));
  AssertEquals('Body of following message','{}',lMsg);
end;


procedure TLSPFramerTest.TestHeaderTooLargeRaises;

var
  lMsg : TJSONStringType;
  lRaised : Boolean;

begin
  FFramer.MaxHeaderSize:=16;
  FeedString(StringOfChar('x',40));
  lRaised:=False;
  try
    FFramer.NextMessage(lMsg);
  except
    on E : ELSPFraming do
      lRaised:=True;
  end;
  AssertTrue('Oversized header raises ELSPFraming',lRaised);
  AssertEquals('Buffer discarded',0,FFramer.Pending);
end;


procedure TLSPFramerTest.TestFrame;

var
  lBody : UTF8String;
  lFrame : RawByteString;

begin
  AssertEquals('Framed message','Content-Length: 2'+CRLF+CRLF+'{}',TLSPMessageFramer.Frame('{}'));
  SetLength(lBody,2);
  lBody[1]:=#$C3;
  lBody[2]:=#$A9;
  lFrame:=TLSPMessageFramer.Frame(lBody);
  AssertEquals('Length counts bytes',Length('Content-Length: 2'+CRLF+CRLF)+2,Length(lFrame));
  AssertEquals('Header with byte length','Content-Length: 2'+CRLF+CRLF,Copy(lFrame,1,Length(lFrame)-2));
  AssertTrue('Body bytes unchanged',(lFrame[Length(lFrame)-1]=#$C3) and (lFrame[Length(lFrame)]=#$A9));
end;


procedure TLSPFramerTest.TestLargeMessage;

var
  lBody : RawByteString;
  lMsg : TJSONStringType;
  I : Integer;

begin
  lBody:='"'+StringOfChar('a',300000)+'"';
  FeedString('Content-Length: '+IntToStr(Length(lBody))+CRLF+CRLF);
  I:=1;
  While I<=Length(lBody) do
    begin
    FFramer.Feed(lBody[I],1+(Length(lBody)-I) mod 4096);
    Inc(I,1+(Length(lBody)-I) mod 4096);
    end;
  AssertTrue('Message available',FFramer.NextMessage(lMsg));
  AssertEquals('Length',Length(lBody),Length(lMsg));
end;


initialization
  RegisterTest(TLSPFramerTest);
end.
