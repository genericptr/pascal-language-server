// Pascal Language Server
// Copyright 2020 Ryan Joseph

// This file is part of Pascal Language Server.

// Pascal Language Server is free software: you can redistribute it
// and/or modify it under the terms of the GNU General Public License
// as published by the Free Software Foundation, either version 3 of
// the License, or (at your option) any later version.

// Pascal Language Server is distributed in the hope that it will be
// useful, but WITHOUT ANY WARRANTY; without even the implied warranty
// of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.

// You should have received a copy of the GNU General Public License
// along with Pascal Language Server.  If not, see
// <https://www.gnu.org/licenses/>.

unit Tests.CallHierarchy;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, fpcunit, testregistry, fpjson,
  LSP.Base, LSP.Basic, LSP.Messages;

type
  TTestCallHierarchy = class(TTestCase)
  private
    FUri: string;
    FTransport: TMessageTransport;
    FDispatcher: TLSPLocalDispatcher;
    FResponses: TObjectList;
    function Request(const Method: string; Params: TJSONObject): TJSONArray;
    function Prepare(Line, Column: Integer): TJSONObject;
    function Calls(const Direction: string; Item: TJSONObject): TJSONArray;
    function FindCall(Edges: TJSONArray; const Side, Name: string): TJSONObject;
    procedure CheckRange(Range: TJSONObject; Line, Column, EndLine, EndColumn: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPrepareMethod;
    procedure TestOutgoingGroupsAndNestedBody;
    procedure TestIncomingGroupsAndAddress;
    procedure TestProgramBlock;
    procedure TestUnresolvedArgument;
    procedure TestCrossUnitCaller;
    procedure TestUnsavedEdit;
  end;

implementation

uses
  CodeCache, CodeToolManager, PasLS.AllCommands;

type
  TQuietTransport = class(TMessageTransport)
    procedure DoSendMessage(Message: TJSONData); override;
    procedure DoSendDiagnostic(const Message: UTF8String); override;
  end;

procedure TQuietTransport.DoSendMessage(Message: TJSONData);
begin
end;

procedure TQuietTransport.DoSendDiagnostic(const Message: UTF8String);
begin
end;

procedure TTestCallHierarchy.SetUp;
var
  ExeDir, Dir: string;
begin
  inherited SetUp;
  // testlsp.lpi builds the program into src/tests, next to the fixtures;
  // build_fpc.sh builds it into build/<target> at the repository root.
  ExeDir := ExtractFilePath(ExpandFileName(ParamStr(0)));
  Dir := ExeDir + 'callhierarchy' + PathDelim;
  if not DirectoryExists(Dir) then
    Dir := IncludeTrailingPathDelimiter(ExpandFileName(
      ConcatPaths([ExeDir, '..', '..', 'src', 'tests', 'callhierarchy'])));
  AssertTrue('Fixtures not found: ' + Dir, DirectoryExists(Dir));
  FUri := PathToURI(Dir + 'hierarchy.lpr');
  FTransport := TQuietTransport.Create;
  FDispatcher := TLSPLocalDispatcher.Create(FTransport);
  FResponses := TObjectList.Create;
end;

procedure TTestCallHierarchy.TearDown;
begin
  FResponses.Free;
  FDispatcher.Free;
  FTransport.Free;
  inherited TearDown;
end;

function TTestCallHierarchy.Request(const Method: string; Params: TJSONObject): TJSONArray;
var
  Msg, Response: TJSONObject;
begin
  Msg := TJSONObject.Create(['jsonrpc', '2.0', 'id', 1, 'method', Method, 'params', Params]);
  try
    Response := FDispatcher.ExecuteRequest(Msg) as TJSONObject;
    FResponses.Add(Response);
    AssertTrue(Method + ': ' + Response.AsJSON, Response.Find('result') is TJSONArray);
    Result := Response.Arrays['result'];
  finally
    Msg.Free;
  end;
end;

function TTestCallHierarchy.Prepare(Line, Column: Integer): TJSONObject;
var
  Items: TJSONArray;
begin
  Items := Request('textDocument/prepareCallHierarchy', TJSONObject.Create([
    'textDocument', TJSONObject.Create(['uri', FUri]),
    'position', TJSONObject.Create(['line', Line, 'character', Column])]));
  AssertEquals('Prepared item count', 1, Items.Count);
  Result := Items.Objects[0];
end;

function TTestCallHierarchy.Calls(const Direction: string; Item: TJSONObject): TJSONArray;
begin
  Result := Request('callHierarchy/' + Direction + 'Calls', TJSONObject.Create(['item', Item.Clone]));
end;

function TTestCallHierarchy.FindCall(Edges: TJSONArray; const Side, Name: string): TJSONObject;
var
  Index: Integer;
begin
  for Index := 0 to Edges.Count - 1 do
    if Edges.Objects[Index].Objects[Side].Strings['name'] = Name then
      exit(Edges.Objects[Index]);
  Fail('Missing ' + Name + ' in ' + Edges.AsJSON);
  Result := nil;
end;

procedure TTestCallHierarchy.CheckRange(Range: TJSONObject; Line, Column, EndLine, EndColumn: Integer);
begin
  AssertEquals('Start line', Line, Range.Objects['start'].Integers['line']);
  AssertEquals('Start character', Column, Range.Objects['start'].Integers['character']);
  AssertEquals('End line', EndLine, Range.Objects['end'].Integers['line']);
  AssertEquals('End character', EndColumn, Range.Objects['end'].Integers['character']);
end;

procedure TTestCallHierarchy.TestPrepareMethod;
var
  Item: TJSONObject;
begin
  Item := Prepare(4, 21);
  AssertEquals('Qualified method', 'TWorker.Run', Item.Strings['name']);
  AssertEquals('Method kind', 6, Item.Integers['kind']);
  AssertEquals('Implementation URI', FUri, Item.Strings['uri']);
  CheckRange(Item.Objects['selectionRange'], 15, 24, 15, 27);
  CheckRange(Item.Objects['range'], 15, 0, 28, 4);
  AssertEquals(Item.AsJSON, Prepare(15, 25).AsJSON);
  AssertEquals(Item.AsJSON, Prepare(31, 11).AsJSON);
end;

procedure TTestCallHierarchy.TestOutgoingGroupsAndNestedBody;
var
  Edges, Sites: TJSONArray;
begin
  Edges := Calls('outgoing', Prepare(15, 25));
  Sites := FindCall(Edges, 'to', 'Leaf').Arrays['fromRanges'];
  AssertEquals('Only direct calls', 2, Sites.Count);
  CheckRange(Sites.Objects[0], 25, 2, 25, 6);
  CheckRange(Sites.Objects[1], 25, 8, 25, 12);
  Edges := Calls('outgoing', FindCall(Edges, 'to', 'Nested').Objects['to']);
  AssertEquals('Nested callees', 1, Edges.Count);
  CheckRange(FindCall(Edges, 'to', 'Leaf').Arrays['fromRanges'].Objects[0], 21, 4, 21, 8);
end;

procedure TTestCallHierarchy.TestIncomingGroupsAndAddress;
var
  Edges: TJSONArray;
begin
  Edges := Calls('incoming', Prepare(7, 12));
  AssertEquals('Distinct callers', 3, Edges.Count);
  AssertEquals('Address excluded', 2, FindCall(Edges, 'from', 'TWorker.Run').Arrays['fromRanges'].Count);
  CheckRange(FindCall(Edges, 'from', 'Nested').Arrays['fromRanges'].Objects[0], 21, 4, 21, 8);
  CheckRange(FindCall(Edges, 'from', '<program>').Arrays['fromRanges'].Objects[0], 32, 2, 32, 6);
end;

procedure TTestCallHierarchy.TestProgramBlock;
var
  Item: TJSONObject;
  Edges: TJSONArray;
begin
  Item := Prepare(30, 1);
  AssertEquals('<program>', Item.Strings['name']);
  AssertEquals(12, Item.Integers['kind']);
  CheckRange(Item.Objects['selectionRange'], 30, 0, 30, 5);
  CheckRange(Item.Objects['range'], 30, 0, 33, 4);
  AssertEquals(Item.AsJSON, Prepare(33, 1).AsJSON);
  Edges := Calls('outgoing', Item);
  AssertEquals(2, Edges.Count);
  CheckRange(FindCall(Edges, 'to', 'TWorker.Run').Arrays['fromRanges'].Objects[0], 31, 10, 31, 13);
  AssertEquals(0, Calls('incoming', Item).Count);
end;

procedure TTestCallHierarchy.TestUnresolvedArgument;
var
  Edge: TJSONObject;
begin
  Edge := FindCall(Calls('outgoing', Prepare(15, 25)), 'to', 'Consume');
  CheckRange(Edge.Arrays['fromRanges'].Objects[0], 27, 2, 27, 9);
  AssertEquals('Consume', Prepare(27, 4).Strings['name']);
end;

procedure TTestCallHierarchy.TestCrossUnitCaller;
var
  Target, Caller: TJSONObject;
  Edges, Sites: TJSONArray;
begin
  FUri := PathToURI(ExtractFilePath(URIToPath(FUri)) + 'calltargets.pas');
  Target := Prepare(4, 11);
  CheckRange(Target.Objects['selectionRange'], 8, 10, 8, 14);
  Edges := Calls('incoming', Target);
  AssertEquals('One program calls the exported routine', 1, Edges.Count);
  Caller := FindCall(Edges, 'from', '<program>');
  Sites := Caller.Arrays['fromRanges'];
  AssertEquals('Qualified address excluded', 1, Sites.Count);
  CheckRange(Sites.Objects[0], 8, 20, 8, 24);
  FUri := Caller.Objects['from'].Strings['uri'];
  AssertEquals(Target.AsJSON, Prepare(8, 20).AsJSON);
  Edges := Calls('outgoing', Caller.Objects['from']);
  AssertEquals(1, Edges.Count);
  AssertEquals(Sites.AsJSON, Edges.Objects[0].Arrays['fromRanges'].AsJSON);
end;

procedure TTestCallHierarchy.TestUnsavedEdit;
var
  Code: TCodeBuffer;
  Saved: string;
  Item: TJSONObject;
begin
  Item := Prepare(15, 25);
  Code := CodeToolBoss.FindFile(URIToPath(FUri));
  Saved := Code.Source;
  try
    Code.Source := StringReplace(Saved, 'Leaf; Leaf;', 'Leaf;', []);
    AssertEquals(1, FindCall(Calls('outgoing', Item), 'to', 'Leaf').Arrays['fromRanges'].Count);
  finally
    Code.Source := Saved;
  end;
end;

initialization
  if LSPHandlerManager.FindHandlerDefByName('', 'textDocument/references') = nil then
    RegisterAllCommands;
  RegisterTest(TTestCallHierarchy);
end.
