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

unit Tests.References;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Contnrs, fpcunit, testregistry, fpjson,
  LSP.Base, LSP.Basic, LSP.Messages;

type
  TTestReferences = class(TTestCase)
  private
    FDir: string;
    FTransport: TMessageTransport;
    FDispatcher: TLSPLocalDispatcher;
    FResponses: TObjectList;
    function References(const FileName: string; Line, Column: Integer): TJSONArray;
    function CountIn(Locations: TJSONArray; const FileName: string): Integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFileAtCursor;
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

procedure TTestReferences.SetUp;
var
  ExeDir: string;
begin
  inherited SetUp;
  // testlsp.lpi builds the program into src/tests, next to the fixtures;
  // build_fpc.sh builds it into build/<target> at the repository root.
  ExeDir := ExtractFilePath(ExpandFileName(ParamStr(0)));
  FDir := ExeDir + 'references' + PathDelim;
  if not DirectoryExists(FDir) then
    FDir := IncludeTrailingPathDelimiter(ExpandFileName(
      ConcatPaths([ExeDir, '..', '..', 'src', 'tests', 'references'])));
  AssertTrue('Fixtures not found: ' + FDir, DirectoryExists(FDir));
  FTransport := TQuietTransport.Create;
  FDispatcher := TLSPLocalDispatcher.Create(FTransport);
  FResponses := TObjectList.Create;
end;

procedure TTestReferences.TearDown;
begin
  FResponses.Free;
  FDispatcher.Free;
  FTransport.Free;
  inherited TearDown;
end;

function TTestReferences.References(const FileName: string; Line, Column: Integer): TJSONArray;
var
  Msg, Response: TJSONObject;
begin
  Msg := TJSONObject.Create(['jsonrpc', '2.0', 'id', 1,
    'method', 'textDocument/references',
    'params', TJSONObject.Create([
      'textDocument', TJSONObject.Create(['uri', PathToURI(FDir + FileName)]),
      'position', TJSONObject.Create(['line', Line, 'character', Column]),
      'context', TJSONObject.Create(['includeDeclaration', true])])]);
  try
    Response := FDispatcher.ExecuteRequest(Msg) as TJSONObject;
    FResponses.Add(Response);
    AssertTrue(Response.AsJSON, Response.Find('result') is TJSONArray);
    Result := Response.Arrays['result'];
  finally
    Msg.Free;
  end;
end;

function TTestReferences.CountIn(Locations: TJSONArray; const FileName: string): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Locations.Count - 1 do
    if SameFileName(ExtractFileName(URIToPath(Locations.Objects[I].Strings['uri'])), FileName) then
      Inc(Result);
end;

procedure TTestReferences.TestFileAtCursor;
begin
  // A program file is not collected as a project unit, so it is searched
  // only because the request was made from it.
  AssertEquals('Call in the file at the cursor', 1,
    CountIn(References('refmain.lpr', 5, 3), 'refmain.lpr'));
end;

procedure TTestReferences.TestUnsavedEdit;
var
  Code: TCodeBuffer;
  Saved, Edited: string;
begin
  Code := CodeToolBoss.LoadFile(FDir + 'refother.pas', false, false);
  AssertNotNull('refother.pas loaded', Code);
  Saved := Code.Source;
  Edited := StringReplace(Saved, 'Hello;', 'Hello; Hello;', []);
  try
    // textDocument/didChange stores the editor text the same way.
    Code.Source := Edited;
    AssertEquals('Calls in the unsaved buffer', 2,
      CountIn(References('refunit.pas', 4, 11), 'refother.pas'));
    AssertEquals('Unsaved buffer kept', Edited, Code.Source);
  finally
    Code.Source := Saved;
  end;
end;

initialization
  if LSPHandlerManager.FindHandlerDefByName('', 'textDocument/references') = nil then
    RegisterAllCommands;
  RegisterTest(TTestReferences);
end.
