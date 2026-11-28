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

unit PasLS.CallHierarchy;

{$mode objfpc}{$H+}

interface

uses
  LSP.Base, LSP.Basic, LSP.CallHierarchy;

type
  TPrepareCallHierarchy = class(specialize TLSPRequest<TTextDocumentPositionParams, TCallHierarchyItems>)
    function Process(var Params: TTextDocumentPositionParams): TCallHierarchyItems; override;
  end;
  TOutgoingCallsRequest = class(specialize TLSPRequest<TCallHierarchyParams, TOutgoingCalls>)
    function Process(var Params: TCallHierarchyParams): TOutgoingCalls; override;
  end;
  TIncomingCallsRequest = class(specialize TLSPRequest<TCallHierarchyParams, TIncomingCalls>)
    function Process(var Params: TCallHierarchyParams): TIncomingCalls; override;
  end;

implementation

uses
  Classes, SysUtils, LazUTF8, CodeToolManager, CodeCache, CodeTree, CustomCodeTool, PascalReaderTool,
  BasicCodeTools, FindDeclarationTool, PascalParserTool, LinkScanner, DefineTemplates,
  LSP.DocumentSymbol, PasLS.References, PasLS.Settings;

type
  TCallLookup = class helper for TFindDeclarationTool
    function FindWithoutArguments(Position: Integer; Error: ECodeToolError): TFindContext;
  end;

function TCallLookup.FindWithoutArguments(Position: Integer; Error: ECodeToolError): TFindContext;
var
  ErrorPos, OpenParen, NameEnd, TermStart: Integer;
  Params: TFindDeclarationParams;
  Expr: TExpressionType;
  Ident: string;
begin
  Result := CleanFindContext;
  if (Error.Sender <> Self) or (CaretToCleanPos(ErrorPosition, ErrorPos) <> 0) then
    exit;
  MoveCursorToCleanPos(Position);
  ReadNextAtom;
  NameEnd := CurPos.EndPos;
  ReadNextAtom;
  if not AtomIsChar('(') then
    exit;
  OpenParen := CurPos.StartPos;
  ReadTilBracketClose(true);
  if (ErrorPos <= OpenParen) or (ErrorPos >= CurPos.StartPos) then
    exit;

  TermStart := FindStartOfTerm(Position, false);
  Params := TFindDeclarationParams.Create(Self, BuildSubTreeAndFindDeepestNodeAtPos(Position, true));
  try
    Params.Flags := fdfDefaultForExpressions + [fdfFindVariable, fdfIgnoreOverloadedProcs];
    if TermStart = Position then
      begin
      // A separate identifier prevents lookup in used units from re-reading the arguments.
      Ident := Copy(Src, Position, NameEnd - Position);
      Params.SetIdentifier(Self, PChar(Ident), nil);
      if FindIdentifierInContext(Params) then
        begin
        Result.Tool := Params.NewCodeTool;
        Result.Node := Params.NewNode;
        end;
      end
    else
      begin
      Expr := FindExpressionTypeOfTerm(TermStart, NameEnd, Params, false);
      if Expr.Desc = xtContext then
        Result := Expr.Context;
      end;
  finally
    Params.Free;
  end;
end;

function ResolveCall(Tool: TFindDeclarationTool; Position: Integer): TFindContext;
var
  Caret, Dest: TCodeXYPosition;
  TopLine: Integer;
begin
  Result := CleanFindContext;
  if not Tool.CleanPosToCaret(Position, Caret) then
    exit;
  try
    try
      if not Tool.FindDeclaration(Caret, DefaultFindSmartFlags, Result.Tool, Result.Node, Dest, TopLine) then
        exit(CleanFindContext);
    except
      on Error: ECodeToolError do
        Result := Tool.FindWithoutArguments(Position, Error);
    end;
  except
    on ELinkScannerError do
      exit(CleanFindContext);
    on ECodeToolError do
      exit(CleanFindContext);
  end;
  if (Result.Node <> nil) and (Result.Node.Desc = ctnProcedureHead) then
    Result.Node := Result.Node.Parent;
  if (Result.Node = nil) or (Result.Node.Desc <> ctnProcedure) then
    Result := CleanFindContext;
end;

function NamePosition(const Context: TFindContext): Integer;
var
  Ident: PChar;
begin
  if Context.Node.Desc = ctnBeginBlock then
    exit(Context.Node.StartPos);
  Ident := Context.Tool.GetProcNameIdentifier(Context.Node);
  if Ident = nil then
    exit(0);
  Result := Ident - PChar(Context.Tool.Src) + 1;
end;

function BodyOwner(Node: TCodeTreeNode): TCodeTreeNode;
begin
  while Node <> nil do
    begin
    if Node.Desc = ctnProcedure then
      break;
    if (Node.Desc = ctnBeginBlock) and (Node.Parent <> nil) then
      case Node.Parent.Desc of
        ctnProgram: exit(Node);
        ctnProcedure: exit(Node.Parent);
      end;
    Node := Node.Parent;
    end;
  Result := nil;
end;

{ The body (Later = true) or the declaration (Later = false) that belongs to
  ProcNode. A declaration always comes before its body, so the position decides
  the direction; this also works with the CodeTools of Lazarus 4.0, which cannot
  restrict the search. phpAddClassName matches a method in a class declaration
  with its body. }
function CorrespondingProc(Tool: TPascalReaderTool; ProcNode: TCodeTreeNode; Later: Boolean): TCodeTreeNode;
begin
  Result := Tool.FindCorrespondingProcNode(ProcNode, [phpInUpperCase, phpAddClassName]);
  if (Result <> nil) and ((Result.StartPos > ProcNode.StartPos) <> Later) then
    Result := nil;
end;

function FindImplementation(Context: TFindContext): TFindContext;
var
  StartPos: Integer;
begin
  Result := CleanFindContext;
  // Resolving a call in another unit may have parsed only its interface.
  StartPos := Context.Node.StartPos;
  try
    Context.Tool.BuildTree(lsrEnd);
    Context.Node := Context.Tool.FindDeepestNodeAtPos(StartPos, true).GetNodeOfType(ctnProcedure);
    Context.Node := CorrespondingProc(Context.Tool, Context.Node, true);
    if Context.Tool.FindProcBody(Context.Node) <> nil then
      Result := Context;
  except
    on ECodeToolError do exit;
    on ELinkScannerError do exit;
  end;
end;

function LspColumn(const Caret: TCodeXYPosition): Integer;
begin
  Result := Length(UTF8ToUTF16(Copy(Caret.Code.GetLine(Caret.Y - 1, false), 1, Caret.X - 1)));
end;

function CaretAt(const Uri: string; Position: TPosition): TCodeXYPosition;
var
  Line: UnicodeString;
begin
  Result.Code := CodeToolBoss.LoadFile(URIToPath(Uri), false, false);
  Result.Y := Position.line + 1;
  Result.X := 1;
  if Result.Code <> nil then
    begin
    Line := UTF8ToUTF16(Result.Code.GetLine(Position.line, false));
    Result.X := Length(UTF16ToUTF8(Copy(Line, 1, Position.character))) + 1;
    end;
end;

function ContextAt(const Caret: TCodeXYPosition; out Position: Integer): TFindContext;
var
  Tool: TCodeTool;
begin
  Result := CleanFindContext;
  if (Caret.Code = nil) or not CodeToolBoss.Explore(Caret.Code, Tool, false) or (Tool.Tree.Root = nil) or
    (Tool.CaretToCleanPos(Caret, Position) <> 0) then
    exit;
  Result.Tool := Tool;
  Result.Node := Tool.FindDeepestNodeAtPos(Position, false);
end;

function ItemContext(const Caret: TCodeXYPosition; Resolve: Boolean): TFindContext;
var
  Position, IdentPos: Integer;
  Block, EndPoint: TCodeTreeNode;
begin
  Result := ContextAt(Caret, Position);
  if Result.Tool = nil then
    exit;
  IdentPos := GetIdentStartPosition(Result.Tool.Src, Position);
  if Result.Tool.Tree.Root.Desc = ctnProgram then
    begin
    Block := Result.Tool.FindMainBeginEndNode;
    EndPoint := Result.Tool.Tree.Root.NextBrother;
    // The program node ends where the final "end." starts. Use it rather than
    // the end of the begin block, which includes that "end" in Lazarus 4.0.
    if (Block <> nil) and ((IdentPos = Block.StartPos) or
      ((EndPoint <> nil) and (Position >= Result.Tool.Tree.Root.EndPos) and (Position < EndPoint.EndPos))) then
      begin
      Result.Node := Block;
      exit;
      end;
    end;
  if Result.Node = nil then
    exit;
  Result.Node := Result.Node.GetNodeOfType(ctnProcedure);
  if (Result.Node = nil) or (IdentPos <> NamePosition(Result)) then
    begin
    if not Resolve then
      exit(CleanFindContext);
    Result := ResolveCall(Result.Tool, IdentPos);
    end;
end;

function MakeItem(const Context: TFindContext): TCallHierarchyItem;
var
  First, Last, Selection: TCodeXYPosition;
  NamePos, EndPos: Integer;
  Ident: string;
begin
  Result := nil;
  if Context.Node = nil then
    exit;
  NamePos := NamePosition(Context);
  EndPos := Context.Node.EndPos;
  if (Context.Node.Desc = ctnBeginBlock) and (Context.Node.Parent.NextBrother <> nil) and
    (Context.Node.Parent.NextBrother.Desc = ctnEndPoint) then
    EndPos := Context.Node.Parent.NextBrother.EndPos
  else if (EndPos <= Context.Tool.SrcLen) and (Context.Tool.Src[EndPos] = ';') then
    Inc(EndPos);
  if (NamePos = 0) or not Context.Tool.CleanPosToCaret(NamePos, Selection) or
    not Context.Tool.CleanPosToCaret(Context.Node.StartPos, First) or
    not Context.Tool.CleanPosToCaret(EndPos - 1, Last) then
    exit;
  Inc(Last.X);
  Result := TCallHierarchyItem.Create(nil);
  Ident := GetIdentifier(@Context.Tool.Src[NamePos], false);
  Result.uri := PathToURI(Selection.Code.Filename);
  Result.selectionRange.SetRange(Selection.Y - 1, LspColumn(Selection), Length(UTF8ToUTF16(Ident)));
  if (First.Code = Selection.Code) and (Last.Code = Selection.Code) then
    Result.range.SetRange(First.Y - 1, LspColumn(First), Last.Y - 1, LspColumn(Last))
  else
    Result.range.Assign(Result.selectionRange);
  Result.kind := TSymbolKind._Function;
  if Context.Node.Desc = ctnBeginBlock then
    Result.name := '<program>'
  else
    begin
    Result.name := Context.Tool.ExtractProcName(Context.Node, [phpAddClassName]);
    if Pos('.', Result.name) > 0 then
      Result.kind := TSymbolKind._Method;
    end;
end;

function CanonicalItem(const Context: TFindContext): TCallHierarchyItem;
var
  Impl: TCallHierarchyItem;
begin
  Result := MakeItem(Context);
  if (Result = nil) or (Context.Node.Desc <> ctnProcedure) or (Context.Tool.FindProcBody(Context.Node) <> nil) then
    exit;
  Impl := MakeItem(FindImplementation(Context));
  if Impl <> nil then
    begin
    Result.Free;
    Result := Impl;
    end;
end;

function IsAddress(Tool: TFindDeclarationTool; Position: Integer): Boolean;
begin
  Tool.MoveCursorToCleanPos(Position);
  Tool.ReadPriorAtom;
  while Tool.AtomIsChar('.') do
    begin
    Tool.ReadPriorAtom;
    if not Tool.AtomIsIdentifier then
      exit(false);
    Tool.ReadPriorAtom;
    end;
  Result := Tool.AtomIsChar('@');
end;

procedure AddCall(Calls: TCollection; Item: TCallHierarchyItem; const Site: TCodeXYPosition; Ident: PChar);
var
  Entry: TCallHierarchyCall;
  SiteRange: TRange;
  Index: Integer;
begin
  if Item = nil then
    exit;
  SiteRange := TRange.Create(Site.Y - 1, LspColumn(Site), Length(UTF8ToUTF16(GetIdentifier(Ident, false))));
  for Index := 0 to Calls.Count - 1 do
    begin
    Entry := TCallHierarchyCall(Calls.Items[Index]);
    if (Entry.item.uri = Item.uri) and (Entry.item.selectionRange.start.line = Item.selectionRange.start.line) and
      (Entry.item.selectionRange.start.character = Item.selectionRange.start.character) then
      begin
      Item.Free;
      Entry.fromRanges.Add(SiteRange);
      exit;
      end;
    end;
  Entry := TCallHierarchyCall(Calls.Add);
  Entry.item := Item;
  Entry.fromRanges.Add(SiteRange);
end;

function TPrepareCallHierarchy.Process(var Params: TTextDocumentPositionParams): TCallHierarchyItems;
var
  Item: TCallHierarchyItem;
begin
  Result := nil;
  Item := CanonicalItem(ItemContext(CaretAt(Params.textDocument.uri, Params.position), true));
  if Item <> nil then
    begin
    Result := TCallHierarchyItems.Create;
    Item.Collection := Result;
    end;
end;

procedure CollectOutgoing(const Caller: TFindContext; Calls: TOutgoingCalls);
var
  Block: TCodeTreeNode;
  Tool: TFindDeclarationTool;
  Positions: array of Integer;
  Count, Index, Position: Integer;
  Target: TFindContext;
  Site, Owner: TCodeXYPosition;
begin
  if Caller.Node = nil then
    exit;
  Tool := Caller.Tool;
  Block := Caller.Node;
  if Block.Desc = ctnProcedure then
    Block := Tool.FindProcBody(Block);
  if (Block = nil) or (Block.Desc <> ctnBeginBlock) or not Tool.CleanPosToCaret(NamePosition(Caller), Owner) then
    exit;

  // Lookup moves the CodeTools cursor, so collect this body's atoms first.
  Count := 0;
  Positions := nil;
  Tool.MoveCursorToCleanPos(Block.StartPos);
  repeat
    Tool.ReadNextAtom;
    if (Tool.CurPos.StartPos >= Block.EndPos) or (Tool.CurPos.StartPos > Tool.SrcLen) then
      break;
    if Tool.AtomIsIdentifier and not Tool.AtomIsKeyWord then
      begin
      if Count = Length(Positions) then
        SetLength(Positions, Count * 2 + 32);
      Positions[Count] := Tool.CurPos.StartPos;
      Inc(Count);
      end;
  until false;
  for Index := 0 to Count - 1 do
    begin
    Position := Positions[Index];
    if IsAddress(Tool, Position) or not Tool.CleanPosToCaret(Position, Site) or (Site.Code <> Owner.Code) then
      continue;
    Target := ResolveCall(Tool, Position);
    if Target.Node <> nil then
      AddCall(Calls, CanonicalItem(Target), Site, @Tool.Src[Position]);
    end;
end;

function TOutgoingCallsRequest.Process(var Params: TCallHierarchyParams): TOutgoingCalls;
begin
  Result := TOutgoingCalls.Create;
  CollectOutgoing(ItemContext(CaretAt(Params.item.uri, Params.item.selectionRange.start), false), Result);
end;

function TIncomingCallsRequest.Process(var Params: TCallHierarchyParams): TIncomingCalls;
var
  Caret, Site, CallerName: TCodeXYPosition;
  Target, Caller: TFindContext;
  Decl: TCodeTreeNode;
  Locations: TLocationItems;
  Loc: TLocationItem;
  SearchRoot: string;
  Index, Position: Integer;
begin
  Result := TIncomingCalls.Create;
  Caret := CaretAt(Params.item.uri, Params.item.selectionRange.start);
  Target := ItemContext(Caret, false);
  if (Target.Node = nil) or (Target.Node.Desc <> ctnProcedure) then
    exit;
  Decl := CorrespondingProc(Target.Tool, Target.Node, false);
  if Decl <> nil then
    begin
    Target.Node := Decl;
    if not Target.Tool.CleanPosToCaret(NamePosition(Target), Caret) then
      exit;
    end;
  SearchRoot := CodeToolBoss.GlobalValues.Variables[ExternalMacroStart + 'ProjectDir'];
  if SearchRoot <> '' then
    SearchRoot := IncludeTrailingPathDelimiter(SearchRoot)
  else if ServerSettings.&program <> '' then
    SearchRoot := ServerSettings.&program
  else
    SearchRoot := Caret.Code.Filename;
  Locations := TLocationItems.Create;
  try
    FindReferences(Caret.Code.Filename, SearchRoot, Caret.X, Caret.Y, Locations, Transport, true);
    for Index := 0 to Locations.Count - 1 do
      begin
      Loc := Locations.Items[Index];
      Site.Code := CodeToolBoss.FindFile(URIToPath(Loc.uri));
      Site.X := Loc.range.start.character + 1;
      Site.Y := Loc.range.start.line + 1;
      Caller := ContextAt(Site, Position);
      Caller.Node := BodyOwner(Caller.Node);
      if (Caller.Node <> nil) and not IsAddress(Caller.Tool, Position) and
        Caller.Tool.CleanPosToCaret(NamePosition(Caller), CallerName) and (Site.Code = CallerName.Code) then
        AddCall(Result, MakeItem(Caller), Site, @Caller.Tool.Src[Position]);
      end;
  finally
    Locations.Free;
  end;
end;

end.
