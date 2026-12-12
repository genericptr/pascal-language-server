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

unit LSP.CallHierarchy;

{$mode objfpc}{$H+}

interface

uses
  Classes, Contnrs, LSP.BaseTypes, LSP.Basic, LSP.DocumentSymbol;

type
  TCallHierarchyItem = class(TLocationItem)
  private
    FName: string;
    FKind: TSymbolKind;
    FSelectionRange: TRange;
  public
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
  published
    property name: string read FName write FName;
    property kind: TSymbolKind read FKind write FKind;
    property selectionRange: TRange read FSelectionRange;
  end;
  TCallHierarchyItems = specialize TGenericCollection<TCallHierarchyItem>;

  TCallHierarchyParams = class(TLSPStreamable)
  private
    FItem: TCallHierarchyItem;
  public
    constructor Create; override;
    destructor Destroy; override;
  published
    property item: TCallHierarchyItem read FItem;
  end;

  TCallHierarchyCall = class(TCollectionItem)
  protected
    FItem: TCallHierarchyItem;
    FFromRanges: TObjectList;
  public
    constructor Create(ACollection: TCollection); override;
    destructor Destroy; override;
    property item: TCallHierarchyItem read FItem write FItem;
  published
    property fromRanges: TObjectList read FFromRanges;
  end;
  TIncomingCall = class(TCallHierarchyCall)
  published
    property &from: TCallHierarchyItem read FItem;
  end;
  TOutgoingCall = class(TCallHierarchyCall)
  published
    property &to: TCallHierarchyItem read FItem;
  end;
  TIncomingCalls = specialize TGenericCollection<TIncomingCall>;
  TOutgoingCalls = specialize TGenericCollection<TOutgoingCall>;

implementation

constructor TCallHierarchyItem.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FSelectionRange := TRange.Create;
end;

destructor TCallHierarchyItem.Destroy;
begin
  FSelectionRange.Free;
  inherited Destroy;
end;

constructor TCallHierarchyParams.Create;
begin
  inherited Create;
  FItem := TCallHierarchyItem.Create(nil);
end;

destructor TCallHierarchyParams.Destroy;
begin
  FItem.Free;
  inherited Destroy;
end;

constructor TCallHierarchyCall.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FFromRanges := TObjectList.Create;
end;

destructor TCallHierarchyCall.Destroy;
begin
  FFromRanges.Free;
  FItem.Free;
  inherited Destroy;
end;

end.
