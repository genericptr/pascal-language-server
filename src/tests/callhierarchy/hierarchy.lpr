program hierarchy;
{$mode fpc}
type
  TWorker = object
    class procedure Run;
  end;

procedure Leaf;
begin
end;

procedure Consume(Value: Variant); overload;
begin
end;
procedure Consume(Value: Integer); overload; external;
class procedure TWorker.Run;
var
  Callback: procedure;
  Data: Variant;
  procedure Nested;
  begin
    Leaf;
  end;
begin
  Callback := @Leaf;
  Leaf; Leaf;
  Nested;
  Consume(Data.msg);
end;

begin
  TWorker.Run;
  Leaf;
end.
