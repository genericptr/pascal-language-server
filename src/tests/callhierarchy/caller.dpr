program Caller;

uses CallTargets;

var
  Callback: procedure;
begin
  Callback := @CallTargets.Ping;
  {漢😀} CallTargets.Ping;
end.
