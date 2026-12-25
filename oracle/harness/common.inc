{ Shared by the four harness programs: reading a case and writing its result.
  The record format is described in oracle/README.md. }

function Hex(value, digits: integer): string;
begin
  Hex := IntToHex(value, digits);
end;

{ Cuts the text up to the next separator off the front of s. }
function Next(var s: string; separator: char): string;
var
  p: integer;
begin
  p := Pos(separator, s);
  if p = 0 then
    p := Length(s) + 1;
  Next := Copy(s, 1, p - 1);
  Delete(s, 1, p);
end;

function Num(const s: string): integer;
begin
  Num := StrToInt('$' + s);
end;

function Has(const flags: string; flag: char): byte;
begin
  if Pos(flag, flags) > 0 then
    Has := 1
  else
    Has := 0;
end;

function OrDash(const s: string): string;
begin
  if s = '' then
    OrDash := '-'
  else
    OrDash := s;
end;
