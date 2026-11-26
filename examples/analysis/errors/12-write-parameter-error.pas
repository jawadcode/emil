program Test12;
type
  Record1 = record
  n: Integer
  end;
var
  Var1: Record1;
begin
  Var1.n := 123;
  Writeln(Var1);
end.
