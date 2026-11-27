program Test(Output);

const
  ExampleInteger = 0;
type
  ExampleType = Integer;
  ExampleRecordTy = record
    X: Integer;
    Y: Real;
    Z: Char
  end;
var
  ExampleVariable: ExampleType;
  ExampleRecord: ExampleRecordTy;

procedure Printeger(n: Integer); forward;

function Identity(x: Integer): Integer;
const
  IdentityElement = 0;
begin
  Identity := x + IdentityElement
end;

procedure Printeger;
begin
  Writeln(n);
end;

begin
  ExampleVariable := ExampleInteger + Identity(123);
  Printeger(ExampleVariable);

  ExampleRecord.X := 123;
  ExampleRecord.Y := 123.456 + ExampleInteger; (* ExampleInteger is coerced into a Real *)
  ExampleRecord.Z := 'J';
  Writeln(ExampleRecord.X, ExampleRecord.Y, ExampleRecord.Z);
end.
