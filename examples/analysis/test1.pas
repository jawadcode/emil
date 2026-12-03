program Test(Output);
label
  12;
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
  ExampleRef: ^ExampleRecordTy;
  ExampleArray: Array[0..3] of Integer;
  ExampleString: Packed Array[1..3] of Char;

  ControlVar: Integer;

procedure Printeger(N: Integer); forward;

function Identity(X: Integer): Integer;
const
  IdentityElement = ExampleInteger;
begin
  Identity := X + IdentityElement
end;

procedure Printeger;
begin
  Writeln(Output, N);
end;

begin
  ExampleVariable := ExampleInteger + Identity(123);
  Printeger(ExampleVariable);

  ExampleRecord.X := 123;
  goto 12;
  12:;
  (* ExampleInteger is coerced into a Real *)
  ExampleRecord.Y := 123.456 + ExampleInteger;
  ExampleRecord.Z := 'J';
  Writeln(Output, ExampleRecord.X, ExampleRecord.Y, ExampleRecord.Z);

  ExampleRef := nil;
  ExampleRef^.X := 234; (* null-pointer dereference 💣 *)

  ExampleString := 'hi ';
  Writeln(Output, ExampleString);

  for ControlVar := 0 to 3 do
    ExampleArray[ControlVar] := ControlVar;

  for ControlVar := 0 to 3 do begin
    ExampleArray[ControlVar] := ControlVar * 2;
    Printeger (ExampleArray[ControlVar])
  end;

  Printeger(ExampleArray[2]);
end.
