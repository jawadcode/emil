program Test(Output);
label
  12;
const
  ExampleInteger = 0;
type
  ExampleType = Integer;
  ExampleEnumTy = (Red, Blue, Green);
  CustomIdxTy = (First, Second, Third);
  ExampleRecordTy = record
    X: Integer;
    Y: Real;
    Z: Char
  end;
var
  ExampleVariable: ExampleType;
  ExampleEnum: ExampleEnumTy;
  ExampleRecord: ExampleRecordTy;
  ExampleRef: ^ExampleRecordTy;
  ExampleArray: Array [CustomIdxTy] of Integer;
  ExampleString: Packed Array [1..3] of Char;

  ControlVar: CustomIdxTy;
  ControlVar2: Integer;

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

  ExampleEnum := Green;
  case ExampleEnum of
    Blue, Green : Writeln('Cool');
    Red         : begin Writeln('Warm') end
  end;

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

  (* TODO: Implement `ord` builtin fn *)
  for ControlVar := First to Third do
    ExampleArray[ControlVar] := 1;

  for ControlVar := First to Third do begin
    ExampleArray[ControlVar] := 2;
    Printeger (ExampleArray[ControlVar])
  end;

  Printeger(ExampleArray[Second]);

  ControlVar2 := 0;
  while ControlVar2 < 10 do begin
    Printeger (ControlVar2);
    ControlVar2 := ControlVar2 + 1
  end;

  with ExampleRecord do Writeln(Output, X, Y, Z);
end.
