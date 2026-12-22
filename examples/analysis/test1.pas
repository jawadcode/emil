program Test(Output, Numbers);
label
  12;
const
  ExampleInteger = 0;
type
  ExampleType = Integer;
  ExampleEnumTy = (Red, Blue, Green);
  CustomIdxTy = (First, Second, Third);
  CustomIdxTySubrange = Second..Third;
  ExampleRecordTy = record
    X: Integer;
    Y: Real;
    Z: Char
  end;
var
  Numbers: File of Integer;

  ExampleVariable: ExampleType;
  ExampleEnum: ExampleEnumTy;
  ExampleRecord: ExampleRecordTy;
  ExampleRef: ^ExampleRecordTy;
  ExampleArray: Array [CustomIdxTySubrange] of Integer;
  ExampleString: Packed Array [1..3] of Char;
  ExampleMatrix: Array [CustomIdxTySubrange, 1..9, 2..8] of Integer;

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

procedure Runner(procedure P(N: Integer); N: Integer); begin P(N) end;

function Twice(function F(N: Integer): Integer; N: Integer) : Integer;
begin
  Twice := F(F(N));
end;

function AddOne(N: Integer) : Integer; begin AddOne := N + 1 end;

begin
  ExampleMatrix[Second, 7, 6] := 123;
  Writeln;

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

  ExampleRef := Nil;
  ExampleRef^.X := 234; (* null-pointer dereference 💣 *)

  ExampleString := 'hi ';
  Writeln(Output, ExampleString);

  (* TODO: Implement `ord` builtin fn *)
  for ControlVar := Second to Third do
    ExampleArray[ControlVar] := 1;

  for ControlVar := Second to Third do begin
    ExampleArray[ControlVar] := 2;
    Printeger (ExampleArray[ControlVar])
  end;

  Printeger(ExampleArray[Second]);

  ControlVar2 := 0;
  while (ControlVar2 < 10) = True do begin
    Printeger (ControlVar2);
    ControlVar2 := ControlVar2 + 1
  end;

  with ExampleRecord do Writeln(Output, X, Y, Z);

  Runner(Printeger, 123);

  ExampleVariable := Twice(AddOne, 1);
  Printeger (ExampleVariable);
end.
