program Test1(Output);
    var
        Num1 : Real;
        Num2 : Integer;
        Arr  : Array [0..8] of Integer;

    procedure PrintInteger(Num : Integer); begin
        Writeln(Output, Num)
    end;

    procedure PrintReal(Num : Real); begin
        Writeln(Output, Num)
    end;
begin
    Writeln ('Hello World!!!!!!!');
    Num1 := 122.0;
    Num2 := 1;
    PrintReal(Num1 + Num2);
    Writeln(123.234, ', ', 234.456, ', ', 345.567);
    Arr[2] := 234 + 123;
    PrintInteger(Arr[2])
end.
