program Test1(Output);
    var
        Num : Integer;
        Arr : Array [0..8] of Integer;
    procedure PrintInteger(Num: Integer); begin
        Writeln(Output, Num)
    end;
begin
    Writeln ('Hello World!!!!!!!');
    Num := 123;
    PrintInteger(Num);
    Arr[2] := 234;
    PrintInteger(Arr[2])
end.
