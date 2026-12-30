program ForLoopTest(Output);
    var A, B, Temp, ForCounter : Integer;
begin
    Writeln('Countdown:');
    for ForCounter := 12 downto 0 do Writeln(ForCounter);

    A := 0;
    B := 1;
    for ForCounter := 0 to 11 do
    begin
        Temp := A;
        A    := B;
        B    := Temp + B;
    end;
    Writeln('fib(12) = ', A)
end.
