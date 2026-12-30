program ForLoopTest(Output);
    const N = 12;
    var A, B, Temp, ForCounter : Integer;
begin
    Writeln('Countdown:');
    for ForCounter := N downto 0 do Writeln(ForCounter);

    A := 0;
    B := 1;
    for ForCounter := 0 to N - 1 do
    begin
        Temp := A;
        A    := B;
        B    := Temp + B;
    end;
    Writeln('fib(', N, ') = ', A)
end.
