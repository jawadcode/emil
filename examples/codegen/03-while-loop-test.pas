program WhileLoopTest(Output);
    var Counter, Y : Integer;
begin
    Counter := 24;
    Y := 0;

    while Counter > 0 do
    begin
        Counter := Counter - 1;
        Y := Y + Counter
    end;

    Writeln('The 23rd triangular number is: ', Y);
end.
