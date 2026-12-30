program RepeatUntilTest(Output);

    var Counter : Integer;
begin
    (* Very lazy test lol *)
    repeat
        Writeln('Counter = ', Counter);
        Counter := Counter + 1
    until Counter > 20
end.
