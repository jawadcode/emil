program IfTest(Output);
    var BranchResult : Integer;

    function Branch(n : Integer) : Integer; begin
        if n < 6
            then if n < 2
                then Branch := 69
                else Branch := 21
            else Branch := 420
    end;
begin
    BranchResult := Branch(0);
    Writeln(BranchResult);
    BranchResult := Branch(5);
    Writeln(BranchResult);
    BranchResult := Branch(10);
    Writeln(BranchResult)
end.
