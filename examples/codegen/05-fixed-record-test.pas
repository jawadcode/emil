program RecordsTest(Output);
    type Vec3 = record
        X, Y, Z : Integer
    end;
    var A, B, C : Vec3;

    procedure Vec3Print(Name : Char; V : Vec3); begin
        Writeln(Name, ' = ', '(', V.X, ', ' , V.Y, ', ', V.Z, ')')
    end;

    procedure Vec3Add(A, B : Vec3; var C : Vec3);
        const PI = 3.14;
    begin
        c.X := A.X + B.X;
        c.Y := A.Y + B.Y;
        c.Z := A.Z + B.Z;
    end;
begin
    A.X := 1; A.Y := 2; A.Z := 3;
    Vec3Print('A', A);

    B.X := 3; B.Y := 2; B.Z := 1;
    Vec3Print('B', B);

    Vec3Add(A, B, C);
    Vec3Print('C', C)
end.
