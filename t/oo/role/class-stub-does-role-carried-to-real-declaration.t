use Test;

plan 6;

# A class stub's `does` roles compose with the real declaration (#21790).

{
    role R1 { ... }
    class C1 does R1 { ... }
    role R1 { method m { 42 } }
    class C1 { }
    is C1.new.m, 42, 'stub class does a stub role: the method comes with the real body';
    ok C1 ~~ R1, 'the real class does the role';
}

{
    role R2 { method m { 'r2' } }
    class C2 does R2 { ... }
    class C2 { }
    is C2.new.m, 'r2', 'stub class does a declared role';
    ok C2 ~~ R2, 'the real class does the declared role';
}

{
    role R3 { method a { 'a' } }
    role R4 { method b { 'b' } }
    class C3 does R3 { ... }
    class C3 does R4 { }
    is C3.new.a ~ C3.new.b, 'ab', 'the real declaration adds its own roles to the stub ones';
}

{
    role R5 { method m { 'r5' } }
    class C5 does R5 { ... }
    class C5 does R5 { }
    is C5.new.m, 'r5', 'a role named on both the stub and the real body composes once';
}
