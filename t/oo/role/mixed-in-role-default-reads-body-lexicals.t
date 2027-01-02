use Test;

# The default of an attribute of a role that is mixed into an object reads the lexicals of the role's body, as it was run for that object's type.

plan 28;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    role B0[$n] { my $v = $n; has $.a = $v }; my $x = 5 but B0[7]; my $y = 6 but B0[8]; out $x.a, $y.a;
    is @out.join('~'), '78', 'role B0[$n] { my $v = $n; has $.a = $v }; my $x = 5 but B0[7]; my $y = 6 but B0[8]; say $x.a, $y.a';
}

{
    @out = ();
    role B1[$n] { { has $.a = $n } }; my $x = 5 but B1[7]; my $y = 6 but B1[8]; out $x.a, $y.a;
    is @out.join('~'), '78', 'role B1[$n] { { has $.a = $n } }; my $x = 5 but B1[7]; my $y = 6 but B1[8]; say $x.a, $y.a';
}

{
    @out = ();
    role B2 { my $v = 3; has $.a = $v }; my class C2 { }; my $x = C2.new; $x does B2; out $x.a;
    is @out.join('~'), '3', 'role B2 { my $v = 3; has $.a = $v }; my class C2 { }; my $x = C2.new; $x does B2; say $x.a';
}

{
    @out = ();
    role B3 { { has $.a = 3 } }; my class C3 { }; my $x = C3.new; $x does B3; out $x.a;
    is @out.join('~'), '3', 'role B3 { { has $.a = 3 } }; my class C3 { }; my $x = C3.new; $x does B3; say $x.a';
}

{
    @out = ();
    role B4 { { my $v = 3; has $.a = $v } }; my class C4 { }; my $x = C4.new but B4; out $x.a;
    is @out.join('~'), '3', 'role B4 { { my $v = 3; has $.a = $v } }; my class C4 { }; my $x = C4.new but B4; say $x.a';
}

{
    @out = ();
    role B5 { { my $v = 3; has $.a = $v } }; my class C5 { }; my $x = C5.new but B5; $x = C5.new but B5; out $x.a;
    is @out.join('~'), '3', 'role B5 { { my $v = 3; has $.a = $v } }; my class C5 { }; my $x = C5.new but B5; $x = C5.new but B5;';
}

{
    @out = ();
    role B6 { { my $v = 3; has $.a = $v } }; my $x = 5; $x does B6; out $x.a;
    is @out.join('~'), '3', 'role B6 { { my $v = 3; has $.a = $v } }; my $x = 5; $x does B6; say $x.a';
}

{
    @out = ();
    role B7[$n] { my $v = $n; has $.a = $v }; my class C7 { }; my $x = C7.new but B7[7]; my $y = C7.new but B7[8]; out $x.a, $y.a;
    is @out.join('~'), '78', 'role B7[$n] { my $v = $n; has $.a = $v }; my class C7 { }; my $x = C7.new but B7[7]; my $y = C7.new ';
}

{
    @out = ();
    role B8[$n] { { my $v = $n; has $.a = $v } }; my class C8 { }; my $x = C8.new but B8[7]; my $y = C8.new but B8[8]; out $x.a, $y.a;
    is @out.join('~'), '78', 'role B8[$n] { { my $v = $n; has $.a = $v } }; my class C8 { }; my $x = C8.new but B8[7]; my $y = C8.';
}

{
    @out = ();
    my $v = 9; role B9 { has $.a = $v }; my class C9 { }; out (C9.new but B9).a;
    is @out.join('~'), '9', 'my $v = 9; role B9 { has $.a = $v }; my class C9 { }; say (C9.new but B9).a';
}

{
    @out = ();
    my $v = 9; role B10 { has $.a = $v++ }; my class C10 { }; out (C10.new but B10).a, (C10.new but B10).a, $v;
    is @out.join('~'), '91011', 'my $v = 9; role B10 { has $.a = $v++ }; my class C10 { }; say (C10.new but B10).a, (C10.new but B10)';
}

{
    @out = ();
    my $v = 9; sub f($v) { role B11 { has $.a = $v }; my class C11 { }; (C11.new but B11).a }; out f(4), f(5);
    is @out.join('~'), '45', 'my $v = 9; sub f($v) { role B11 { has $.a = $v }; my class C11 { }; (C11.new but B11).a }; say f(4),';
}

{
    @out = ();
    role A12 { my $v = 1; has $.a = $v }; role B12 { my $v = 2; has $.b = $v }; my class C12 { my $v = 3; has $.c = $v }; my $x = C12.new but A12; $x = $x but B12; out $x.a, $x.b, $x.c;
    is @out.join('~'), '123', 'role A12 { my $v = 1; has $.a = $v }; role B12 { my $v = 2; has $.b = $v }; my class C12 { my $v = 3';
}

{
    @out = ();
    role A13 { my $v = 1; has $.a = $v }; role B13 does A13 { my $v = 2; has $.b = $v }; my class C13 { my $v = 3; has $.c = $v }; my $x = C13.new but B13; out $x.a, $x.b, $x.c;
    is @out.join('~'), '123', 'role A13 { my $v = 1; has $.a = $v }; role B13 does A13 { my $v = 2; has $.b = $v }; my class C13 { ';
}

{
    @out = ();
    role A14 { my $v = 1; has $.a = $v }; role B14 { my $v = 2; has $.b = $v }; my class C14 { }; my $x = C14.new but (A14, B14); out $x.a, $x.b;
    is @out.join('~'), '12', 'role A14 { my $v = 1; has $.a = $v }; role B14 { my $v = 2; has $.b = $v }; my class C14 { }; my $x ';
}

{
    @out = ();
    role A15 { my $v = 1; has $.a = $v; has $.b = $!a + $v }; my class C15 { has $.a = 5 }; my $x = C15.new but A15; out $x.a, $x.b;
    is @out.join('~'), '12', 'role A15 { my $v = 1; has $.a = $v; has $.b = $!a + $v }; my class C15 { has $.a = 5 }; my $x = C15.';
}

{
    @out = ();
    role A16 { my class I16 { }; my enum E16 <p q>; has $.a = I16.^name; has $.b = q }; class C16 { }; my $x = C16.new but A16; out $x.a, $x.b;
    is @out.join('~'), 'A16::I16q', 'role A16 { my class I16 { }; my enum E16 <p q>; has $.a = I16.^name; has $.b = q }; class C16 { }; m';
}

{
    @out = ();
    role A17 { my @v = 1,2; has @.a = @v }; my class C17 { }; my $x = C17.new but A17; $x.a.push(3); out $x.a, (C17.new but A17).a;
    is @out.join('~'), '[1 2 3][1 2]', 'role A17 { my @v = 1,2; has @.a = @v }; my class C17 { }; my $x = C17.new but A17; $x.a.push(3); say';
}

{
    @out = ();
    role A18 { my sub f { 4 }; has $.a = f }; my class C18 { }; out (C18.new but A18).a;
    is @out.join('~'), '4', 'role A18 { my sub f { 4 }; has $.a = f }; my class C18 { }; say (C18.new but A18).a';
}

{
    @out = ();
    my class C19 { }; my $x = C19.new but role { my $v = 4; has $.a = $v }; out $x.a;
    is @out.join('~'), '4', 'my class C19 { }; my $x = C19.new but role { my $v = 4; has $.a = $v }; say $x.a';
}

{
    @out = ();
    role A20 { my $v = 1; has $.a = $v }; role B20 { my $v = 2; has $.b = $v }; my class C20 does A20 does B20 { }; my $x = C20.new; out $x.a, $x.b;
    is @out.join('~'), '12', 'role A20 { my $v = 1; has $.a = $v }; role B20 { my $v = 2; has $.b = $v }; my class C20 does A20 do';
}

{
    @out = ();
    role A21 { my $v = 1; has $.a = $v }; role B21 does A21 { my $v = 2; has $.b = $v }; my class C21 does B21 { }; my $x = C21.new; out $x.a, $x.b;
    is @out.join('~'), '12', 'role A21 { my $v = 1; has $.a = $v }; role B21 does A21 { my $v = 2; has $.b = $v }; my class C21 do';
}

{
    @out = ();
    role A22 { my @v = 1,2; has @.a = @v }; my class C22 does A22 { }; my $x = C22.new; $x.a.push(3); out $x.a, C22.new.a;
    is @out.join('~'), '[1 2 3][1 2]', 'role A22 { my @v = 1,2; has @.a = @v }; my class C22 does A22 { }; my $x = C22.new; $x.a.push(3); sa';
}

{
    @out = ();
    role A23 { my sub f { 4 }; has $.a = f }; my class C23 does A23 { }; out C23.new.a;
    is @out.join('~'), '4', 'role A23 { my sub f { 4 }; has $.a = f }; my class C23 does A23 { }; say C23.new.a';
}

{
    @out = ();
    role A24 { my @v = 1,2; has @.a = @v }; my $x = 5 but A24; $x.a.push(3); out $x.a, (5 but A24).a;
    is @out.join('~'), '[1 2 3][1 2]', 'role A24 { my @v = 1,2; has @.a = @v }; my $x = 5 but A24; $x.a.push(3); say $x.a, (5 but A24).a';
}

{
    @out = ();
    role A25 { my sub f { 4 }; method m { f } }; my class C25 { }; out (C25.new but A25).m;
    is @out.join('~'), '4', 'role A25 { my sub f { 4 }; method m { f } }; my class C25 { }; say (C25.new but A25).m';
}

{
    @out = ();
    role A26 { has @.a = 1,2 }; my class C26 { }; my $x = C26.new but A26; $x.a.push(3); out $x.a, (C26.new but A26).a;
    is @out.join('~'), '[1 2 3][1 2]', 'role A26 { has @.a = 1,2 }; my class C26 { }; my $x = C26.new but A26; $x.a.push(3); say $x.a, (C26.';
}

{
    @out = ();
    role B27[$n] { { my $v = $n; has $.a = $v } }; my $x = 5 but B27[7]; my $y = 6 but B27[8]; out $x.a, $y.a;
    is @out.join('~'), '78', 'role B27[$n] { { my $v = $n; has $.a = $v } }; my $x = 5 but B27[7]; my $y = 6 but B27[8]; say $x.a,';
}
