use Test;

# The defaults of a role mixed into a value or an object: they run in the scope of the role body and are assigned to the attribute (#26070).

plan 26;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    role R0 { my sub f { 4 }; has $.a = f }; out (5 but R0).a;
    is @out.join('~'), '4', 'role R0 { my sub f { 4 }; has $.a = f }; say (5 but R0).a';
}

{
    @out = ();
    role R1 { my sub f { 4 }; has $.a = f }; out ("k" but R1).a;
    is @out.join('~'), '4', 'role R1 { my sub f { 4 }; has $.a = f }; say ("k" but R1).a';
}

{
    @out = ();
    role R2 { my sub f { 4 }; has $.a = f }; out ([1,2] but R2).a;
    is @out.join('~'), '4', 'role R2 { my sub f { 4 }; has $.a = f }; say ([1,2] but R2).a';
}

{
    @out = ();
    role R3 { has Str(Int) $.a = 5 }; my class C3 { }; out (C3.new but R3).a.raku;
    is @out.join('~'), '"5"', 'role R3 { has Str(Int) $.a = 5 }; my class C3 { }; say (C3.new but R3).a.raku';
}

{
    @out = ();
    role R4 { has Str(Int) $.a = 5 }; out (5 but R4).a.raku;
    is @out.join('~'), '"5"', 'role R4 { has Str(Int) $.a = 5 }; say (5 but R4).a.raku';
}

{
    @out = ();
    role R5 { has Str(Int) $.a = 5 }; out ("k" but R5).a.raku;
    is @out.join('~'), '"5"', 'role R5 { has Str(Int) $.a = 5 }; say ("k" but R5).a.raku';
}

{
    @out = ();
    role R6 { has Str(Int) $.a = 5 }; my class C6 { }; my $o = C6.new; $o does R6; out $o.a.raku;
    is @out.join('~'), '"5"', 'role R6 { has Str(Int) $.a = 5 }; my class C6 { }; my $o = C6.new; $o does R6; say $o.a.raku';
}

{
    @out = ();
    role R7 { has Str(Int) $.a = 5 }; out ([1,2] but R7).a.raku;
    is @out.join('~'), '"5"', 'role R7 { has Str(Int) $.a = 5 }; say ([1,2] but R7).a.raku';
}

{
    @out = ();
    role Q8 { my $v = 1; has $.q = $v }; role R8 does Q8 { my $v = 2; has $.a = $v }; my $x = (5 but R8); out $x.q, $x.a;
    is @out.join('~'), '12', 'role Q8 { my $v = 1; has $.q = $v }; role R8 does Q8 { my $v = 2; has $.a = $v }; my $x = (5 but R8)';
}

{
    @out = ();
    role Q9 { my $v = 1; has $.q = $v }; role R9 does Q9 { my $v = 2; has $.a = $v }; my $x = ("k" but R9); out $x.q, $x.a;
    is @out.join('~'), '12', 'role Q9 { my $v = 1; has $.q = $v }; role R9 does Q9 { my $v = 2; has $.a = $v }; my $x = ("k" but R';
}

{
    @out = ();
    role Q10 { my $v = 1; has $.q = $v }; role R10 does Q10 { my $v = 2; has $.a = $v }; my $x = ([1,2] but R10); out $x.q, $x.a;
    is @out.join('~'), '12', 'role Q10 { my $v = 1; has $.q = $v }; role R10 does Q10 { my $v = 2; has $.a = $v }; my $x = ([1,2] ';
}

{
    @out = ();
    role R11 { my ($p, $q) = 1, 2; has $.a = $q; has $.b = $p }; my $x = (5 but R11); out $x.a, $x.b;
    is @out.join('~'), '21', 'role R11 { my ($p, $q) = 1, 2; has $.a = $q; has $.b = $p }; my $x = (5 but R11); say $x.a, $x.b';
}

{
    @out = ();
    role R12 { my ($p, $q) = 1, 2; has $.a = $q; has $.b = $p }; my $x = ("k" but R12); out $x.a, $x.b;
    is @out.join('~'), '21', 'role R12 { my ($p, $q) = 1, 2; has $.a = $q; has $.b = $p }; my $x = ("k" but R12); say $x.a, $x.b';
}

{
    @out = ();
    role R13 { my ($p, $q) = 1, 2; has $.a = $q; has $.b = $p }; my $x = ([1,2] but R13); out $x.a, $x.b;
    is @out.join('~'), '21', 'role R13 { my ($p, $q) = 1, 2; has $.a = $q; has $.b = $p }; my $x = ([1,2] but R13); say $x.a, $x.b';
}

{
    @out = ();
    role R14 { my $s = "x"; has Int $.a = $s }; try { 5 but R14 }; out $!.^name; out $!.message;
    is @out.join('~'), 'X::TypeCheck::Assignment~Type check failed in assignment to $!a; expected Int but got Str ("x")', 'role R14 { my $s = "x"; has Int $.a = $s }; try { 5 but R14 }; say $!.^name; say $!.message';
}

{
    @out = ();
    role R15 { my $s = "x"; has Int $.a = $s }; my class C15 { }; try { C15.new but R15 }; out $!.^name; out $!.message;
    is @out.join('~'), 'X::TypeCheck::Assignment~Type check failed in assignment to $!a; expected Int but got Str ("x")', 'role R15 { my $s = "x"; has Int $.a = $s }; my class C15 { }; try { C15.new but R15 }; say $!.^name;';
}

{
    @out = ();
    role R16 { has Int $.a = Nil }; my class C16 { }; out (5 but R16).a.raku, (C16.new but R16).a.raku;
    is @out.join('~'), 'IntInt', 'role R16 { has Int $.a = Nil }; my class C16 { }; say (5 but R16).a.raku, (C16.new but R16).a.raku';
}

{
    @out = ();
    role R17 { has $.a where * > 3 = 2 }; try { 5 but R17 }; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'role R17 { has $.a where * > 3 = 2 }; try { 5 but R17 }; say $!.^name';
}

{
    @out = ();
    role R18 { has $.a where * > 3 = 2 }; my class C18 { }; try { C18.new but R18 }; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'role R18 { has $.a where * > 3 = 2 }; my class C18 { }; try { C18.new but R18 }; say $!.^name';
}

{
    @out = ();
    role R19 { has Int() $.a = "7" }; my class C19 { }; out (5 but R19).a.raku, (C19.new but R19).a.raku;
    is @out.join('~'), '77', 'role R19 { has Int() $.a = "7" }; my class C19 { }; say (5 but R19).a.raku, (C19.new but R19).a.raku';
}

{
    @out = ();
    role R20[::T] { has T $.a = 3 }; my class C20 { }; out (5 but R20[Int]).a.raku, (C20.new but R20[Int]).a.raku; try { 5 but R20[Str] }; out $!.^name; try { C20.new but R20[Str] }; out $!.^name;
    is @out.join('~'), '33~X::TypeCheck::Assignment~X::TypeCheck::Assignment', 'role R20[::T] { has T $.a = 3 }; my class C20 { }; say (5 but R20[Int]).a.raku, (C20.new but R20[Int';
}

{
    @out = ();
    role Q21 { my ($p, $q) = 1, 2; has $.a = $q; method m { $p } }; role R21 does Q21 { }; my class C21 does R21 { }; out C21.new.a, C21.new.m; out (5 but R21).a, (5 but R21).m;
    is @out.join('~'), '21~21', 'role Q21 { my ($p, $q) = 1, 2; has $.a = $q; method m { $p } }; role R21 does Q21 { }; my class C21 ';
}

{
    @out = ();
    role R22 { my @t = 1, 2; my ($b) = 7, 8; has $.a = $b }; out (5 but R22).a;
    is @out.join('~'), '7', 'role R22 { my @t = 1, 2; my ($b) = 7, 8; has $.a = $b }; say (5 but R22).a';
}

{
    @out = ();
    role R23 { my ($c, $d); ($c, $d) = 3, 4; has $.a = $c }; out (5 but R23).a;
    is @out.join('~'), '3', 'role R23 { my ($c, $d); ($c, $d) = 3, 4; has $.a = $c }; say (5 but R23).a';
}

{
    @out = ();
    role R24 { my ($x, @r) = 1, 2, 3; has $.a = $x; has @.b = @r }; out (5 but R24).a, (5 but R24).b;
    is @out.join('~'), '1[2 3]', 'role R24 { my ($x, @r) = 1, 2, 3; has $.a = $x; has @.b = @r }; say (5 but R24).a, (5 but R24).b';
}

{
    @out = ();
    role R25 { my @s; has $.a = 1; method add($v) { @s.push($v); @s.elems } }; my $x = 5 but R25; $x.add(1); out $x.add(2);
    is @out.join('~'), '2', 'role R25 { my @s; has $.a = 1; method add($v) { @s.push($v); @s.elems } }; my $x = 5 but R25; $x.add';
}
