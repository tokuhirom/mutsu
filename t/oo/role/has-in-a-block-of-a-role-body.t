use Test;

# An attribute declared in a block of a role or class body: the type has it, and its default reads the variables of the block and the other attributes.

plan 30;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    role B0 { { my $v = 3; has $.a = $v } }; out B0.new.a;
    is @out.join('~'), '3', 'role B0 { { my $v = 3; has $.a = $v } }; say B0.new.a';
}

{
    @out = ();
    role B1 { { has $.a = 4 } }; out B1.new.a; my class C1 does B1 { }; out C1.new.a, C1.new(a=>5).a;
    is @out.join('~'), '4~45', 'role B1 { { has $.a = 4 } }; say B1.new.a; my class C1 does B1 { }; say C1.new.a, C1.new(a=>5).a';
}

{
    @out = ();
    role B2 { { has $.a is rw = 4; method m { $!a } } }; my class C2 does B2 { }; out C2.new.m;
    is @out.join('~'), '4', 'role B2 { { has $.a is rw = 4; method m { $!a } } }; my class C2 does B2 { }; say C2.new.m';
}

{
    @out = ();
    role B3 { if True { has $.a = 4 } }; my class C3 does B3 { }; out C3.new.a;
    is @out.join('~'), '4', 'role B3 { if True { has $.a = 4 } }; my class C3 does B3 { }; say C3.new.a';
}

{
    @out = ();
    role B4 { { my $v = 3; has $.a = $v; has @.b = $v, 4 } }; my class C4 does B4 { }; out C4.new.a, C4.new.b;
    is @out.join('~'), '3[3 4]', 'role B4 { { my $v = 3; has $.a = $v; has @.b = $v, 4 } }; my class C4 does B4 { }; say C4.new.a, C4.';
}

{
    @out = ();
    role B5[$n] { { has $.a = $n } }; my class C5 does B5[7] { }; out C5.new.a;
    is @out.join('~'), '7', 'role B5[$n] { { has $.a = $n } }; my class C5 does B5[7] { }; say C5.new.a';
}

{
    @out = ();
    role B6 { { { has $.a = 4 } } }; my class C6 does B6 { }; out C6.new.a;
    is @out.join('~'), '4', 'role B6 { { { has $.a = 4 } } }; my class C6 does B6 { }; say C6.new.a';
}

{
    @out = ();
    my class B7 { has $.z = 1; { has $.a = $!z + 1 } }; out B7.new.a, B7.new(z=>5).a;
    is @out.join('~'), '26', 'my class B7 { has $.z = 1; { has $.a = $!z + 1 } }; say B7.new.a, B7.new(z=>5).a';
}

{
    @out = ();
    my class B8 { has $.z = 1; { my $v = 3; has $.a = $v + $!z } }; out B8.new.a, B8.new(z=>5).a;
    is @out.join('~'), '48', 'my class B8 { has $.z = 1; { my $v = 3; has $.a = $v + $!z } }; say B8.new.a, B8.new(z=>5).a';
}

{
    @out = ();
    role B9 { { my $v = 3; has $.a = $v } }; my $x = 5 but B9; out $x.a;
    is @out.join('~'), '3', 'role B9 { { my $v = 3; has $.a = $v } }; my $x = 5 but B9; say $x.a';
}

{
    @out = ();
    role B10[$n] { { my $v = $n; has $.a = $v } }; my class C10 does B10[7] { }; my class D10 does B10[8] { }; out C10.new.a, D10.new.a, C10.new.a;
    is @out.join('~'), '787', 'role B10[$n] { { my $v = $n; has $.a = $v } }; my class C10 does B10[7] { }; my class D10 does B10[8';
}

{
    @out = ();
    role A11 { { my $v = 3; has $.a = $v } }; role B11 does A11 { }; my class C11 does B11 { }; out C11.new.a;
    is @out.join('~'), '3', 'role A11 { { my $v = 3; has $.a = $v } }; role B11 does A11 { }; my class C11 does B11 { }; say C11.';
}

{
    @out = ();
    role A12 { { my $v = 3; has $.a = $v } }; role B12 does A12 { { my $w = 4; has $.b = $w } }; my class C12 does B12 { has $.c = 5 }; my $c = C12.new; out $c.a, $c.b, $c.c;
    is @out.join('~'), '345', 'role A12 { { my $v = 3; has $.a = $v } }; role B12 does A12 { { my $w = 4; has $.b = $w } }; my clas';
}

{
    @out = ();
    role A13 { { my $v = 3; has $.a = $v } }; my class C13 { also does A13; has $.c = 5 }; my $c = C13.new; out $c.a, $c.c;
    is @out.join('~'), '35', 'role A13 { { my $v = 3; has $.a = $v } }; my class C13 { also does A13; has $.c = 5 }; my $c = C13.n';
}

{
    @out = ();
    role A14 { method m { has $!g = 3; $!g } }; my class C14 does A14 { }; out C14.new.m;
    is @out.join('~'), '3', 'role A14 { method m { has $!g = 3; $!g } }; my class C14 does A14 { }; say C14.new.m';
}

{
    @out = ();
    role A15 { sub f { has $.g = 3; 1 }; method m { f() } }; my class C15 does A15 { }; out C15.new.g, C15.new.m;
    is @out.join('~'), '31', 'role A15 { sub f { has $.g = 3; 1 }; method m { f() } }; my class C15 does A15 { }; say C15.new.g, C';
}

{
    @out = ();
    role A16 { my $v = 2; { has $.a = $v } }; my class C16 does A16 { }; out C16.new.a;
    is @out.join('~'), '2', 'role A16 { my $v = 2; { has $.a = $v } }; my class C16 does A16 { }; say C16.new.a';
}

{
    @out = ();
    role A17 { has $.z = 1; { has $.a = $!z + 1 } }; my class C17 does A17 { }; out C17.new.a, C17.new(z=>5).a;
    is @out.join('~'), '26', 'role A17 { has $.z = 1; { has $.a = $!z + 1 } }; my class C17 does A17 { }; say C17.new.a, C17.new(z';
}

{
    @out = ();
    role A19 { { has Int $.a } }; my class C19 does A19 { }; out C19.new.a; try C19.new(a=>"x"); out $!.^name;
    is @out.join('~'), '(Int)~X::TypeCheck::Assignment', 'role A19 { { has Int $.a } }; my class C19 does A19 { }; say C19.new.a; try C19.new(a=>"x"); say $!.';
}

{
    @out = ();
    role A20 { { has $.a is required } }; my class C20 does A20 { }; try C20.new; out $!.^name;
    is @out.join('~'), 'X::Attribute::Required', 'role A20 { { has $.a is required } }; my class C20 does A20 { }; try C20.new; say $!.^name';
}

{
    @out = ();
    role A21 { { has @.a = 1,2; has %.h = a=>1 } }; my class C21 does A21 { }; out C21.new.a, C21.new.h;
    is @out.join('~'), '[1 2]{a => 1}', 'role A21 { { has @.a = 1,2; has %.h = a=>1 } }; my class C21 does A21 { }; say C21.new.a, C21.new.h';
}

{
    @out = ();
    role A22 { { has $.a = 1 } }; out A22.^attributes.elems; my class C22 does A22 { }; out C22.^attributes.map(*.name);
    is @out.join('~'), '1~($!a)', 'role A22 { { has $.a = 1 } }; say A22.^attributes.elems; my class C22 does A22 { }; say C22.^attribu';
}

{
    @out = ();
    role A23 { { has $.a = 1 }; has $.b = 2 }; my class C23 does A23 { }; out C23.^attributes.map(*.name); out C23.new.raku;
    is @out.join('~'), '($!a $!b)~C23.new(a => 1, b => 2)', 'role A23 { { has $.a = 1 }; has $.b = 2 }; my class C23 does A23 { }; say C23.^attributes.map(*.name';
}

{
    @out = ();
    role A24 { if 0 { has $.a = 4 } }; my class C24 does A24 { }; out C24.new.a;
    is @out.join('~'), '4', 'role A24 { if 0 { has $.a = 4 } }; my class C24 does A24 { }; say C24.new.a';
}

{
    @out = ();
    role A25 { for 1..3 { has $.a = $_ } }; my class C25 does A25 { }; out C25.new.a;
    is @out.join('~'), '(Any)', 'role A25 { for 1..3 { has $.a = $_ } }; my class C25 does A25 { }; say C25.new.a';
}

{
    @out = ();
    my class A26 { { has $.z = 1; has $.a = self.z + 1 } }; out A26.new.a;
    is @out.join('~'), '2', 'my class A26 { { has $.z = 1; has $.a = self.z + 1 } }; say A26.new.a';
}

{
    @out = ();
    my class A27 { has @.z = 1,2; { has $.a = @!z.elems } }; out A27.new.a;
    is @out.join('~'), '2', 'my class A27 { has @.z = 1,2; { has $.a = @!z.elems } }; say A27.new.a';
}

{
    @out = ();
    my class A28 { has $.z = 1; if True { has $.a = $!z + 1 } }; out A28.new.a;
    is @out.join('~'), '2', 'my class A28 { has $.z = 1; if True { has $.a = $!z + 1 } }; say A28.new.a';
}

{
    @out = ();
    role A30 { my class I30 { { has $.q = 3 } }; method m { I30.new.q } }; class C30 does A30 { }; out C30.new.m;
    is @out.join('~'), '3', 'role A30 { my class I30 { { has $.q = 3 } }; method m { I30.new.q } }; class C30 does A30 { }; say C';
}

{
    @out = ();
    role B32 { { my $v = 3; has $.a = $v } }; my class C32 does B32 { }; my $x = 5 but B32; out $x.a, C32.new.a, B32.new.a;
    is @out.join('~'), '333', 'role B32 { { my $v = 3; has $.a = $v } }; my class C32 does B32 { }; my $x = 5 but B32; say $x.a, C3';
}
