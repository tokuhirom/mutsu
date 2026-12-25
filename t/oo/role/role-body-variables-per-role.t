use Test;

# A role's body runs once per composing class, and the role's methods close
# over that run's variables. Two bodies composed into one class that declare
# one name each have a variable of their own (#24086).

plan 27;

{
    my role R { my $v = 1; method m { $v++ } }
    my role S { my $v = 5; method n { $v++ } }
    my class C does R does S { }
    is (C.m, C.n, C.m, C.n).join(','), '1,5,2,6', 'a scalar of two roles';

    my class D does S does R { }
    is (D.m, D.n, C.m).join(','), '1,5,3', 'each class has its own run';

    my class E is C { method k { self.m, self.n } }
    is E.k.join(','), '4,7', 'a subclass reaches the variables of its parent';

    my class F { also does R; also does S }
    is (F.m, F.n, F.m, F.n).join(','), '1,5,2,6', '`also does`';

    my $both = 0 but (R, S);
    is ($both.m, $both.n, $both.m, $both.n).join(','), '1,5,2,6', 'a mixin of both roles';

    is (await start { C.m, C.n }).join(','), '5,8', 'read on another thread';
}

{
    my role R { my $v = 1; method m { $v++ } }
    my class C does R { my $v = 5; method n { $v++ } }
    is (C.m, C.n, C.m, C.n).join(','), '1,5,2,6', 'a role and its class';

    my class D { my $v = 5; also does R; method n { $v++ } }
    is (D.m, D.n, D.m, D.n).join(','), '1,5,2,6', 'a class that declares it above `also does`';

    my class E { also does R; my $v = 5; method n { $v++ } }
    is (E.m, E.n, E.m, E.n).join(','), '1,5,2,6', 'a class that declares it below `also does`';

    my role S does R { my $v = 5; method n { $v++ } }
    my class F does S { }
    is (F.m, F.n, F.m, F.n).join(','), '1,5,2,6', 'a role and the role it does';
    is (S.m, S.n, S.m, S.n).join(','), '1,5,2,6', 'the same, on the punned role';
}

{
    my role R { my @v = 1, 2; method m { @v.push(3); @v.join('-') } }
    my role S { my @v = 5; method n { @v.push(4); @v.join('-') } }
    my class C does R does S { }
    is (C.m, C.n, C.m, C.n).join(','), '1-2-3,5-4,1-2-3-3,5-4-4', 'an array';
}

{
    my role R { my %v = a => 1; method m { %v<b>++; %v.keys.sort.join } }
    my role S { my %v = c => 1; method n { %v<d>++; %v.keys.sort.join } }
    my class C does R does S { }
    is (C.m, C.n).join(','), 'ab,cd', 'a hash';
}

{
    my role R { my constant V = 1; method m { V } }
    my role S { my constant V = 5; method n { V } }
    my class C does R does S { }
    is (C.m, C.n).join(','), '1,5', 'a constant';
}

{
    my role R { my &v = { 1 }; method m { v() } }
    my role S { my &v = { 5 }; method n { v() } }
    my class C does R does S { }
    is (C.m, C.n).join(','), '1,5', 'a routine variable';
}

{
    my role R { my $v = 1; has $.x = $v + 1 }
    my role S { my $v = 5; has $.y = $v + 1 }
    my class C does R does S { }
    is (C.new.x, C.new.y).join(','), '2,6', 'the default of an attribute';
}

{
    my role R { my $v = 1; method m { state $s = $v; $s++ } }
    my role S { my $v = 5; method n { state $s = $v; $s++ } }
    my class C does R does S { }
    is (C.m, C.n, C.m, C.n).join(','), '1,5,2,6', 'the start value of a state variable';
}

{
    my role R { my $v = 1; method m { (1..3).map({ $v += $_ }).join('-') } }
    my role S { my $v = 5; method n { (1..3).map({ $v += $_ }).join('-') } }
    my class C does R does S { }
    is (C.m, C.n).join(','), '2-4-7,6-8-11', 'a closure of the method';
}

{
    my role R { my $v = 1; method m { -> { $v++ } } }
    my role S { my $v = 5; method n { -> { $v++ } } }
    my class C does R does S { }
    my ($a, $b) = C.m, C.n;
    is ($a(), $b(), $a(), $b()).join(','), '1,5,2,6', 'a closure that outlives the call';
}

{
    my role R { my $v = 1; method m { EVAL q[$v++] } }
    my role S { my $v = 5; method n { EVAL q[$v++] } }
    my class C does R does S { }
    is (C.m, C.n, C.m, C.n).join(','), '1,5,2,6', 'an EVAL in the method';
}

{
    my role R { my $v = 1; sub f { $v++ }; method m { f() } }
    my role S { my $v = 5; sub f { $v++ }; method n { f() } }
    my class C does R does S { }
    is (C.m, C.n, C.m, C.n).join(','), '1,5,2,6', 'a sub of the body';
}

{
    my role R[$t] { my $v = $t; method m { $v++ } }
    my role S[$t] { my $v = $t * 2; method n { $v++ ~ $t } }
    my class C does R[1] does S[5] { }
    is (C.m, C.n, C.m, C.n).join(','), '1,105,2,115', 'parametric roles';
}

{
    my role R { my Int $v = 1; method m { $v = 'a' } }
    my role S { my Str $v = 'b'; method n { $v = 'c'; $v } }
    my class C does R does S { }
    is C.n, 'c', 'each variable keeps its type';
    throws-like { C.m }, X::TypeCheck::Assignment, 'and refuses another';
}

{
    my @log;
    my role R { my $v = 1; submethod BUILD { @log.push: $v++ } }
    my role S { my $v = 5; submethod TWEAK { @log.push: $v++ } }
    my class C does R does S { }
    C.new;
    C.new;
    is @log.join(','), '1,5,2,6', 'BUILD and TWEAK';
}

{
    my role R { my $v = 1; multi method m(Int $) { $v++ }; multi method m(Str $) { $v } }
    my role S { my $v = 5; method n { $v++ } }
    my class C does R does S { }
    is (C.m(1), C.n, C.m('a'), C.n).join(','), '1,5,2,6', 'multi methods';
}

{
    my role R { my $v = 1; method m { $v++ } }
    my role S { my $v = 5; method n { $v++ } }
    my class C does R does S { }
    my $c = C.new;
    for ^300 { $c.m; $c.n }
    is ($c.m, $c.n).join(','), '301,305', 'in a hot loop';
}
