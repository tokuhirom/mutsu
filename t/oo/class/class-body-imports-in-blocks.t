# What a `use` or a declaration binds in a class body, or in a block of one, is
# what the body's methods see (#26165).
use lib 't/lib';
use Test;

plan 32;

my $n = "prog";
constant K = 1;
sub peek { 9 }
sub near { 9 }

{
    class A1 { use BodyImportTags; method m { $n, K, peek } }
    is-deeply A1.m, (1, 33, 1), 'tagged exports in a class body';
    class A2 { { use BodyImportTags; method m { $n, K, peek } } }
    is-deeply A2.m, (1, 33, 1), '... in a block of one';
    class A3 { if 1 { use BodyImportTags; method m { peek() }; method r { &peek } } }
    is A3.m, 1, '... in an if';
    is A3.r.(), 1, '... as a code object';
    role R1 { { use BodyImportTags; method m { $n, K, peek } } }
    class A4 does R1 { }
    is-deeply A4.m, (1, 33, 1), '... in a block of a role';
}
{
    class B1 { use BodyImportHook; method m { $n, HK } }
    is-deeply B1.m, (21, 22), 'an EXPORT hook in a class body';
    class B2 { { use BodyImportHook; method m { $n, HK } } }
    is-deeply B2.m, (21, 22), '... in a block of one';
    class B3 { { use BodyImportHook; my $z = HK; method m { $z, { HK }() } } }
    is-deeply B3.m, (22, 22), '... read by a closure of the method';
    role R2 { { use BodyImportHook; method m { $n, HK } } }
    class B4 does R2 { }
    is-deeply B4.m, (21, 22), '... in a block of a role';
    module B5 { use BodyImportHook; our sub m { $n, HK } }
    is-deeply B5::m(), (21, 22), '... in a module';
}
is $n, 'prog', "the program's variable is untouched";
is K, 1, "... and its constant";
is peek(), 9, "... and its sub";
{
    class C1 { { my constant K = 5; method m { K }; method n { { K }() } } }
    is-deeply (C1.m, C1.n), (5, 5), 'a constant of a block';
    class C2 { { my constant K = 5; { my constant K = 6; method m { K } }; method n { K } } }
    is-deeply (C2.m, C2.n), (6, 5), '... and one of a block in it';
    class C3 { { { my constant K = 5; }; method m { K } } }
    is C3.m, 1, '... which ends with its block';
    class C4 { { my \K = 33; method m { K } } }
    is C4.m, 33, 'a sigilless variable of a block';
    class C5 { { my sub near { 1 }; method m { near() } } }
    is C5.m, 1, 'a sub of a block';
    class C6 { { my &near := { 1 }; method m { near() ~ near } } }
    is C6.m, '11', 'a bound code variable of a block';
    role R3 { { my sub h { 7 }; my &k = { 8 }; method m { h, k() } } }
    class C7 does R3 { }
    is-deeply C7.m, (7, 8), 'the routines of a block of a role';
    class C8 { { my &near = { 1 }; method m { my &near = { 3 }; near() }; method n { sub near { 4 }; near } } }
    is-deeply (C8.m, C8.n), (3, 4), "the method's own routines are nearer";
    class C9 { { my constant K = 5; method m { EVAL 'K' } } }
    is C9.m, 5, 'an EVAL in the method';
    class D1 { my constant K = 33; has $.a = K; method m($x = K) { -> { $x ~ K }() } }
    is D1.m, '3333', 'a constant of the class body';
    is D1.new.a, 33, '... in the default of an attribute';
    class D2 { method a { my constant K = 5; method m { K } } }
    D2.a;
    is D2.m, 5, 'a constant of a method around the method';
    grammar G1 { { constant Q = 'a'; token TOP { $(Q) } } }
    is ~G1.parse('a'), 'a', 'a constant of a block of a grammar';
}

# The same when the class itself stands in a block, where the program's own
# variables of those names are captured too.
{
    class E1 { { my $n = 1; method m { $n++; $n } } }
    is E1.m, 2, 'a variable of a block, the class in a block';
    class E2 { { my sub near { 1 }; method m { near() } } }
    is E2.m, 1, '... a sub';
    class E3 { { constant K = 5; method m { K } } }
    is E3.m, 5, '... a constant';
    class E4 { { use BodyImportTags; method m { $n, K, peek } } }
    is-deeply E4.m, (1, 33, 1), '... an import';
    class E5 { { my $q = 1; method m { $n ~= '!'; $q } } }
    is E5.m, 1, '... beside a write to the variable of the program';
    is $n, 'prog!', '... which arrives there';
}
