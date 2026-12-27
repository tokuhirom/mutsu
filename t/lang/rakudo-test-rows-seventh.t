use v6;
use Test;

# The rows that were left of rakudo's own tests (#25063).

plan 30;

# How often an undefined operand beside a junction warns.
sub warnings(&code) {
    my $count = 0;
    {
        code();
        CONTROL { when CX::Warn { $count++; .resume } }
    }
    $count
}
{
    my $u;
    is warnings({ so any("a", "b") eq $u }), 2, 'eq warns for each eigenstate';
    is warnings({ so $u lt all("a", "b", "c") }), 3, 'so does lt';
    is warnings({ so all("a", "b") ~ $u }), 1, 'a concatenation warns once';
}

throws-like 'my class C { }; say ::?CLASS', X::NoSuchSymbol,
    message => "No such symbol '::?CLASS'", '::?CLASS outside a class';
throws-like 'say ::?ROLE', X::NoSuchSymbol,
    message => "No such symbol '::?ROLE'", '::?ROLE outside a role';
throws-like 'say $?CLASS', X::Undeclared, '$?CLASS is still a variable';

# `will begin` on a declaration that is a term.
{
    my @seen;
    is (my $v will begin { $_ = 7 } = 5), 5, 'the initializer is assigned in the term';
    is $v, 5, 'and stays';
    is (my $w will begin { $_ = 7 }), 7, 'without one the phaser sets the variable';
    is $w, 7, 'which keeps the value';
}

# A type object of the unit that a parameter never takes.
for (
    'my role R { }; sub g(Int $x) { }; sub f { g(R) }', 'a role',
    'my enum E <a b>; sub g(Str $x) { }; sub f { g(E) }', 'an enum',
    'my class C is Int { }; sub g(Str $x) { }; sub f { g(C) }', 'a class with a parent',
    'my role R { }; my class C does R { }; sub g(Int $x) { }; sub f { g(C) }', 'a class with a role',
    'my class P { }; my class C is P { }; sub g(Int $x) { }; sub f { g(C) }', 'a class of a class',
    'my grammar G { }; sub g(Int $x) { }; sub f { g(G) }', 'a grammar',
) -> $program, $what {
    throws-like $program, X::TypeCheck::Argument, "$what is refuted at compile time";
}
for (
    'my enum E <a b>; sub g(Int $x) { }; sub f { g(E) }; 1', 'an enum where an Int goes',
    'my class C is Int { }; sub g(Cool $x) { }; sub f { g(C) }; 1', 'a class where an ancestor goes',
    'my role R { }; my class C does R { }; sub g(R $x) { }; sub f { g(C) }; 1', 'a class where its role goes',
) -> $program, $what {
    lives-ok { EVAL $program }, $what;
}

# Redispatch in a routine called as `$x.$code`.
{
    my $m = method { nextsame };
    is-deeply 5.$m, Nil, 'nextsame in a nameless method';
    my $c = method { callsame; 7 };
    is 5.$c, 7, 'callsame goes on';
    my $s = sub ($x) { callsame.raku ~ $x };
    is 5.$s, 'Nil5', 'a sub too';
    my $l = method { lastcall };
    ok 5.$l, 'lastcall answers True';
    try $m(5);
    isa-ok $!, X::NoDispatcher, 'called as a function it has no dispatcher';
    my $inner = sub { callsame; 3 };
    my $outer = method { $inner() };
    is 5.$outer, 3, 'a routine it calls finds the dispatcher';
}

# `**` is no position of a list of positions.
{
    my @a = <a b c>;
    throws-like { @a[(**, 1)].raku }, X::Multi::NoMatch, message => /'Int(HyperWhatever:D: )'/, '** in a list';
    is-deeply @a[**].List, <a b c>, '** alone is a subscript';
}

# An assignment inside an expression is a touch of the variable a BEGIN filled.
{
    my $v; BEGIN { $v = 7 }
    my $k = ($v = 5);
    is $v, 5, 'an assignment in an initializer stays';
    my @v; BEGIN { @v = 7 }
    my $l = (@v = 5, 6);
    is @v, (5, 6), 'so does one to an array';
    my $w; BEGIN { $w = 7 }
    if ($w = 4) { is $w, 4, 'and one in a condition' }
}
