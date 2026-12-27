use v6;
use Test;

# Loops that give values, and the conditions and labels of loops.

plan 42;

# Seq.from-loop
{
    my $i = 0;
    is-deeply Seq.from-loop({ slip 'a', 'b' }, { $i++ < 2 }).List, <a b a b>,
        'a Slip of the body gives each of its elements';
    $i = 0;
    is-deeply Seq.from-loop({ $i }, { $i >= 3 }, { $i++ }, :until).List, (0, 1, 2),
        ':until runs the body while the condition is false';
    my @a = 1, 2;
    is-deeply Seq.from-loop({ $_ }, { @a.shift }, :pass-condition).List, (1, 2),
        ':pass-condition calls the body with the value of the condition';
    my $turns = 0;
    my $loop := Seq.from-loop({ ++$turns });
    is $loop.is-lazy, True, 'a loop without a condition is lazy';
    is $loop.head(2).List, (1, 2), '... and gives values on demand';
    is $turns, 2, '... running no turn more than needed';
}

# repeat -> $x
{
    my @a = 1, 2;
    is-deeply (repeat -> $x { $x } while @a.shift).List, (Mu, 1, 2),
        'a pointy block of a repeat/while loop giving values';
    @a = 0, 0, 1;
    is-deeply (repeat -> $x { $x } until @a.shift).List, (Mu, 0, 0),
        'a pointy block of a repeat/until loop giving values';
}

# A constant condition
{
    is (while 1 { last }).is-lazy, True, 'while 1 is lazy';
    is (until 0 { last }).is-lazy, True, 'until 0 is lazy';
    is (while "a" { last }).is-lazy, True, 'while "a" is lazy';
    is (repeat { last } while 1).is-lazy, True, 'repeat while 1 is lazy';
    is (do while True { last }).is-lazy, True, 'do while True is lazy';
    is (loop (; 1; ) { last }).is-lazy, True, 'loop (; 1; ) is lazy';
    is (while 0 { 1 }).is-lazy, False, 'while 0 is not';
    is (loop { last }).is-lazy, False, 'loop without a condition is not';
    is (last while 1).is-lazy, False, 'a statement modifier is not';
    is (while 1 -> $x { last }).is-lazy, False, 'a body taking the condition is not';
    my $n = 0;
    my @a = (while 1 { last if $n > 3; $n++ });
    is $n, 0, 'assigning such a loop to an array runs no turn';
    is-deeply @a.head(2).List, (0, 1), '... until its elements are read';
    is $n, 2, '... and then only as many';
}

# A primed condition is a WhateverCode, which is true.
{
    my $n = 0;
    until * == 3 { last if $n++ > 5 }
    is $n, 0, 'until * == 3 does not run';
    $n++ unless * == 3;
    is $n, 0, 'unless * == 3 does not run';
    unless *.so { $n++ }
    is $n, 0, 'unless *.so { } does not run';
    $n++ unless *;
    is $n, 0, 'unless * does not run';
    is-deeply (until * == 3 { 1 }).List, (), 'until * == 3 gives no value';
}

# Labels
{
    my @seen;
    for (L: 1; 2; 3) { @seen.push: $_ }
    is-deeply @seen, [1, 2, 3], 'a label in a semicolon list is no C-style loop';
    for 'FOO: for 1 { }; FOO: for 1 { }',
        'FOO: { 1 }; FOO: { 2 }',
        'FOO: 1; FOO: 2',
        'sub f { FOO: for 1 { }; FOO: while 0 { } }',
        'constant FOO = 1; FOO: for 1 { }',
        'FOO: for 1 { }; my class FOO { }',
        'enum E <FOO BAR>; FOO: for 1 { }' -> $code {
        throws-like $code, X::Redeclaration, symbol => 'FOO', "redeclared: $code";
    }
    lives-ok { EVAL 'FOO: for 1 { }; { FOO: for 1 { FOO: for 1 { } } }; sub f { FOO: for 1 { } }' },
        'an inner scope may use the label again';
    my @r;
    my atomicint $sum = 0;
    FOO: hyper for 1..3 -> $x { next FOO if $x == 2; $sum ⚛+= $x }
    is $sum, 4, 'next LABEL in a labeled hyper for';
    @r = (BAR: race for 1..3 -> $x { next BAR if $x == 2; $x });
    is-deeply @r.sort.List, (1, 3), 'next LABEL in a labeled race for giving values';
    @r = ();
    BAZ: lazy for 1..3 -> $x { next BAZ if $x == 2; @r.push: $x }
    is-deeply @r, [1, 3], 'next LABEL in a labeled lazy for';
    @r = ();
    QUX: hyper for 1..3 -> $x { last QUX if $x == 2; @r.push: $x }
    is-deeply @r, [1], 'last LABEL in a labeled hyper for';
}

# A label no running loop has
{
    my @r;
    try { A1: eager for 1..3 -> $x { next A1 if $x == 2; @r.push: $x } }
    is $!.^name, 'X::ControlFlow', 'next LABEL without that loop is an exception';
    is $!.message, 'labeled next without loop construct', '... naming the statement';
    is-deeply @r, [1], '... and no other loop takes it';
}
