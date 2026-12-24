use Test;

# `also hides`, `also` with several traits, `also is` in a `unit module`, and
# an `is NAME(ARG)` nobody handles (#23614). Checked against rakudo 2026.11.

plan 22;

{
    my class P { method m { 'P' } }
    my class C { also hides P; method m { nextsame } }
    is C.^mro[1].^name, 'P', 'also hides: the hidden type is a parent';
    is-deeply C.m, Nil, '... that redispatch skips';
    my $c = class { also hides Int };
    ok $c ~~ Int, '... in an anonymous class';
}

{
    my class A { }
    my class B { }
    my role R { method r { 5 } }
    my class C { also is A is B }
    is C.^mro[1, 2].map(*.^name).join(' '), 'A B', 'one also with two parents';
    my class D { also hides A; also is B }
    is D.^mro[1, 2].map(*.^name).join(' '), 'A B', 'the parents keep their source order';
    my class E { also is A does R }
    is E.r, 5, 'also is A does R composes the role';
    ok E ~~ A, '... and has the parent';
}

{
    my role H { also hides Int; method x { 7 } }
    is H.new.x, 7, 'also hides in a role';
    my grammar G { also hides Grammar; token TOP { a } }
    ok G.parse('a'), 'also hides in a grammar';
}

{
    my $tree = 'class C { also hides Int }'.AST;
    ok $tree.raku.contains('RakuAST::Trait::Hides'), 'the tree keeps the trait';
    ok $tree.DEPARSE.contains('also hides Int'), '... and so does its source';
    is EVAL('class HidesInAst { also hides Int; method x { 7 } }; HidesInAst.x'.AST), 7,
        '... which runs';
    ok 'unit role R; also is Int;'.AST.raku.contains('scope => "unit"'), 'the scope of a unit role';
    lives-ok { EVAL 'unit role UnitInAst; method m { 1 }'.AST }, '... which runs';
}

# `Test` has a `trait_mod:<is>` of its own, so these run as programs.
sub run-program($source) {
    my $proc = run $*EXECUTABLE, '-e', $source, :out, :err;
    ($proc.out.slurp(:close), $proc.err.slurp(:close), $proc.exitcode)
}

my $trait = 'multi trait_mod:<is>(Mu:U $t, :$foo!) { say "$foo $t.^name()" };';
is run-program($trait ~ 'EVAL q[unit module M; also is foo(1); say 2]')[0], "1 M\n2\n",
    'also is in a unit module';
is run-program('unit module N; multi trait_mod:<is>(Mu:U $t, :$foo!) { say "$foo $t.^name()" }; also is foo<a>;')[0],
    "a N\n", '... with a trait the module declares first';
is run-program($trait ~ 'EVAL q[unit module M; also is foo(1);]')[0], "1 M\n",
    '... as the last statement of the unit';
is run-program('class C is hidden(1) { }; class D is implementation-detail(1) { }; say C.^name ~ D.^name')[0],
    "CD\n", 'the built-in class traits may have an argument';

for 'class C is nosuch(1) { }', 'role C is nosuch(1) { }', 'class C { also is nosuch(1) }',
    'unit module C; also is nosuch(1);' {
    ok run-program($_)[1].contains("'C' cannot inherit from 'nosuch' because it is unknown"),
        "unknown trait: $_";
}
