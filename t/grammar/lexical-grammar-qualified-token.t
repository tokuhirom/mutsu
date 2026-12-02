use Test;

plan 4;

my grammar G { token d { a } }
ok so 'a' ~~ / <G::d> /, 'qualified token resolves through a lexical grammar';
{
    my grammar G { token d { b } }
    ok so 'b' ~~ / <G::d> /, 'inner lexical grammar shadows the outer binding';
    nok so 'a' ~~ / <G::d> /, 'inner binding does not use the outer token';
}
ok so 'a' ~~ / <G::d> /, 'outer lexical grammar is restored after the block';
