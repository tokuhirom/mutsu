use v6;
use Test;

# The parentheses of `$(...)`, `@(...)`, `%(...)` hold statements: the last
# one is the value, and an empty one is none.

plan 13;

quietly {
    is-deeply EVAL('@(1; 2)'), (2,), 'a list of the last statement';
    is-deeply EVAL('@(1;; 2)'), (2,), 'with an empty one between';
    is-deeply EVAL('%(1; a => 2)'), {a => 2}, 'a hash of the last statement';
}
is-deeply @(;1), (1,), 'an empty statement first, for a list';
is-deeply $(;1), 1, 'for an item';
is-deeply %(;a => 1), {a => 1}, 'for a hash';
is-deeply @(1;), (1,), 'a `;` at the end ends the statement';
is-deeply @(my $x = 3; $x + 1), (4,), 'a declaration in it';
is-deeply @("a;b", 1), ("a;b", 1), 'a `;` in a string';

use experimental :rakuast;
sub empties(Str $code) { +$code.AST.raku.comb('Statement::Empty') }
is empties('$(;)'), 1, 'the tree keeps an empty statement';
is empties('&(;;)'), 2, 'each of them';
is empties('@(1;)'), 0, 'a `;` that ends a statement is none';
is-deeply '@(;)'.AST.EVAL, ().list, 'and the tree runs';
