use Test;

# A `@(...)` / `%(...)` / `&(...)` contextualizer interpolates in a
# double-quoted string only when a postfix follows it, like a bare `@name`;
# a `$(...)` takes the same postfix chain. Expected values are rakudo
# 2026.11's (#21041).

plan 19;

my $x = 2;
my @a = 1, 2;
my &dbl = -> $v { $v * 2 };

is "@(1..2)[]", '1 2', 'list contextualizer with zen slice';
is "@(0..$x)[]", '0 1 2', 'inner variable interpolates in the operand';
is "@(1..3)[1]", '2', 'list contextualizer with an index';
is "@(1..4)[1,2]", '2 3', 'list contextualizer with a slice';
is "@(1,2)[*-1]", '2', 'whatever index';
is "@(1,2).[0]", '1', 'dotted index';
is "@(1,2).elems()", '2', 'method call with parens';
is "@(@a)[]", '1 2', 'array operand';
is "@( (1,2), 3 )[0]", '1 2', 'nested list operand';
is "a@(1,2)[]b", 'a1 2b', 'surrounded by literal text';
is "@('a)b','c')[]", 'a)b c', 'a paren inside a quoted operand';
is "%(a=>1)<a>", '1', 'hash contextualizer with a key';
is "%(a=>1){}", "a\t1", 'hash contextualizer with zen slice';
is "&(&dbl)(4)", '8', 'code contextualizer with a call';
is "$(1,2)[0]", '1', 'item contextualizer with an index';
is "$(1,2).elems()", '2', 'item contextualizer with a method call';

# Without a postfix the text stays literal.
is "@(1,2)", '@(1,2)', 'no postfix: list contextualizer is literal';
is "%(a=>1)", '%(a=>1)', 'no postfix: hash contextualizer is literal';
is "@(1..4).elems", '@(1..4).elems', 'paren-less method call stays literal';
