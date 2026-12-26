use Test;

# A sequence operator that excludes an end chains with itself, as `...` does,
# and the whole chain is one call of the operator.

plan 33;

is (1 ^... 3 ^... 1).join(' '), '2 3 2 1', '^... twice';
is (1 ...^ 3).join(' '), '1 2', '...^ once';
is (1 ^...^ 4 ^...^ 1).join(' '), infix:<^...^>(1, 4, 1).join(' '), '^...^ twice is one call';
is (1 ^... 3 ^... 1 ^... 3).join(' '), '2 3 2 1 2 3', '^... three times';
is (1, 2 ^... 5 ^... 1).join(' '), infix:<^...>((1, 2), 5, 1).join(' '), 'with two seeds';
is (1 ^… 3 ^… 1).join(' '), '2 3 2 1', 'spelled ^…';
is (1 …^ 3).join(' '), '1 2', 'spelled …^';

is infix:<^...>(1, 3, 1).join(' '), '2 3 2 1', 'infix:<^...> with three operands';
is infix:<^…>(1, 3, 1).join(' '), '2 3 2 1', 'infix:<^…> with three operands';
is infix:<…^>(1, 3).join(' '), '1 2', 'infix:<…^>';
is ([^...] 1, 3, 1).join(' '), '2 3 2 1', '[^...]';
is ([^...^] 1, 4).join(' '), '2 3', '[^...^]';

isa-ok (1 ^... 3 ^... 1), Seq, 'the chain is a Seq';
is (1 ^... 3 ^... *)[^5].join(' '), '2 3 4 5 6', 'an endless chain is lazy';

# The operator is looser than the comma and the assignment.
is (1 ^... 3, 5 ^... 7).join(' '), '2 3 5 7', 'a comma list between two operators';
is [1 ^... 3, 5 ^... 7].join(' '), '2 3 5 7', 'the same in [ ]';
is [1 ^... 3, 5].join(' '), '2 3 5', 'one operator and an item after it';
my @a = 1 ^... 3 ^... 1;
is @a.join(' '), '2 3 2 1', 'assigned to an array';
my $x = 1 ^... 3 ^... 1;
is $x, 1, 'an item assignment is tighter';

for '1 ... 3 ...^ 1', '1 ^... 3 ... 1', '1 ... 3, 5 ...^ 7', '1 ^... 3 X 2' -> $code {
    throws-like "my \@x = ($code)", X::Syntax::NonListAssociative, "$code is refused";
}

# A zip or cross hands the operator its row as one argument.
is-deeply (1 Z... 3 Z... 1).map(*.List).List, ((1, 3, 1),), 'Z...';
is-deeply zip(1, 3, 1, with => &infix:<...>).map(*.List).List, ((1, 3, 1),),
    'zip with infix:<...>';
is-deeply cross(1, 3, 1, with => &infix:<...>).map(*.List).List, ((1, 3, 1),),
    'cross with infix:<...>';
is-deeply (1 X^... 3).map(*.List).List, ((3,),), 'X^...';
is (1 R^... 3).join(' '), '2 1', 'R^...';

is Q|1 ^... 3 ^... 1|.AST.EVAL.join(' '), '2 3 2 1', 'through .AST';
{
    sub infix:<^...>(*@x) { "mine @x[]" }
    is (1 ^... 3 ^... 1), 'mine 1 3 1', 'a declared operator gets every operand';
    is (1 ^... 3), 'mine 1 3', 'and is called for one operator';
}
is ('a' ^... 'c' ^... 'a').join, 'bcba', 'strings';
is (1 ^... 3 ^... 1).map(* + 1).join(' '), '3 4 3 2', '.map of a chain';
