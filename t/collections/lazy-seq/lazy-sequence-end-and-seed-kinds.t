use v6;
use Test;

# What ends a sequence, and how the kinds of its seeds make it step (#24475).

plan 51;

# -Inf is an end like any other number: the sequence counts down towards it.
is (1 ... -Inf)[^3].join(' '), '1 0 -1', '-Inf counts down';
is (1.5 ... -Inf)[^3].join(' '), '1.5 0.5 -0.5', '-Inf counts down from a Rat';
is (1, 2 ... -Inf).elems, 0, 'seeds that go up never reach -Inf';
is (4, 2, 1 ... -Inf)[^4].join(' '), '4 2 1 0.5', 'a falling geometric sequence';
is (3 ... (-Inf, 4))[^3].join(' '), '3 2 1', '-Inf before more terms';
throws-like { ("a" ... -Inf)[^3].join }, Exception, message => /'Decrement out of range'/,
    'a string counts down too';
is (1 ... Inf)[^3].join(' '), '1 2 3', 'Inf is still endless';

# A type object accepts a term of that type.
is (1 ... Any).join(' '), '1', 'Any accepts the first term';
is (1 ... Nil).join(' '), '1', 'Nil is Any';
is (1 ...^ Any).elems, 0, 'and ^ leaves it out';
is (1 ... Cool).join(' '), '1', 'a parent type';
is (1, 2, *+1 ... Any).join(' '), '1', 'with a closure';
is (1 ... Nil, 4, 5).join(' '), '1 4 5', 'Nil before more terms';
is (1, *+0.5 ... Rat).join(' '), '1 1.5', 'the first Rat';
is ({ 4 } ... Any).join(' '), '4', 'a generated first term';
ok (Nil, 1 ... 3)[0] === Any, 'a Nil seed is Any';

# An operand without an element.
throws-like { (() ... 3).elems }, X::Cannot::Empty,
    message => 'Cannot get sequence start value from an empty list', 'no seed';
throws-like { (3 ... ()).elems }, X::Cannot::Empty,
    action => 'get sequence endpoint',
    message => 'Cannot get sequence endpoint from an empty list (use * or :!elems instead?)',
    'no end';
throws-like { (() ... ()).elems }, X::Cannot::Empty, message => /endpoint/, 'the end is looked at first';

# The first closure generates; what is written after it does not matter.
is (1, *+1, *+2 ... *)[^4].join(' '), '1 2 3 4', 'a second closure';
is (1, *+1, 5, *+2 ... *)[^4].join(' '), '1 2 3 4', 'a value and a closure';
is (1, { $_ + 1 }, 3 ... 6).join(' '), '1 2 3 4 5 6', 'a value after the closure';
throws-like { (*+1, 5, *+2 ... 7).elems }, Exception, message => /'Too few positionals'/,
    'the first closure has no seed to work on';

# Built-in routines as generators get as many terms as their .count, or fewer.
is-approx (1, &sin ... *)[1], sin(1), '&sin';
is (9, &sqrt ... *)[^2].join(' '), '9 3', '&sqrt';
is ("a", &uc ... *)[^2].join(' '), 'a A', '&uc';
is (1, &infix:<+> ... *)[^3].join(' '), '1 1 2', '&infix:<+> with one seed';
is (1, 2, 3, &infix:<~> ... *)[3], '123', '&infix:<~> takes all terms';
is (1, 2, &max ... *)[^4].join(' '), '1 2 2 2', '&max';
sub two($a, $b) { $a + $b }
throws-like { (1, &two ... *)[1].Str }, Exception, message => /'Too few positionals'/,
    'a routine that needs two terms';

# Seeds without a pattern: all but the last three are handed out.
is (2, 3, 5, 7, 11 ... *).head(2).join(' '), '2 3', 'the seeds before the last three';
throws-like { (2, 3, 5, 7, 11 ... *).head(3).join }, X::Sequence::Deduction, 'then the error';
is (2, 3, 5, 7, 11 ... 100).head(2).join(' '), '2 3', 'with an end too';
throws-like { (2, 3, 5 ... *).head(1).join }, X::Sequence::Deduction, 'three seeds';
is (2, 3, 5, 7, 11 ... 7).join(' '), '2 3 5 7', 'a seed can be the end';

# Complex seeds step by one towards the end.
is (1+0i, 3+0i ... 6+0i).join(' '), '1+0i 3+0i 4+0i 5+0i 6+0i', 'the gap does not matter';
is (1+1i, 2+2i ... 5+5i).join(' '), '1+1i 2+2i 3+2i 4+2i 5+2i', 'the real part steps';
is (4i, 3i ... 1i).join(' '), '0+4i 0+3i -1+3i', 'down, with the first term beyond the end';
is (5+0i ... 1.5+0i).join(' '), '5+0i 4+0i 3+0i 2+0i 1+0i', 'one seed, down';
is (1+0i, 2+0i ... 0+0i).join(' '), '1+0i 2+0i 1+0i 0+0i', 'the end gives the direction';
is (1+0i ... 4).join(' '), '1+0i 2+0i 3+0i 4+0i', 'a real end';
is (1, 2 ... 4+0i).join(' '), '1 2 3 4', 'real seeds and a complex end';
is (3+0i, 1+0i ... *)[^4].join(' '), '3+0i 1+0i 0+0i -1+0i', 'without an end the seeds give the direction';
is (1i, 1i ... *)[^3].join(' '), '0+1i 0+1i 0+1i', 'two equal seeds repeat';
is (1+0i ...^ 4).join(' '), '1+0i 2+0i 3+0i', 'and ^ leaves the end out';

# Other values step with their own .succ or .pred, or not at all.
is (v1.2 ... v1.2).join(' '), '1.2', 'a Version that is the end';
throws-like { (v1.4 ... v1.2).elems }, X::Method::NotFound, method => 'pred', 'a Version has no .pred';
throws-like { (1, (2, 3) ... 5).elems }, X::Method::NotFound, method => 'succ', 'a List has no .succ';

# One and the same lazy array is eqv itself without a look inside.
my @endless = 1..*;
ok @endless eqv @endless, 'a lazy array is eqv itself';
my @alias := @endless;
ok @endless eqv @alias, 'under another name too';
my @other = 1..*;
throws-like { @endless eqv @other }, X::Cannot::Lazy, 'two lazy arrays are not compared';
