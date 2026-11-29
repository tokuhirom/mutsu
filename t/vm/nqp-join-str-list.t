use Test;
use nqp;

# `nqp::join` over a list of Str pieces reads them in place, and gives the
# text the pieces make, in NFC.

plan 8;

my str @out;
nqp::push_s(@out, $_) for <{ "a" : 1 }>;
is nqp::join('', @out), '{"a":1}', 'a native str buffer';

is nqp::join(', ', nqp::list_s('x', 'y', 'z')), 'x, y, z', 'a separator';
is nqp::join('-', nqp::list_s()), '', 'an empty list';
is nqp::join('-', nqp::list_s('only')), 'only', 'one piece';

my $joined = nqp::join('', nqp::list_s('e', "\x[301]"));
is $joined, "\x[e9]", 'a combining mark composes across pieces';
is $joined.chars, 1, 'into one grapheme';

is nqp::join('+', nqp::list('a', 'b')), 'a+b', 'an nqp::list of Str';

my str @big;
nqp::push_s(@big, "piece$_") for ^1000;
is nqp::join('', @big).chars, (^1000).map({ "piece$_".chars }).sum, 'a long buffer';
