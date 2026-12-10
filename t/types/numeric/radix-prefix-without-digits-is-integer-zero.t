use Test;

# From the Operator::dB distribution: `0dB` (the integer 0 and a user
# `postfix:<dB>`) died with a parse error, because `0d` was taken as a
# decimal radix prefix with no digits after it. As in rakudo, a radix prefix
# with no digit of its radix is not a radix literal: the term is `0`.
plan 11;

sub postfix:<dB>($x) { "dB$x" }
is 0dB, 'dB0', '0dB is 0 with a postfix starting with d';
is 3dB, 'dB3', 'a non-zero integer with the postfix';

sub postfix:<xy>($x) { "xy$x" }
is 0xy, 'xy0', '0xy is 0 with a postfix starting with x';

sub postfix:<bz>($x) { "bz$x" }
is 0bz, 'bz0', '0bz is 0 with a postfix starting with b';

sub postfix:<oq>($x) { "oq$x" }
is 0oq, 'oq0', '0oq is 0 with a postfix starting with o';

is 0x1F, 31, 'a hex literal still parses';
is 0d19, 19, 'a decimal radix literal still parses';
is 0b_1, 1, 'an underscore after the prefix still parses';
throws-like 'say 0x', X::Comp, 'a bare 0x is still a compile error';
# A word operator ends at a word boundary, Unicode letters included: after the
# `0`, `xΓαfe` is one identifier, not `x Γαfe` (roast S15-literals/numbers.t).
throws-like 'say 0xΓαfe', X::Syntax::Confused, 'a hex prefix followed by non-hex letters';
throws-like 'say 2xΓαfe', X::Syntax::Confused, 'x followed by a non-ASCII letter is no infix';
