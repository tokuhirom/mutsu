use v6;
use Test;
use nqp;

# `nqp::index` searches a one-byte needle as a `char` and `nqp::eqat` counts
# an ASCII needle's graphemes with a byte scan for `\r` (#8673). Both must
# still answer in graphemes and skip a hit inside a grapheme. Expected values
# are rakudo's.

plan 12;

my $json = q|{"a\"b":"x| ~ "\r\n" ~ q|y"}|;
is nqp::index($json, '"', 0), 1, 'index of a one-byte needle';
is nqp::index($json, '"', 2), 4, 'index from a position';
is nqp::index($json, '"', 13), -1, 'index past the last hit';
is nqp::index("e\x[301]\"", '"', 0), 1, 'index counts graphemes before the hit';
is nqp::index("q\x[301]aq", 'q', 0), 2, 'a hit inside a grapheme is skipped';
is nqp::index("ab\r\ncd", "\r", 0), -1, 'a lone \r is no hit inside a \r\n grapheme';

is nqp::eqat($json, '"', 4), 1, 'eqat of a one-byte needle';
is nqp::eqat($json, '\\', 3), 1, 'eqat of a backslash';
is nqp::eqat($json, '"', 3), 0, 'eqat miss';
is nqp::eqat("x\r\ny", "\r\n", 1), 1, 'eqat of a \r\n needle (one grapheme)';
is nqp::eqat("x\r\ny", "\r", 1), 0, 'a lone \r needle does not match a \r\n grapheme';
is nqp::eqat("e\x[301]x", 'x', 1), 1, 'eqat counts graphemes';
