use Test;
use nqp;

# `nqp::join` appends each `Str` element from its own body (no per-element
# copy). The result must be what joining copies produced: separators between
# elements, NFC across a seam, and every element in order.

plan 7;

is nqp::join(",", nqp::list_s("a", "b", "c")), "a,b,c", 'a list_s with a separator';
is nqp::join("", nqp::list_s("x", "y")), "xy", 'an empty separator';
is nqp::join("-", nqp::list_s()), "", 'an empty list';
is nqp::join("-", nqp::list_s("only")), "only", 'one element';
ok nqp::join("", nqp::list_s("e", "\x[301]")) eq "\x[e9]", 'a combining mark composes across the seam';

my $out := nqp::list_s();
nqp::push_s($out, "k$_") for ^100;
is nqp::join(" ", $out).words.elems, 100, 'a built-up list of 100 strings';
is nqp::join("é", nqp::list_s("a", "b")), "aéb", 'a non-ASCII separator';
