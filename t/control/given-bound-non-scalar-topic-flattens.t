use Test;

# `given $x` aliases the topic to `$x`'s binding: when `$x` is `:=`-bound to
# a non-Scalar, `$_` has no Scalar either, so `my @a = $_` flattens it
# (#21428). Expected answers are rakudo 2026.11's.

plan 6;

my $y := 1..3;
given $y { my @a = $_; is @a.elems, 3, 'a bound Range topic flattens' }

my $z := (1, 2, 3);
given $z { my @a = $_; is @a.elems, 3, 'a bound List topic flattens' }

my $w = (1, 2, 3);
given $w { my @a = $_; is @a.elems, 1, 'an assigned List topic stays itemized' }

sub f { my $v := 1..4; given $v { my @a = $_; @a.elems } }
is f(), 4, 'a routine lexical bound to a Range';

my $outer := 1..5;
sub g { given $outer { my @a = $_; @a.elems } }
is g(), 5, 'an outer lexical bound to a Range, seen from a routine';

dies-ok { given $y { $_ = 5 } }, 'the bound Range topic is still immutable';
