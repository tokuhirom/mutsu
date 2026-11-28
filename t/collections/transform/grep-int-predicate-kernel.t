use Test;

# A `.grep` callback whose body is a closed integer test over its topic may
# run as a native kernel for each plain Int element; `%%` and `%` join the
# kernels' operators. Every element the kernel cannot finish must still be
# tested by the body, and the result must keep aliasing the source.

plan 13;

my @ints;
@ints.push($_) for 1..3000;

is @ints.grep(* %% 2).elems, 1500, '* %% 2';
is @ints.grep({ $_ > 2990 }).List, (2991..3000).List, 'a comparison';
is @ints.grep({ $_ % 3 }).elems, 2000, 'an Int predicate is true when non-zero';
is @ints.grep({ -$_ % 7 == 1 }).elems, 428, 'floored % of negatives';
is @ints.grep({ ($_ div 7) %% 2 }).elems, 1502, 'div then %%';

my @mixed = 1, 2, '4', 6.0, 2**70;
@mixed.push($_) for 7..1000;
is-deeply @mixed.grep(* %% 2)[^4].List, (2, '4', 6.0, 2**70), 'Str, Rat and big Int elements';

my @with-min = -9223372036854775807 - 1, 3;
@with-min.push($_) for 4..1000;
is @with-min.grep(* %% -1).elems, 999, 'i64::MIN %% -1';

is @ints.grep(* %% 0).elems, 0, 'a zero divisor is a Failure, which is false';

my @src;
@src.push($_) for 1..1000;
$_ *= 10 for @src.grep(* %% 100);
is @src[99], 1000, 'the result still aliases the source';
is @src[98], 99, 'unmatched elements are untouched';

sub parity($n) { $n %% 2 ?? 0 !! 1 }
my $odd = 0;
$odd += parity($_) for ^5000;
is $odd, 2500, 'a sub kernel uses %%';

sub wrap($n) { $n % 10 }
my $s = 0;
$s += wrap($_) for ^5000;
is $s, 22500, 'a sub kernel uses %';

{
    sub infix:<%%>($a, $b) { $a == 3 }
    is @ints.grep(* %% 2).List, (3,), 'a user infix:<%%> is honoured';
}
