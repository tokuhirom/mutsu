use Test;

# `for` over a lazy `.map` Seq with a role mixed in iterates the Seq, lazily.
# From Seq::Bounded: `gather for self { last if .&cond; .take }` in a role
# method on `(squares but Seq::Bounded)`.

plan 7;

role R {
    method go { my @o; for self { @o.push: $_ }; @o }
    method until(&cond) { gather for self { last if .&cond; .take } }
}

is-deeply ((1, 2, 3).map(* + 0) but R).go, [1, 2, 3], 'for self in a role method';
is-deeply ((1, 2, 3).Seq but R).go, [1, 2, 3], 'a reified Seq mixin (unchanged)';

my @seen;
for ((1, 2, 3).map(* * 2) but R) { @seen.push: $_ }
is-deeply @seen, [2, 4, 6], 'for over a mixed-in Seq at top level';

is ((1 ... *).map(* ** 2) but R).until(* > 144).elems, 12,
    'an infinite mixed-in Seq stops at last';

role I { method iterator { (7, 8).iterator } }
my @own;
for ((1, 2).map(* + 0) but I) { @own.push: $_ }
is-deeply @own, [7, 8], 'a mixin with its own iterator still uses it';

my $g = (gather { take 5; take 6 }) but R;
is $g[1], 6, 'an Int subscript on a mixed-in gather Seq';
my $h = (gather { take 5; take 6 }) but R;
is-deeply $h[0..1], (5, 6), 'a Range subscript on a mixed-in gather Seq';
