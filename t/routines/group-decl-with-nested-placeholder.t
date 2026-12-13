use Test;

# A grouped declaration (`my ($a, $b) = ...`) declares `$a` in its block even
# when a nested block uses `$^a`: the block used to die with "Variable '$a'
# is not declared" (Math::NIntegrate t/08-strategy-integration). Expected
# answers are rakudo 2026.11's.

plan 3;

my &x = { my ($a) = 1; my &i = { $^a }; ($a, i(4)) };
is-deeply x(), (1, 4), 'the outer variable and the inner placeholder';

sub t(&b) { b() }
is t({ my ($a, $b) = 1, 2; { ($^a, $^b) }(5, 6) }), (5, 6), 'a block passed to a routine';
is t({ my ($a, $b) = 1, 2; { $^a }(9); $a + $b }), 3, 'the outer variables after the nested call';
