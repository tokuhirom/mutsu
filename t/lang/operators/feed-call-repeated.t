use Test;

# A feed into a call with empty parentheses appends its source to that call's
# arguments every time it runs, not cumulatively, and the written arity is not
# statically refuted (CUID's `$maximum.rand.Int ==> to-base36() ==> ...`,
# found by the REA-only ecosystem sweep).

plan 4;

sub inc($n) { $n + 1 }
sub dbl($n) { $n * 2 }
sub chain { 5 ==> inc() ==> dbl() }
is chain(), 12, 'first run';
is chain(), 12, 'second run passes the same arguments';
is chain(), 12, 'third run too';

my $max = 36 ** 4;
sub block { $max.rand.Int ==> inc() }
ok block() > 0 && block() > 0, 'a method-call source feeds repeatedly';
