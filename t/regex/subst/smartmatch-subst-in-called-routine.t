use Test;

# An `s///` or `tr///` inside a routine that a smartmatch's right side calls
# is an ordinary statement of that routine. The smartmatch must still compare
# its left side with the routine's return value (#21988).

plan 8;

sub plain($s) { $s }
sub subst-with($s is copy) { s/x// with $s; $s }
sub subst-given($s is copy) { s/x// given $s; $s }
sub subst-topic($s is copy) { $_ = $s; s/x//; $s }
sub tr-topic($s is copy) { $_ = $s; tr/x/y/; $s }

nok "a" ~~ plain("b"), 'baseline: plain routine call';
nok "a" ~~ subst-with("b"), 's/// with $s in the callee does not leak';
nok "a" ~~ subst-given("b"), 's/// given $s in the callee does not leak';
nok "a" ~~ subst-topic("b"), 's/// on $_ in the callee does not leak';
nok "a" ~~ tr-topic("b"), 'tr/// on $_ in the callee does not leak';
ok "b" ~~ subst-with("b"), 'matching value still smartmatches True';

# The direct forms still return the substitution's own result.
my $x = "axb";
ok ($x ~~ s/x//), 'direct s/// in the RHS is still the smartmatch value';
is $x, "ab", 'and still modifies the left side';
