use Test;

# A multi candidate is dropped on a named argument it does not take, and on
# the type of any parameter, before an argument is taken apart (#24249).

plan 6;

multi m-a((:$x!, *%), $y) { 1 }
throws-like { m-a(1, 2, him => 3) }, X::Multi::NoMatch, 'an unexpected named argument';
throws-like { m-a(1, 2) }, X::Cannot::Capture, 'without it the unpacking fails';

multi m-b((:$x!, *%), Str $y) { 1 }
throws-like { my $n = 2; m-b(1, $n) }, X::Multi::NoMatch, 'a later parameter of another type';

multi m-c((:$x!, *%), $y) { 1 }
multi m-c($a, $b, :$him!) { 2 }
is m-c(1, 2, :him), 2, 'the candidate that takes the named argument';

multi m-d(|c(:$really!, *@)) { "capture" }
multi m-d($a) { "plain" }
is m-d(1, :really), "capture", 'a capture sub-signature takes named arguments itself';
is m-d(1), "plain", 'and fails without its required one';
