use Test;

# A multi call whose arguments its `{*}` proto's arity refuses dies with the
# proto's binding error, as rakudo binds the proto before any candidate
# (#20269). A call the proto accepts but no candidate does stays
# X::Multi::NoMatch.

plan 6;

proto h(Mu $, Mu $, Mu $?, *%) {*}
multi h($a, $b) { 'two' }

my &hh = &h;
throws-like { hh(1) }, Exception,
    message => 'Too few positionals passed; expected 2 or 3 arguments but got 1',
    'through the routine as a value';
my $n = 1;
throws-like { h(|($n,)) }, Exception,
    message => 'Too few positionals passed; expected 2 or 3 arguments but got 1',
    'through a flattened call';
my @four = 1 .. 4;
throws-like { h(|@four) }, Exception,
    message => 'Too many positionals passed; expected 2 or 3 arguments but got 4',
    'too many arguments';
is h(1, 2), 'two', 'an accepted call dispatches';

proto q(|) {*}
multi q(Int $x) { 'int' }
my @two = 1, 2;
throws-like { q(|@two) }, X::Multi::NoMatch, 'a capture proto refuses nothing';

multi k(Int $x) { 'int' }
my $s = 's';
throws-like { k($s) }, X::Multi::NoMatch, 'a protoless family stays X::Multi::NoMatch';
