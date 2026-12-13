use Test;

# Binding a Proxy to a variable keeps it as it is unless its STORE closes
# over that variable (then the closure must see the bound Proxy). The common
# case is no longer rebuilt per bind (#15688); a built-in type object's
# `.new` with named arguments no longer builds a method-lane key that
# could never hit.

plan 8;

my $p := Proxy.new(FETCH => method () { 42 }, STORE => method ($v) { });
is $p, 42, 'a bound Proxy FETCHes';
$p = 5;
is $p, 42, 'a store goes to STORE';

my $log = '';
my $q := Proxy.new(FETCH => method () { 'q' }, STORE => method ($v) { $log ~= $v });
$q = 'a';
$q = 'b';
is $log, 'ab', 'STORE runs per store';

my $r := $p;
is $r, 42, 'rebinding a bound Proxy keeps it a Proxy';

my $count = 0;
my $self-ref := Proxy.new(
    FETCH => method () { $count },
    STORE => method ($v) { $count = $v + ($self-ref.VAR.WHAT === Proxy ?? 100 !! 0) },
);
$self-ref = 1;
is $count, 101, 'a STORE that closes over its own variable sees the Proxy';

my @made;
for ^3 -> $i { my $x := Proxy.new(FETCH => method () { $i }, STORE => method ($v) { }); @made.push: $x }
is @made.join(','), '0,1,2', 'a Proxy made and bound per iteration';

is Int.new(7), 7, 'a built-in type object with a positional argument';
is Pair.new(key => 'k', value => 'v').value, 'v', 'and with named arguments';
