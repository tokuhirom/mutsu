use Test;

plan 4;

# A `my` declaration clears name-keyed state an earlier same-named
# declaration left in scope: an inherited `is default(...)`, a `constant`
# marker, and a dynamic flag. Each case declares in a loop so the
# declaration runs on the compiled declaration lane.

my $d is default(42) = 1;
for ^3 {
    my $d = 5;
    $d = Nil;
    is-deeply $d, Any, 'a redeclared scalar does not inherit an outer is default' if $_ == 2;
}

constant $k = 'abc';
for ^3 {
    my $k = 'x.z';
    ok ('x.z' ~~ /^ $k $/) && !('xyz' ~~ /^ $k $/),
        'a my scalar shadowing a constant interpolates as its own value' if $_ == 2;
}

my $*dyn = 'outer';
sub peek-dyn { $*dyn }
for ^3 {
    my $dyn = 'plain';
    is peek-dyn(), 'outer', 'a plain my does not become the dynamic variable' if $_ == 2;
}

my $e is default(7);
is $e, 7, 'the declaring scope keeps its own default';
