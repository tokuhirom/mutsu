use Test;

# A sub with parameters and a core return type returns a Proxy: the return
# check reads the Proxy's FETCH, as rakudo does, on every call path (#22236).

plan 8;

my $fetches = 0;
sub p($x --> Int) {
    Proxy.new(FETCH => method () { $fetches++; $x }, STORE => method ($) { })
}

is p(4), 4, 'first call returns the fetched value';
is p(5), 5, 'second call (light path) returns the fetched value';
$fetches = 0;
my $v = p(6);
is $fetches, 1, 'a natural completion FETCHes once';
is $v.WHAT, Int, 'the caller gets the value, not the Proxy';

sub q($x --> Int) {
    return Proxy.new(FETCH => method () { $x }, STORE => method ($) { })
}
is q(7), 7, 'an explicit return of a Proxy passes the check';
is q(8), 8, 'and again on the light path';

sub bad($x --> Int) {
    Proxy.new(FETCH => method () { "s$x" }, STORE => method ($) { })
}
throws-like { bad(1) }, X::TypeCheck::Return, 'a fetched value of the wrong type fails';
throws-like { bad(2) }, X::TypeCheck::Return, 'and fails on the light path too';
