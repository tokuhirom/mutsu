use Test;

# An assignment through an `is rw` method that answers a Proxy evaluates to
# that Proxy: reading the assignment's value FETCHes, and a sunk assignment
# never does (HTTP::Headers' `method ASSIGN-KEY(... --> HTTP::Header)
# { self.header($key) = $value }`).

plan 6;

my $fetches = 0;
my $stored;
class C {
    method p is rw {
        Proxy.new(
            FETCH => method ()   { $fetches++; 'fetched' },
            STORE => method ($v) { $stored = $v },
        )
    }
    method assign-typed($v --> Str) { self.p = $v }
}

my $c = C.new;
$c.p = 7;
is $stored, 7, 'the assignment STOREs';
is $fetches, 0, 'a sunk assignment does not FETCH';

is ($c.p = 8), 'fetched', 'the assignment evaluates to the FETCHed value';
is $stored, 8, 'and still STOREs';

is $c.assign-typed(9), 'fetched', 'a return type checks the FETCHed value';

$fetches = 0;
$c.p = 1 for ^3;
is $fetches, 0, 'sunk assignments in a loop do not FETCH';
