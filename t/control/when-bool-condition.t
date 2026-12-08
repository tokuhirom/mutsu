use Test;

# A `when` whose condition is already a Bool (`when $n < 0`) is decided by
# that Bool: `Bool.ACCEPTS` answers itself, so no smartmatch runs (#19680).

plan 10;

sub classify($n) {
    given $n {
        when $n < 0  { 'negative' }
        when $n == 0 { 'zero' }
        when True    { 'positive' }
    }
}
is classify(-3), 'negative', 'a true comparison matches';
is classify(0),  'zero',     'a false comparison falls through to the next clause';
is classify(5),  'positive', 'when True always matches';

# The topic does not have to match the Bool.
my @seen = gather for 'a', Any, 3 { when .defined && $_ ~~ Int { take "int:$_" }; take 'other' };
is @seen.join(','), 'other,other,int:3', 'a Bool condition ignores the topic value';

# A non-matching clause still evaluates to its falsy result.
is-deeply (given 1 { when False { 'x' } }), False, 'a failed Bool when evaluates to False';

# `~~ True` / `~~ False` answer the Bool without reading the left side.
my $calls = 0;
my $seq = (1, 2, 3).map({ $calls++; $_ });
ok $seq ~~ True, 'a lazy map smartmatched against True is True';
is $calls, 0, 'smartmatching against a Bool runs no map callback';
nok any(1, 2) ~~ False, 'a junction against False does not autothread';
ok Any ~~ True, 'a type object against True is True';

# The topic is still read once per clause: a Proxy topic is FETCHed (rakudo).
my $fetches = 0;
my $p := Proxy.new(FETCH => { $fetches++; 3 }, STORE => -> $, $ { });
given $p { when False { }; when False { } }
is $fetches, 2, 'each Bool when clause reads a Proxy topic once';
