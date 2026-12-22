use v6;
use Test;

# A `where` clause on a bodyless proto's parameter writes to an outer
# variable, and the write persists after the call (#22981).

plan 5;

my $k = 0;
proto sub g(Int $x where { $k++; True }) {*}
multi sub g(Int $x) { }
g(1);
is $k, 1, 'a typed proto parameter keeps the where clause write';

proto sub h($x where { $k++; True }) {*}
multi sub h($x) { }
h(1);
is $k, 2, 'an untyped proto parameter keeps it too';

my @seen;
proto sub p(Int $x where { @seen.push($x); True }) {*}
multi sub p(Int $x) { }
p(3); p(4);
is-deeply @seen, [3, 4], 'an outer array the where clause pushes to keeps the elements';

sub counter {
    my $c = 0;
    proto sub q(Int $x where { $c++; True }) {*}
    multi sub q(Int $x) { }
    q(1); q(2);
    $c
}
is counter(), 2, 'a proto inside a routine writes to its variable';

my $calls = 0;
proto sub r(Int $x where { $calls++; $x > 0 }) {*}
multi sub r(Int $x) { 'ok' }
dies-ok { r(-1) }, 'a rejecting where clause still rejects';
