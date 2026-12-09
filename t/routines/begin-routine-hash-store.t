use v6;
use Test;

# A routine a parse-time BEGIN calls reaches the unit's arrays and hashes
# themselves: its element store is made in the pad's container, which the
# unit adopts, not in a copy of its own (#20485, ADR-20414).

plan 5;

my %t;
sub f { %t<k> = 2 }
BEGIN f();
is %t<k>, 2, 'a hash element store by a unit routine a BEGIN calls is kept';

my %u;
my $same;
sub g { my $before = %u.WHICH; %u<k> = 1; $before eq %u.WHICH }
BEGIN $same = g();
ok $same, '... and keeps the hash\'s identity';

my %v;
BEGIN { sub h { %v<x> = 3 }; h() }
is %v<x>, 3, 'a routine the BEGIN declares itself';

my @a;
sub p { @a.push: 1; @a[3] = 4 }
BEGIN p();
is @a.elems, 4, 'an array element store by a unit routine';

my %w;
sub q($k) { %w{$k}++ }
BEGIN { q('a'); q('a'); q('b') }
is-deeply %w, %(a => 2, b => 1), 'repeated stores accumulate';
