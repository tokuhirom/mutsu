use Test;

# An `is rw`, `is raw` or sigilless parameter given a variable bound to a
# Proxy binds the Proxy: every write fires its STORE as it happens, with no
# copy written back at exit (ADR-19693 D1).

plan 9;

my $store = 0;
my $p := Proxy.new(
    FETCH => method () { $store },
    STORE => method ($v) { $store = $v * 10 },
);

sub r($x is rw) { $x = 2; $x }
is r($p), 20, 'an is rw parameter reads back through FETCH';
is $store, 20, '...after its write went through STORE';

sub w($x is raw) { $x = 3 }
w($p);
is $store, 30, 'an is raw parameter writes through STORE';

sub q(\x) { x = 4; x.VAR.^name }
is q($p), 'Proxy', 'a sigilless parameter binds the Proxy';
is $store, 40, '...and writes through STORE';

sub d($x is rw) { $x = 5; die 'boom' }
try d($p);
is $store, 50, 'a write before a die went through STORE';

sub peek($x is rw, &c) { $x = 6; c() }
is peek($p, { $p }), 60, 'the caller sees the write during the call';

sub twice($x is rw) { $x = 1; $x = $x + 1 }
twice($p);
is $store, 110, 'each write is one STORE: (1 * 10 + 1) * 10';

is $p.VAR.^name, 'Proxy', 'the caller variable is still bound to the Proxy';
