use Test;

# A sigilless parameter bound to an array or hash and passed on to another
# sigilless parameter hands over the same node: every mutation and every
# `h = LIST` (a STORE in place) reaches the caller's variable as it happens,
# with no copy written back at exit (ADR-19693 D1).

plan 7;

sub deep(\h) { h.push(3); h = (|h, 4) }
sub mid(\h) { deep(h); h.elems }
sub top(\h) { mid(h) }
my @a = 1, 2;
is top(@a), 4, 'the relaying frames see the innermost writes';
is-deeply @a, [1, 2, 3, 4], 'a three-level relay writes the caller array';

multi m(\h, Int $n) { h.unshift($n); m(h) }
multi m(\h) { h = (|h, 'end') }
my @b = 'x';
m(@b, 0);
is-deeply @b, [0, 'x', 'end'], 'a relay between multi candidates';

sub hset(\h) { h<z> = 26 }
sub hrel(\h) { hset(h); h.keys.sort.List }
my %h = a => 1;
is-deeply hrel(%h), <a z>, 'a hash relay';
is %h<z>, 26, '...writes the caller hash';

sub peek(\h, &c) { h.push('p'); c() }
sub rel(\h, &c) { peek(h, &c) }
my @c;
is rel(@c, { @c.elems }), 1, 'the caller sees the write during the call';

sub dies(\h) { h.push(1); die 'x' }
sub reld(\h) { dies(h) }
my @d;
try reld(@d);
is-deeply @d, [1], 'a write before a die reaches the caller';
