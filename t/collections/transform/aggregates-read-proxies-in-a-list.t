use Test;

# A method that computes with the elements of a list reads the values of the
# Proxies and bound containers among them.

plan 19;

my $v = 1;
my $p := Proxy.new(FETCH => { $v }, STORE => -> $, $n { $v = $n });

is ($p, $p).sum, 2, '.sum';
is ($p, 2).max, 2, '.max';
is ($p, 2).min, 1, '.min';
is-deeply ($p, 5).minmax, 1..5, '.minmax';
is-deeply ($p, 2).Set, set(1, 2), '.Set';
is-deeply ($p, 2).Bag, bag(1, 2), '.Bag';
is-deeply ($p, 3).classify(* %% 2){False}, [1, 3], '.classify';
is-deeply ($p, 3).produce(&infix:<+>).List, (1, 4), '.produce';
is-deeply ($p, 3) (|) (5,), set(1, 3, 5), 'a set operator';
ok 1 (elem) ($p, 3), '(elem)';

my @a;
@a[0] := $p;
@a[0] = 5;
is $v, 5, 'an element bound to a Proxy stores through it';
is @a.sum, 5, '.sum of an array with a bound Proxy';
is @a.sum, 5, '... each time';

my $bag = <a a>.BagHash;
my @b;
@b[0] := $bag<a>;
$bag<a> = 4;
is-deeply @b[0], 4, 'an array element bound to the weight of a BagHash follows it';
is @b.sum, 4, '.sum over it';
@b[0] = 7;
is $bag<a>, 7, 'and writes it';

my $buf = buf8.new(1, 2);
my @c;
@c[0] := $buf[1];
@c[0] = 9;
is-deeply $buf, buf8.new(1, 9), 'an array element bound to an element of a Buf writes it';

my @d;
@d[0] := (5, 6)[0];
dies-ok { @d[0] = 9 }, 'an element bound to the item of a list stays read-only';

my @e = 1, 2;
$_ = 9 for @e.flatmap({ $_ });
is-deeply @e, [9, 9], '.flatmap hands out the containers its block returns';
