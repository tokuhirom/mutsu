use Test;

# An inline .map loop seeds a pointy block's plain parameters straight into
# the body's slots (#22907). The parameters must still read the element,
# never an enclosing variable of the same name, and a mutating method call on
# one must not leak into that enclosing variable.
plan 16;

my @a = 10, 20, 30;
is-deeply @a.kv.map(-> $i, $p { $i + $p.WHICH.Str.chars }).List, (6, 7, 8),
    'two parameters, a method call on one';
is-deeply (1, 2, 3).map(-> $x { $x * 2 }).List, (2, 4, 6), 'one parameter';

my $p = 'outer';
is-deeply (1, 2).map(-> $p { $p.succ }).List, (2, 3), 'parameter shadows an outer name';
is $p, 'outer', 'the outer variable is untouched';

my @outer = 1, 2;
my @r = (<x y>, <z>).map(-> $l { $l.elems });
is-deeply @r, [2, 1], 'list elements bind as items';

class Counter { has $.v is rw; method bump { $!v++; self } }
is-deeply (Counter.new(v => 1), Counter.new(v => 5)).map(-> $c { $c.bump.v }).List, (2, 6),
    'a method that mutates the object it is called on';

my @pushed;
my @arrs = [1], [2, 3];
for @arrs.map(-> $arr { $arr.push(0); $arr.elems }) { @pushed.push($_) }
is-deeply @pushed, [2, 3], 'a mutating method on an array parameter';
is-deeply @arrs, [[1, 0], [2, 3, 0]], 'the array elements were pushed to';

sub f($q) { (1, 2).map(-> $q { $q + 1 }).List }
is-deeply f(10), (2, 3), 'a same-named routine parameter is not read';

is (<a b c>.kv.map(-> $k, $v { "$k=$v" }).join(',')), '0=a,1=b,2=c', 'interpolation reads the slot';

my $seen = 0;
is-deeply (1, 2).map(-> $n { NEXT { $seen += $n }; $n }).List, (1, 2), 'a NEXT phaser';
is $seen, 3, 'the NEXT phaser sees each parameter';

is-deeply (1, 2).map(-> $n { my &g = { $n * 10 }; g() }).List, (10, 20),
    'a closure in the body captures the parameter';
is-deeply (1, 2).map(-> $n { EVAL q[$n + 100] }).List, (101, 102), 'EVAL reads the parameter by name';
my $c = 'outer';
is-deeply (1 .. 6).map(-> $a, $b, $c { $a + $b + $c }).List, (6, 15),
    'three parameters, one shadowing an outer variable';
is $c, 'outer', 'that outer variable is untouched';
