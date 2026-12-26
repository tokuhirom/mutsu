# `$obj.attr[i] = v` through a generated accessor: the short path for a plain
# store, and the shapes it must leave to the general one.
use Test;

plan 40;

class O { has @.a = 1, 2, 3; has Int @.i = 1, 2, 3; has $.s = [1, 2]; has $.l = (1, 2);
          has @.d is default(9); has @.sh[2]; has int @.n = 1, 2; }
sub put($o, $i, $v) { $o.a[$i] = $v }

my $o = O.new;
my $alias := $o.a;
for 1..3 { put($o, 0, $_ * 10) }
is-deeply $o.a, [30, 2, 3], 'repeated store from one site';
is $alias[0], 30, 'a binding to the attribute sees the store';
is ($o.a[1] = 'x'), 'x', 'the assignment answers the value';
is-deeply $o.a, [30, 'x', 3], 'a literal index';
$o.a[3] = 4;
is-deeply $o.a, [30, 'x', 3, 4], 'a store right after the end appends';
$o.a[6] = 7;
is $o.a.elems, 7, 'a store past the end leaves holes';
nok $o.a[5]:exists, 'a hole does not exist';
$o.a["1"] = 'str';
is $o.a[1], 'str', 'a Str index is converted';
$o.a[1.7] = 'rat';
is $o.a[1], 'rat', 'a Rat index is truncated';
$o.a[*-1] = 'last';
is $o.a[6], 'last', 'an index from the end';
my $neg = -1; dies-ok { $o.a[$neg] = 0 }, 'a negative index dies';
$o.a[0, 1] = 5, 6;
is-deeply $o.a[0, 1], (5, 6), 'a slice';

# Values that are no plain item.
$o.a[0] = Nil;
is-deeply $o.a[0], Any, 'Nil resets the element';
$o.a[0] = [1, 2];
is-deeply $o.a[0], [1, 2], 'an array is one element';
my $v = 5; $o.a[0] = $v; $v = 6;
is $o.a[0], 5, 'the element is a copy of the variable';

# Element types.
$o.i[1] = 20;
is-deeply $o.i.List, (1, 20, 3), 'a typed element';
throws-like { $o.i[1] = 'no' }, X::TypeCheck::Assignment, 'a value of the wrong type';
is $o.i[1], 20, 'the refused store left the element';
$o.i[3] = 4;
is $o.i.elems, 4, 'a typed array grows';
subset Even of Int where * %% 2;
class E { has Even @.e = 2, 4 }
my $e = E.new;
$e.e[0] = 6;
is $e.e[0], 6, 'a subset element';
dies-ok { $e.e[0] = 7 }, 'the subset refuses';
class T { has $.t is rw }
my Int @typed = 1, 2;
my $t = T.new; $t.t = @typed;
dies-ok { $t.t[0] = 'no' }, 'a typed array in a scalar attribute checks its own type';
$t.t[0] = 9;
is @typed[0], 9, 'and shares its elements';

# Other containers.
$o.s[0] = 'in';
is-deeply $o.s, ['in', 2], 'an array in a scalar attribute';
dies-ok { $o.l[0] = 1 }, 'a List refuses the store';
$o.d[2] = 1;
is $o.d[0], 9, 'holes read the default';
$o.sh[1] = 3;
is $o.sh[1], 3, 'a shaped array';
dies-ok { $o.sh[2] = 3 }, 'a shaped array does not grow';
$o.n[1] = 8;
is $o.n[1], 8, 'a native array';
my $bound = 1;
$o.a[0] := $bound;
put($o, 0, 77);
is $bound, 77, 'a bound element takes the store';

# A method of the same name decides itself.
class M { has @!x = 1, 2; method x { @!x.clone } }
my $m = M.new;
$m.x[0] = 5;
is $m.x[0], 1, 'an own method that answers a copy';
class W { has @.a = 1, 2; has $.n = 0; method a { $!n++; @!a } }
my $w = W.new;
$w.a[0] = 5;
is $w.a[0], 5, 'an own method over the attribute';
is $w.n, 2, 'runs once per use';

# An array that grew once before keeps recording its holes.
my $g = O.new;
$g.a[4] = 1;
$g.a[7] = 1;
is-deeply (^8).grep({ $g.a[$_]:!exists }), (3, 5, 6), 'two gaps, one after the other';
my @plain = 1;
@plain[1] = 2;
@plain[4] = 5;
is-deeply (^5).grep({ @plain[$_]:!exists }), (2, 3), 'and so does a plain variable';

# A coercion type converts what is stored, whoever holds the container.
class K { has Int() @.a; has Int() %.h; has $.s is rw }
my $k = K.new;
$k.a[$_] = ~$_ for ^3;
is-deeply $k.a.List, (0, 1, 2), 'elements of an array attribute';
$k.h{$_} = "7" for <x y>;
is-deeply $k.h<x>, 7, 'values of a hash attribute';
dies-ok { $k.a[0] = 'no' }, 'a value that cannot be converted';
my Int() @ints = 1;
$k.s = @ints; $k.s[0] = "8";
is-deeply @ints[0], 8, 'a coercing array in a scalar attribute';
my Int() %ints;
$k.s = %ints; $k.s<x> = "9";
is-deeply %ints<x>, 9, 'a coercing hash in a scalar attribute';
