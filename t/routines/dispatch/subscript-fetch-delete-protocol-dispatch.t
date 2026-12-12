use Test;

# An object's DELETE-KEY/DELETE-POS and the AT-KEY/AT-POS step of an lvalue
# subscript chain run through the compiled method resolver (#20195): multi
# candidates, inherited methods, slices, a WhateverCode index resolved
# against a user `elems`, and an `is rw` accessor whose container the chain
# writes through.

plan 10;

class Deleter {
    has %.h = a => 1, b => 2, c => 3;
    has @.log;
    multi method DELETE-KEY(Str $k) { @!log.push("str:$k"); %!h{$k}:delete }
    multi method DELETE-KEY(Int $k) { @!log.push("int:$k"); %!h{~$k}:delete }
    method AT-KEY($k) { %!h{$k} }
}
my $d = Deleter.new;
is $d<a>:delete, 1, 'DELETE-KEY returns the deleted value';
is $d.log.join(','), 'str:a', 'a multi DELETE-KEY picks the Str candidate';
is-deeply ($d<b c>:delete), (2, 3), 'a slice calls DELETE-KEY per key';

class PosBase {
    has @.items = <x y z w>;
    method elems { @!items.elems }
    method DELETE-POS($i) { my $v = @!items[$i]; @!items[$i] = '-'; "$i:$v" }
}
class PosChild is PosBase { }
my $p = PosChild.new;
is $p[1]:delete, '1:y', 'an inherited DELETE-POS runs';
is $p[*-1]:delete, '3:w', 'a WhateverCode index is resolved against the user elems';

class Inner {
    has %.h;
    method ASSIGN-KEY($k, $v) { %!h{$k} = $v }
    method AT-KEY($k) { %!h{$k} }
}
class Outer {
    has %.slots;
    multi method AT-KEY(Str $k) is rw { %!slots{$k} //= Inner.new }
    multi method AT-KEY(Int $k) is rw { %!slots{"n$k"} //= Inner.new }
}
my $o = Outer.new;
$o<x><k> = 4;
is $o.slots<x>.h<k>, 4, 'a chained store steps through a multi AT-KEY';
$o{7}<k> = 5;
is $o.slots<n7>.h<k>, 5, 'the Int AT-KEY candidate serves the chain';

class Grid {
    has @.rows;
    method AT-POS($i) is rw { @!rows[$i] }
}
my $g = Grid.new;
$g[0][1] = 'a';
is $g.rows[0][1], 'a', 'an is rw AT-POS hands its container to the chain';
$g[2]<k> = 'b';
is $g.rows[2]<k>, 'b', 'the rw container autovivifies a Hash for the next step';

class Base2 { has %.store; method AT-KEY($k) is rw { %!store{$k} } }
class Child2 is Base2 { }
my $c = Child2.new;
$c<p><q> = 1;
is $c.store<p><q>, 1, 'an inherited is rw AT-KEY serves the chain';
