# `@a>>.name` for a pure method of plain scalars, and a method or accessor
# of what an expression answered, in a compiled method body (ADR-22989).
#
# Every method runs often enough to be compiled. `use Test` would keep light
# sub calls off the tier, so the assertions print their own TAP.

my $n = 0;
sub check($got, $expected, $name) {
    $n++;
    if $got eqv $expected { say "ok $n - $name" }
    else {
        say "not ok $n - $name";
        say "# got {$got.raku}, expected {$expected.raku}";
    }
}

class Item { has @.d; has $.z = 3; has Int @.typed; method own { @!d } }
class Named { has $.k; method sign { "signed $!k" } }
class Holder { has @.stack }
class A {
    has $.v;
    method signs { $!v.stack.tail.d>>.sign }
    method assigned { my $s = Whatever; $s = $!v.stack.tail.d>>.sign; $s.elems }
    method scalar-attr { $!v.stack.tail.z }
    method typed { $!v.stack.tail.typed.elems }
    method own { $!v.stack.head.own.elems }
    method held($o) { my $s = $o.d; $s }
    method held-push($o, $x) { my $s = $o.d; $s.push($x); $s.elems }
    method held-in-list($o) { my $s = $o.d; my @l = $s, 1; @l.elems }
    method held-loop($o) { my $s = $o.d; my $k = 0; for $s { $k++ }; $k }
    method held-then($o) { my $s = $o.d; $s = 5; $s }
    method of($l) { $l>>.sign }
    method key(@a, @b) { @a>>.WHICH.join('|') ~ '|' ~ @b>>.WHICH.join('|') }
    method strs(@a) { @a>>.Str }
    method ints(@a) { @a>>.Int }
}

sub last-of(&f) { my $r; $r = f() for ^400; $r }

my $item = Item.new(d => [2.5e0, -3, 0], typed => (1, 2));
my $a = A.new(v => Holder.new(stack => [Item.new, $item]));
check last-of({ $a.signs }).join(','), '1,-1,0', 'signs of an attribute found through calls';
check last-of({ $a.assigned }), 3, 'assigned to a scalar';
check last-of({ $a.scalar-attr }), 3, 'a scalar accessor of an expression';
check last-of({ $a.typed }), 2, 'an accessor of a typed array';
check last-of({ $a.own }), 0, 'a method of the program, not an accessor';
$item.d[1] = 7;
check $a.signs.join(','), '1,1,0', 'after a store into the array';
$a.v.stack.push(Item.new(d => [-1,], z => 9));
check $a.signs.join(','), '-1', 'another object at the end';
check $a.scalar-attr, 9, 'its accessor';

# The same compiled body over other lists.
check last-of({ $a.of([1, -2]) }), [1, -1], 'an Array answers an Array';
check $a.of((1, -2)), (1, -1), 'a List answers a List';
check $a.of([]), [], 'an empty Array';
check $a.of((1/2, -1/2)), (1, -1), 'Rats';
check $a.of([[1, -2], 3]), [$[1, -1], 1], 'a nested Array';
check $a.of([Named.new(k => 1),]), ['signed 1',], 'an object with the method';
check $a.of({ a => -4 }), { a => -1 }, 'a Hash';
check $a.of(-3).join(','), '-1', 'a single value';
check $a.of((-1, 0, 1).map(* * 2)).join(','), '-1,0,1', 'a Seq';
check $a.of(-1 .. 1).join(','), '-1,0,1', 'a Range';
my $x = 5;
check $a.of(($x, -$x)), (1, -1), 'a variable in the list';
check $x, 5, 'which keeps its value';

check last-of({ $a.key([1, 2e0], ["a",]) }), 'Int|1|Num|2|Str|a', 'WHICH, joined';
check last-of({ $a.strs([1, 2.5]) }), ['1', '2.5'], 'Str';
check last-of({ $a.ints([1.9, "12"]) }), [1, 12], 'Int';

my $h = Item.new(d => [1, 2]);
check last-of({ $a.held($h) }), $[1, 2], 'an array in a scalar';
$a.held($h).push(3);
check $h.d, [1, 2, 3], 'which is the array itself';
check last-of({ $a.held-in-list($h) }), 2, 'one item of a list';
check last-of({ $a.held-loop($h) }), 1, 'one item of a loop';
check last-of({ $a.held-then($h) }), 5, 'then a number';
check $h.d.elems, 3, 'the array is untouched';
check last-of({ $a.held-push($h, 0) }), 403, 'pushes reach the array';
my $r = $a.strs([1, 2]);
$r[0] = 'x';
check $r[0], 'x', 'the result is a fresh Array';
check (try { $a.ints(["zz",])[0].defined }) // False, False, 'a failing element';

say "1..$n";
