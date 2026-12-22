use Test;

# One call site passing arrays of different kinds: the site's remembered plan
# is compared by the argument's type, so each kind must still get its own
# binding (ADR-22989).

plan 8;

role Tagged { method tag { 'tagged' } }

class C {
    has $.n = 1;
    method one { $!n }
    method pick($a) { $a ~~ Array[Int] ?? "Int-array" !! $a ~~ Array ?? "Array" !! "List" }
    method drive($v) { self.one; self.pick($v) }
    method only-ints(Int @a) { @a.elems }
    method ints($v) { self.one; self.only-ints($v) }
    method count(@a) { self.one; @a.elems }
    method outer(@a) { self.one; self.count(@a) }
    method tagged($a) { self.one; $a ~~ Tagged ?? $a.tag !! 'none' }
    method relay($a) { self.one; self.tagged($a) }
}

my $c = C.new;
my @plain = 1, 2, 3;
my Int @typed = 1, 2;
my @composed = 1, 2;
@composed does Tagged;

my @warm = (^600).map: { $c.drive(@plain) };
is @warm.unique.List, ('Array',), 'a plain Array, hot';
is $c.drive(@typed), 'Int-array', 'then a typed one';
is $c.drive((1, 2)), 'List', 'then a List';
is $c.drive($[1, 2]), 'Array', 'then an itemized Array';
is (^10).map({ $c.drive($_ %% 2 ?? @typed !! @plain) }).join(','),
    (("Int-array", "Array") xx 5).flat.join(','), 'alternating';

$c.ints(@typed) for ^600;
dies-ok { $c.ints(@plain) }, 'an untyped array does not pass as Int @a after hot typed calls';

my $sum = 0;
$sum += $c.outer(@plain) for ^600;
is $sum, 1800, 'a nested call passing an @ parameter on';

$c.relay(@plain) for ^600;
is $c.relay(@composed), 'tagged', 'an array with a mixed-in role';
