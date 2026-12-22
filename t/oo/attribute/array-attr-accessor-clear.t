use Test;

# `$obj.attr = ()` through the generated accessor of an `@` attribute
# empties the attribute's own Array in place (its identity, element type and
# `is default` stay), whether or not the attribute is `is rw`.

plan 22;

class Fld { has $.v }
class Row {
    has @.plain;
    has Fld @.fields;
    has Int @.ints is default(7);
    has @.rw is rw;
}

my $r = Row.new(plain => (1, 2, 3), fields => (Fld.new(v => 1),), ints => (4, 5), rw => <a b>);

my $before = $r.plain;
my $res = ($r.plain = ());
is $r.plain.elems, 0, 'untyped @ attribute emptied';
is $r.plain.WHICH, $before.WHICH, 'same container after clearing';
is $res.WHICH, $before.WHICH, 'assignment answers the attribute container';
$r.plain.push(9);
is $r.plain, [9], 'container still usable';

$r.fields = ();
is $r.fields.elems, 0, 'typed @ attribute emptied';
is $r.fields.of.^name, 'Fld', 'element type kept';
throws-like { $r.fields.push(42) }, X::TypeCheck, 'element type still enforced';
$r.fields.push(Fld.new(v => 2));
is $r.fields[0].v, 2, 'typed push after clear';

$r.ints = ();
is $r.ints.elems, 0, 'is default @ attribute emptied';
is $r.ints[3], 7, 'is default kept';

$r.rw = ();
is $r.rw.elems, 0, 'is rw @ attribute emptied';

# A clone shares its Array attributes until a twiddled clone detaches them.
my $a = Row.new(plain => (1, 2));
my $b = $a.clone;
$b.plain = ();
is $a.plain.elems, 0, 'plain clone shares the container';
my $c = Row.new(plain => (1, 2));
my $d = $c.clone(plain => [3, 4]);
$d.plain = ();
is $c.plain, [1, 2], 'twiddled clone does not touch the original';
is $d.plain.elems, 0, 'twiddled clone emptied';

# Subclass and repeated clearing in a loop.
class SubRow is Row { }
my $s = SubRow.new(fields => (Fld.new(v => 1), Fld.new(v => 2)));
for ^3 {
    $s.fields = ();
    $s.fields.push(Fld.new(v => $_));
}
is $s.fields.elems, 1, 'subclass cleared each iteration';
is $s.fields[0].v, 2, 'last push kept';

# A user-defined accessor is called, not bypassed.
class Custom {
    has @!items = 1, 2;
    has $.calls = 0;
    method items() is rw { $!calls++; @!items }
}
my $cu = Custom.new;
$cu.items = ();
is $cu.calls, 1, 'user method runs';
is $cu.items.elems, 0, 'user method container emptied';

# A non-empty assignment keeps working through the general path.
$r.plain = (5, 6);
is $r.plain, [5, 6], 'non-empty assignment';
is $r.plain.WHICH, $before.WHICH, 'still the same container';

# Inside a method, assigning through an accessor on another object.
class Holder {
    has $.row = Row.new(plain => (1, 2, 3));
    method reset() { $!row.plain = (); self }
}
my $h = Holder.new;
is $h.reset.row.plain.elems, 0, 'clear through $!attr.accessor';
is $h.row.plain.push(1).elems, 1, 'usable afterwards';
