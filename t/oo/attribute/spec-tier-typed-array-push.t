use Test;

# Hot methods that push onto a typed `@` attribute and that call a method of
# the object an attribute holds run compiled (ADR-22739); every answer below
# must stay the frame's.

plan 17;

class Field { has $.t; }
class Sub is Field { }
class Row {
    has Field @.fields;
    has Str   @.names;
    has int   @.ints;
    has Int   @.nums;
    multi method push(Field $f) { @!fields.push: $f; }
    multi method push(Cool $f)  { @!fields.push: Field.new(t => $f); }
    method name($n) { @!names.push: $n; }
    method both($n) { @!names.push: $n; @!names.push($n); 7 }
    method native($n) { @!ints.push: $n; }
    method num($n) { @!nums.push: $n; }
}
class Csv {
    has Row $.row = Row.new;
    has $.count = 0;
    method !accept(Field $f) returns Bool { $!row.push: $f; True }
    method keep($f) { $!count++; self!accept($f) }
    method swap { $!row = Row.new }
}

my $csv = Csv.new;
my $f = Field.new(t => 1);
my $ok = 0;
$ok++ if $csv.keep($f) for ^3000;
is $ok, 3000, 'every push answers True';
is $csv.row.fields.elems, 3000, '... and lands once';
ok $csv.row.fields[2999] === $f, '... holding the object';
is $csv.count, 3000, '... with the attribute counted once per call';

$csv.keep(Sub.new(t => 2));
is $csv.row.fields.tail.t, 2, 'a subclass instance is accepted';
$csv.swap;
$csv.keep($f);
is $csv.row.fields.elems, 1, 'the attribute is read again after it is replaced';

my $row = Row.new;
my $last;
$last = $row.push($f) for ^2000;
is $last.elems, 2000, 'the push answers the array';
ok $last === $row.fields, '... the attribute itself';
$row.push(5);
is $row.fields.tail.t, 5, 'the other candidate still runs';

$row.name("n$_") for ^1500;
is $row.names.elems, 1500, 'a Str array';
throws-like { $row.name(3) }, X::TypeCheck, 'a value of another type is refused';
is $row.names.elems, 1500, '... and not stored';
$row.both('x') for ^1500;
is $row.names.elems, 4500, 'a sunk push and a used one';
is $row.names[4499], 'x', '... store the value';

$row.native($_) for ^1500;
is $row.ints[1499], 1499, 'a native array';
$row.num($_) for ^1500;
throws-like { $row.num('a') }, X::TypeCheck, 'an Int array refuses a Str';
is $row.nums.sum, 1124250, '... and holds the numbers';
