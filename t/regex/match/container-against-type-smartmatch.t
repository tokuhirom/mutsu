use Test;

plan 22;

# A plain container against a core type, asked repeatedly at one site and
# mixed with containers of other kinds: a remembered answer is given only to
# a container it holds for.
sub kinds($x) {
    (Array:D, List:D, Seq:D, Hash:D, Positional, Associative, Iterable, Cool, Str)\
        .map({ $x ~~ $_ ?? 1 !! 0 }).join
}
sub is-array($x)  { $x ~~ Array:D }
sub is-list($x)   { $x ~~ List:D }
sub is-hash($x)   { $x ~~ Hash:D }
sub is-pos($x)    { $x ~~ Positional }
sub not-array($x) { $x !~~ Array:D }

my @a = 1, 2;
my %h = a => 1;
my Int @typed = 1, 2;
my @shaped[2] = 1, 2;

for ^2 {
    is (@a, (1, 2), %h, 5).map(&is-array).join('|'), 'True|False|False|False', 'Array:D';
    is (@a, (1, 2), %h, 5).map(&is-list).join('|'), 'True|True|False|False', 'List:D';
    is (@a, (1, 2), %h, 5).map(&is-hash).join('|'), 'False|False|True|False', 'Hash:D';
    is (@a, (1, 2), %h, 5).map(&is-pos).join('|'), 'True|True|False|False', 'Positional';
    is (@a, (1, 2), %h, 5).map(&not-array).join('|'), 'False|True|True|True', 'negated';
}
is (@typed, @shaped, @a).map(&is-array).join('|'), 'True|True|True', 'typed and shaped arrays';
is kinds(@a), '110010110', 'an array through a type held in a variable';
is kinds(%h), '000101110', 'a hash through a type held in a variable';

nok is-array(Array), 'a type object is no Array:D';
my $empty = [];
ok is-array($empty), 'an empty array is one';
ok is-array(@a but role { }), 'an array with a role mixed in';

role R { }
sub does-r($x) { $x ~~ R }
is (@a, @a but R, @a).map(&does-r).join('|'), 'False|True|False', 'a role of the program';

class Sub1 is Array { }
is (@a, Sub1.new, @a).map({ $_ ~~ Sub1 }).join('|'), 'False|True|False', 'a subclass of Array';

subset Short of Array where *.elems < 3;
sub short($x) { $x ~~ Short }
is (@a, [1, 2, 3], @a).map(&short).join('|'), 'True|False|True', 'a subset reads the elements';

is (@typed, @a).map({ $_ ~~ Array[Int] }).join('|'), 'True|False', 'a parameterized type';
is (@typed, @a).map({ $_ ~~ Positional[Int] }).join('|'), 'True|False', 'a parameterized role';

{
    class Str1 { method ACCEPTS($x) { $x.elems == 2 } }
    is (@a, [1], @a).map({ $_ ~~ Str1 }).join('|'), 'True|False|True', 'an ACCEPTS of its own';
}
