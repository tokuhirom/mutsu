use Test;

# `-> ($a is rw, $b)` takes an item of the list by its container: an item
# that is a plain value is refused before the body runs.

plan 15;

sub message(&code) {
    CATCH { default { return .message.lines.join(' ') } }
    code();
    'accepted'
}

sub refused($name, $gist, $type) {
    "Parameter '$name' expects a writable container (variable) as an argument, but got '$gist' ($type) as a value without a container."
}

is message({ for ((1, 2),) -> ($a is rw, $b) { } }), refused('$a', 1, 'Int'), 'a value in a List';
is message({ for ((1, 2), (3, 4)) -> ($a, $b is rw) { } }), refused('$b', 2, 'Int'), 'the second part';
is message({ given (1, 2) -> ($a is rw, $b) { } }), refused('$a', 1, 'Int'), 'given';
is message({ for ((1, 2),) <-> ($a, $b) { } }), refused('<anon>', '(1 2)', 'List'), 'a <-> block names the whole pattern';
{
    my @v = 1, 2;
    is message({ for ((@v, 1),) -> ($a is rw, $b) { } }), refused('$a', '[1 2]', 'Array'), 'an array variable is no Scalar';
    is message({ for (@v,) X (1,) -> ($a is rw, $b) { } }), refused('$a', '[1 2]', 'Array'), '... from X';
    is @v, [1, 2], 'the array is as it was';
}

{
    my @a = [1, 2], [3, 4];
    for @a -> ($x is rw, $y) { $x = 9 }
    is @a.raku, '[[9, 2], [9, 4]]', 'the elements of an Array';
}
{
    my @a = 1, 2, 3, 4;
    for @a.rotor(2) -> ($x is rw, $y is rw) { ($x, $y) = $y, $x }
    is @a.raku, '[2, 1, 4, 3]', 'the rows of .rotor';
    for @a.rotor(2) -> ($x is rw, Int $y) { $x = 9 }
    is @a.raku, '[9, 1, 9, 3]', '... with a typed part';
}
{
    my ($x, $y) = 1, 2;
    for (($x, 2),) -> ($a is rw, $b) { $a = 9 }
    is $x, 9, 'a variable in a List';
    given ($x, $y) -> ($a, $b is rw) { $b = 8 }
    is $y, 8, 'given with variables';
}
{
    my @a = 1, 2;
    my @b = 3, 4;
    for @a Z @b -> ($x is rw, $y) { $x = $y }
    is @a, [3, 4], 'the rows of Z';
}
{
    my %h = a => 1;
    for %h -> (:$key, :$value! is rw) { $value++ }
    is %h<a>, 2, 'the value of a Pair';
    for ((1, 2),) -> ($a is copy, $b) { $a = 3; is $a, 3, 'is copy takes a value' }
}
