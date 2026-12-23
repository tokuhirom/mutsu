use Test;

# A block whose last statement names its own `$` variable hands out that
# variable's container, whatever the variable holds (#23246).

plan 18;

my &f = -> $a { my $x = $a; $x };

for 'a List' => (1, 2), 'an Array' => [1, 2], 'a Hash' => { a => 1 },
    'an object' => Date.new('2026-12-23'), 'a Block' => (-> $n { $n }),
    'an IO::Path' => 'a'.IO, 'an Int' => 5 {
    my $r := f(.value);
    $r = 'new';
    is $r, 'new', "{.key}: the container takes an assignment";
}

is f((1, 2)).VAR.^name, 'Scalar', 'the container is a Scalar';

# Each call has a variable of its own.
{
    my $first := f([1, 2]);
    my $second := f([1, 2]);
    $first = 5;
    is-deeply $second, $[1, 2], 'another call is not affected';
}

# As a value nothing changes.
is-deeply f([1, 2]), $[1, 2], 'the value of an Array';
is f((1, 2)).elems, 2, 'the elements of a List';
{
    my @a = 0, f((1, 2)), 3;
    is @a.elems, 3, 'a List stays one item';
}
is-deeply (^2).map(-> $i { my $x = [$i]; $x }).List, ($[0], $[1]), 'map over blocks';

# A name that is no Scalar.
{
    my &bound = { my $x := [1, 2]; $x };
    is bound().VAR.^name, 'Array', 'a $ bound to an Array is that Array';
    my &array = { my @x = 1, 2; @x };
    isnt array().VAR.^name, 'Scalar', 'an @ variable is its Array';
}
{
    my %a;
    sub leaf(\c) is rw { c }
    sub hop(\c) is rw { return-rw leaf(c) }
    hop(%a) = { z => 1 };
    is-deeply %a, { z => 1 }, 'a sigilless alias of a % variable names the Hash';
}

# An outer variable.
{
    my $o = [1, 2];
    my &g = { $o };
    my $r := g();
    $r = 7;
    is $o, 7, 'an outer $ holding an Array';
}
{
    my &typed = { my Array $x = [1, 2]; $x };
    my $r := typed();
    throws-like { $r = 5 }, X::TypeCheck::Assignment, 'the declared type travels along';
}
