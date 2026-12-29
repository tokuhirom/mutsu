use Test;

# The slurpy parts of a sub-signature follow the rules of a routine's slurpies,
# in a routine as in the pointy block of a `for`, `given` or `if`.

plan 5;

subtest '`*@rest` takes a List among the elements apart' => {
    sub f(($a, *@r)) { @r }
    is-deeply f((1, (2, 3))), [2, 3], 'a List in a List';
    my @a = 1, 2;
    is-deeply f((0, @a, 4)), [1, 2, 4], 'an array variable in a List';
    is-deeply f([1, [2, 3]]), [[2, 3],], 'an element of an Array is one item';
    for ((1, (2, 3)),) -> ($a, *@r) { is-deeply @r, [2, 3], 'in a `for`' }
    given (1, 2..4) -> ($a, *@r) { is-deeply @r, [2, 3, 4], 'in a `given`' }
    sub g(($a, **@r)) { @r }
    is-deeply g((1, (2, 3))), [(2, 3),], '`**@rest` does not';
}

subtest '`+@rest`' => {
    sub f((+@p)) { @p }
    is-deeply f([1, 2]), [1, 2], 'every element';
    is-deeply f(((1, 2),)), [1, 2], 'a lone List is taken apart';
    is-deeply f(((1, 2), 3)), [(1, 2), 3], 'one of several is not';
    given [1, 2] -> (+@p) { is-deeply @p, [1, 2], 'in a `given`' }
    given (1, 2) -> (+p) { is-deeply p, (1, 2), '`+rest` is a List' }
}

subtest 'a raw slurpy is the List of the containers' => {
    sub f((*@p is raw)) { @p[0] = 9; @p }
    my @a = 1, 2;
    is-deeply f(@a), (9, 2), 'a List';
    is-deeply @a, [9, 2], 'whose elements are those of the array';
    my @b = 3, 4;
    is-deeply f((@b, 5)), (9, 4, 5), 'an array in a List';
    is-deeply @b, [9, 4], 'gives its containers as well';
}

subtest 'a pair in a list is a named part' => {
    my $message = / "'k'" /;
    throws-like { for ((1, (k => 2)),) -> ($p, $q?) { } }, Exception, 'in a `for`', :$message;
    throws-like { given (1, (k => 2)) -> ($p, *@r) { } }, Exception, 'in a `given`', :$message;
    throws-like { if (1, (k => 2)) -> ($p, $q) { } }, Exception, 'too few are left',
        message => /'expected 2 arguments but got 1'/;
    for ((1, (k => 2)),) -> ($p, :$k) { is $k, 2, 'a named parameter takes it' }
}

subtest '`is rw` on a part that may be left out' => {
    for 'given %h -> (:$k is rw) { }', 'given 1 -> $k? is rw { }' -> $code {
        throws-like "my %h; $code", X::Trait::Invalid, $code;
    }
    my %h = k => 1;
    given %h -> (:$k! is rw) { $k++ }
    is %h<k>, 2, 'a required one binds the container';
}
