use Test;

# The elements of a `**@a` and a `+@a` are those of an Array: a list among them
# is one item.

plan 14;

{
    sub f(**@s) { @s[0].raku }
    is f((1, 2)), '$(1, 2)', 'a lone list to **@';
    is f([1, 2], 3), '$[1, 2]', 'an array to **@';
    is f({ a => 1 }), '${:a(1)}', 'a hash to **@';
    is f(()), '$( )', 'an empty list to **@';
    is f(1 .. 3), '1..3', 'a range to **@';
}

{
    sub f(+@s) { @s[0].raku }
    is f((1, 2), 3), '$(1, 2)', 'a list to +@';
    is f(((1, 2),)), '$(1, 2)', 'an element of the lone list to +@';
    is f((1, 2)), '1', 'a lone list to +@ is the arguments';
}

{
    my class A {
        method two(**@s) { @s[0].raku }
        method one(+@s) { @s[0].raku }
    }
    is (^3).map({ A.two((1, 2)) }).unique, ('$(1, 2)',), 'a method with **@, called again';
    is (^3).map({ A.one((1, 2), 3) }).unique, ('$(1, 2)',), 'a method with +@, called again';
}

{
    sub f(**@s) {
        my @x = @s[0];
        my $rounds = 0;
        $rounds++ for @s[0];
        @x.elems, $rounds
    }
    is-deeply f((1, 2), (3, 4)), (1, 1), 'such an element is assigned and looped over as one';
}

{
    sub f(**@s) { @s }
    is-deeply f((1, 2), 3), [(1, 2), 3], 'the array itself shows no $';
    my @a = 1, 2;
    sub g(**@s) { @s[0].push(3) }
    g(@a);
    is-deeply @a, [1, 2, 3], 'an array argument is still the array of the caller';
    sub h(**@s is raw) { @s[0].raku }
    is h((1, 2)), '(1, 2)', 'is raw keeps the bare list';
}
