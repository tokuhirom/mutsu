use Test;

# A native array element (`my int @a`) is not a Scalar container, so a `Nil`
# stored into it has no default to restore: rakudo refuses the store instead of
# decaying it to the native zero (#21189). A *read* of a missing element still
# answers the zero, and a slice store still leaves it, as rakudo's does.

plan 24;

sub refusal(&code) {
    try { code() };
    $!
}

{
    my int @d = 1, 2;
    my $e = refusal { @d[0] = Nil };
    isa-ok $e, X::TypeCheck, '@d[0] = Nil on an int array throws X::TypeCheck';
    is $e.message,
        'Type check failed in assignment to int array element #0; expected int but got Nil (Nil)',
        '... with the element-assignment wording';
    is-deeply @d.List, (1, 2), '... and leaves the element unchanged';

    is refusal({ @d[5] = Nil }).message,
        'Type check failed in assignment to int array element #5; expected int but got Nil (Nil)',
        'a store past the end is refused too';
    is @d.elems, 2, '... without growing the array';

    my $i = 1;
    is refusal({ @d[$i] = Nil }).message,
        'Type check failed in assignment to int array element #1; expected int but got Nil (Nil)',
        'a variable index names the element';
    is refusal({ @d[*-1] = Nil }).message,
        'Type check failed in assignment to int array element #1; expected int but got Nil (Nil)',
        'a WhateverCode index names the resolved element';
}

{
    my int @d = 1, 2;
    is refusal({ @d.ASSIGN-POS(0, Nil) }).message,
        'Type check failed in assignment to int array element #0; expected int but got Nil (Nil)',
        'ASSIGN-POS refuses a Nil';
    is refusal({ @d.push(Nil) }).message,
        'Type check failed in push to int array; expected int but got Nil (Nil)',
        'push refuses a Nil';
    is refusal({ @d.unshift(Nil) }).message,
        'Type check failed in unshift to int array; expected int but got Nil (Nil)',
        'unshift refuses a Nil';
    is refusal({ @d.append(Nil) }).message,
        'Cannot unbox a type object (Nil) to int.',
        'append refuses a Nil';
    is refusal({ @d.prepend(Nil) }).message,
        'Cannot unbox a type object (Nil) to int.',
        'prepend refuses a Nil';
    is refusal({ @d = 1, Nil }).message,
        'Cannot unbox a type object (Nil) to an int.',
        'a list assignment with a Nil element is refused';
    is refusal({ @d.STORE((1, Nil)) }).message,
        'Cannot unbox a type object (Nil) to an int.',
        'STORE with a Nil element is refused';
    is refusal({ my int @e = 1, Nil }).message,
        'Cannot unbox a type object (Nil) to an int.',
        'a declaration initializer with a Nil element is refused';
    is-deeply @d.List, (1, 2), 'none of the refused stores changed the array';
}

{
    my uint8 @u = 1;
    is refusal({ @u.push(Nil) }).message,
        'Type check failed in push to uint array; expected uint8 but got Nil (Nil)',
        'a sized unsigned array names the uint family and the element type';
    my num @n = 1e0;
    is refusal({ @n[0] = Nil }).message,
        'Type check failed in assignment to num array element #0; expected num but got Nil (Nil)',
        'a num array refuses a Nil';
    is refusal({ @n.append(Nil) }).message,
        'Cannot unbox a type object (Nil) to a num.',
        'a num append refuses a Nil';
    my str @s = <a b>;
    is refusal({ @s.ASSIGN-POS(1, Nil) }).message,
        'Type check failed in assignment to str array element #1; expected str but got Nil (Nil)',
        'a str array refuses a Nil';
}

{
    my int @r;
    is @r[4], 0, 'a read of a missing int element is still 0';
    my num @n;
    @n[2] = 1e0;
    is-deeply @n.List, (0e0, 0e0, 1e0), 'a grown num array fills with 0e0';
    my int @z = 1, 2;
    @z[0, 1] = Nil, 5;
    is-deeply @z.List, (0, 5), 'a slice store leaves the zero, as rakudo does';
}

sub through-param(int @a) { refusal { @a[0] = Nil } }
{
    my int @d = 1, 2;
    is through-param(@d).message,
        'Type check failed in assignment to int array element #0; expected int but got Nil (Nil)',
        'an int array parameter refuses a Nil';
}
