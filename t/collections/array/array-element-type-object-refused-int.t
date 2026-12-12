use Test;

# A native array element (`my int @a`) holds a native value, and a type object
# boxes none: rakudo refuses the store, as it refuses a `Nil` (#21189), with
# each operation's own wording (#21395). An array of a non-native type keeps
# a type object as an ordinary element. Expected answers are rakudo 2026.11's.

plan 18;

sub refusal(&code) {
    try { code() };
    $!
}

{
    my int @d = 1, 2;
    my $e = refusal { @d = 1, Any };
    is $e.message, 'Cannot unbox a type object (Any) to an int.',
        'a list assignment with a type object element is refused';
    is-deeply @d.List, (1, 2), '... and leaves the array unchanged';

    $e = refusal { @d.push(Int) };
    isa-ok $e, X::TypeCheck, 'push of a type object throws X::TypeCheck';
    is $e.message, 'Type check failed in push to int array; expected int but got Int (Int)',
        '... with the push wording';
    ok $e.got === Int, '... whose .got is the type object';
    is-deeply @d.List, (1, 2), '... and stores nothing';

    is refusal({ @d[0] = Int }).message,
        'Type check failed in assignment to int array element #0; expected int but got Int (Int)',
        'an element assignment names the element';
    is @d[0], 1, '... and leaves it unchanged';

    is refusal({ @d.append(3, Int) }).message, 'Cannot unbox a type object (Int) to int.',
        'append says "to int."';

    is refusal({ @d.STORE((1, Int)) }).message, 'Cannot unbox a type object (Int) to an int.',
        'STORE refuses it as a list assignment does';
}

{
    is refusal({ my int @e = Any, 1 }).message, 'Cannot unbox a type object (Any) to an int.',
        'a declaration initializer is refused too';
}

{
    my num @n = 1e0;
    is refusal({ @n.push(Num) }).message,
        'Type check failed in push to num array; expected num but got Num (Num)',
        'a num array refuses a pushed Num type object';
    is refusal({ @n.unshift(Num) }).message,
        'Type check failed in unshift to num array; expected num but got Num (Num)',
        '... and an unshifted one';
    my str @s = 'a';
    is refusal({ @s.push(Str) }).message,
        'Type check failed in push to str array; expected str but got Str (Str)',
        'a str array refuses a pushed Str type object';
}

{
    my @u;
    @u.push(Int);
    @u = 1, Any, Int;
    is @u.raku, '[1, Any, Int]', 'an untyped Array keeps type object elements';
    my Int @t;
    @t.push(Int);
    @t[1] = Int;
    is @t.raku, 'Array[Int].new(Int, Int)', 'an Int Array keeps the Int type object';
    my @p;
    @p[2] = Str;
    is @p[2].raku, 'Str', 'an element assignment of a type object is stored';
    my @q = 1;
    @q.push(Nil);
    is @q.raku, '[1, Any]', 'a pushed Nil still decays to the default';
}
