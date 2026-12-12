use Test;

# `Array.STORE` is list assignment into the array: a stored `Nil` element
# restores the array's own default, as `@a = ...` does (ADR-0049, #21121).
plan 8;

{
    my @a = 1, 2;
    @a.STORE((Nil, 3));
    is @a[0].raku, 'Any', 'untyped array: Nil element stores Any';
    is @a[1], 3, 'the other element is stored';
}

{
    my @a is default(7) = 1, 2;
    @a.STORE((Nil, 3));
    is @a.raku, '[7, 3]', 'is default(7): Nil element stores the default';
}

{
    my Int @a = 1, 2;
    @a.STORE((Nil, 3));
    is @a[0].raku, 'Int', 'typed array: Nil element stores the type object';
}

{
    my @a;
    @a.STORE(Nil);
    is @a.raku, '[Any]', 'a bare Nil stores one Any element';
}

{
    my @a is default(5);
    @a.STORE((Nil, Nil));
    is @a.raku, '[5, 5]', 'every Nil element decays';
    is @a.elems, 2, 'decayed elements are present';
}

{
    my $l = (1, 2);
    is $l.STORE((Nil, 3), :INITIALIZE).raku, '(Nil, 3)',
        'a List initialised by STORE keeps its Nil';
}
