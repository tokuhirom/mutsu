use Test;

# `Array.ASSIGN-POS` stores through the ArrayData store primitive, so a `Nil`
# restores the array's own default (ADR-0049, ADR-19506).
plan 6;

{
    my @a = 1, 2;
    @a.ASSIGN-POS(0, Nil);
    is @a[0].raku, 'Any', 'untyped: Nil stores Any';
}

{
    my @a is default(9);
    @a.ASSIGN-POS(1, Nil);
    is @a.raku, '[9, 9]', 'is default(9): Nil stores the default, the gap reads it';
    nok @a[0]:exists, 'the gap stays a hole';
    ok @a[1]:exists, 'the stored element exists';
}

{
    my Int @a = 1;
    @a.ASSIGN-POS(0, Nil);
    is @a[0].raku, 'Int', 'typed: Nil stores the type object';
}

{
    my @a = 1, 2;
    is @a.ASSIGN-POS(1, 5), 5, 'a plain value is stored and answered';
}
