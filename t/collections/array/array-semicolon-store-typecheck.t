use Test;

# A multi-dimensional store (`@a[i;j] = v`) type-checks the level it
# autovivifies against the enclosing container's element type, and the leaf
# value against the receiving container's, before anything is written.
# Expected values are rakudo 2026.11's (#21033).

plan 12;

my subset U of Int where * > 5;

{
    my U @aa;
    throws-like { @aa[1;0] = 1 }, X::TypeCheck,
        message => 'Type check failed for an element of @aa[1]; expected U but got Array ([])',
        'vivified level checked against a subset element type';
    is @aa.raku, 'Array[U].new()', 'a failed store writes nothing';
}

{
    my Int @aa;
    throws-like { @aa[0;0] = 1 }, X::TypeCheck,
        message => 'Type check failed for an element of @aa[0]; expected Int but got Array ([])',
        'vivified level checked against Int';
    throws-like { @aa[1;0,1] = 1, 2 }, X::TypeCheck,
        message => 'Type check failed for an element of @aa[1]; expected Int but got Array ([])',
        'a slice store checks the vivified level too';
}

{
    my subset D where { die "u" };
    my D @aa;
    throws-like { @aa[1;0] = 1 }, X::AdHoc, message => 'u',
        'an exception from the where clause propagates';
}

{
    my Array @aa;
    @aa[1;0] = 1;
    is @aa.raku, 'Array[Array].new(Array, $[1])', 'an accepted level is stored; the gap is the element type';
}

{
    my @aa = [1, 2], Array[Int].new(1);
    throws-like { @aa[1;0] = "x" }, X::TypeCheck::Assignment,
        message => 'Type check failed in assignment; expected Int but got Str ("x")',
        'the leaf is checked against an existing typed inner array';
    @aa[1;0] = 7;
    is @aa[1][0], 7, 'a matching leaf is stored';
}

{
    my Int %h;
    throws-like { %h{"a";"b"} = 1 }, X::TypeCheck,
        message => q[Type check failed for an element of %h{'a'}; expected Int but got Hash ({})],
        'associative vivified level checked against the element type';
    is %h.raku, '(my Int %)', 'the hash is untouched';
}

{
    my Hash %h;
    %h{"a";"b"} = 1;
    is %h.raku, '(my Hash % = :a(${:b(1)}))', 'an accepted associative level is stored';
}

{
    my @aa;
    @aa[1;0] = 1;
    is @aa.raku, '[Any, [1]]', 'an untyped array is unaffected';
}
