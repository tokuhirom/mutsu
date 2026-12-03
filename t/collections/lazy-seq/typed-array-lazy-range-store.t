use Test;

plan 9;

# A typed `@` array assigned an unbounded range, or a slip of a lazy list,
# stores it lazily and checks each element as it reifies it, as rakudo does
# (#20119). Each answer below is rakudo 2026.11's.

{
    my Int @t = 1..*;
    is @t[1], 2, 'my Int @t = 1..* stores lazily';
    ok @t.is-lazy, '... and stays lazy';
    is @t.of.raku, 'Int', '... keeping its element type';
    is-deeply @t[^3], (1, 2, 3), '... and reads its elements';
}
{
    my Int @u = |(1..*);
    is @u[1], 2, 'a slip of an unbounded range stores lazily too';
}
throws-like { my Str @s = 1..*; @s[0] }, X::TypeCheck::Assignment,
    'an element of the wrong type fails when it is reified';
throws-like { my Int @t = 'a'..*; @t[0] }, X::TypeCheck::Assignment,
    '... for a Str range too';
throws-like { my Int @t = 1..*; @t[0] = 'x' }, X::TypeCheck::Assignment,
    'an element store is still checked';
throws-like { my int @n = 1..* }, Exception,
    'a native array still refuses a lazy range';
