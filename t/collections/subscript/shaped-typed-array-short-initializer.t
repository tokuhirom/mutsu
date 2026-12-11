use v6;
use Test;

# A short list initializing a typed shaped array leaves the remaining cells
# holding the element type object, as a declaration without an initializer
# does (#20966, Colorizable).

plan 8;

{
    my Int @c[3] = (1, 2);
    is @c.raku, 'Array[Int].new(:shape(3,), [1, 2, Int])', 'the unset cell holds Int';
    nok @c[2]:exists, 'the unset cell does not exist';
    ok @c[1]:exists, 'an assigned cell exists';
}

{
    my Int @d[3] = ();
    is @d.raku, 'Array[Int].new(:shape(3,), [Int, Int, Int])', 'an empty initializer leaves every cell Int';
}

{
    my Str @s[2] = 'a',;
    is @s.raku, 'Array[Str].new(:shape(2,), ["a", Str])', 'a Str shaped array pads with Str';
}

{
    my Int @colors[3] = ''.split(';', :skip-empty)».Int;
    is @colors.raku, 'Array[Int].new(:shape(3,), [Int, Int, Int])', 'the Colorizable split-colors form';
}

{
    throws-like { my Int @e[3] = 1, Any }, X::TypeCheck::Assignment,
        'a written Any element still fails the type check';
    throws-like { my Int @f[2] = 1, 2, 3 }, Exception,
        'too many elements still die';
}
