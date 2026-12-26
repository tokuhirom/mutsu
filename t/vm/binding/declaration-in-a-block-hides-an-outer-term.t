use Test;

# A type or package that a block declares, `my` or not, hides a sigilless name
# of its spelling from around the block, until the block ends (#24254).

plan 14;

{
    my \x = 5;
    {
        class x { method m { 7 } }
        is x.^name, 'x', 'a class';
        is x.m, 7, '... and its method';
        { is x.m, 7, '... from a block inside' }
    }
    is x, 5, 'the name around it is back after the block';
}
{
    my \y = 5;
    { role y { method m { 7 } }; is y.m, 7, 'a role' }
    is y, 5, '... and after it';
}
{
    my \z = 5;
    { module z { our sub m { 7 } }; is z.^name, 'z', 'a module'; is z::m(), 7, '... and its sub' }
    is z, 5, '... and after it';
}
{
    my \e = 5;
    { our enum e <a b>; is e.^name, 'e', 'an enum' }
    is e, 5, '... and after it';
}
{
    my \s = 5;
    { subset s of Int; ok 3 ~~ s, 'a subset'; nok 'a' ~~ s, '... which checks its values' }
    is s, 5, '... and after it';
}
