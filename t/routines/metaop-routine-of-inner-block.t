use Test;

# A hyper or a reduction over `[&f]` calls the `&f` in scope, also when an
# outer block of the same routine has one (#23999).

plan 16;

my &f = sub ($a, $b) { "outer" };
{
    my &f = sub ($a, $b) { "inner" };
    my @a = 1, 2;
    is-deeply (@a >>[&f]>> 3), ['inner', 'inner'], 'hyper';
    is ([[&f]] 1, 2, 3), 'inner', 'reduction';
    is-deeply ([\[&f]] 1, 2, 3).List, (1, 'inner', 'inner'), 'triangle reduction';
    is ([R[&f]] 1, 2), 'inner', 'reversed reduction';
    is-deeply (@a Z[&f] 3, 4).List, ('inner', 'inner'), 'zip';
    is (1 R[&f] 2), 'inner', 'reverse';
    {
        my &f = sub ($a, $b) { "innermost" };
        is ([[&f]] 1, 2), 'innermost', 'two blocks down';
    }
    is ([[&f]] 1, 2), 'inner', 'and back';
    @a >>[&f]=>> 3;
    is-deeply @a, ['inner', 'inner'], 'hyper assignment';
}
is ([[&f]] 1, 2), 'outer', 'the outer one after the block';
is-deeply ((1, 2) >>[&f]>> 3), ('outer', 'outer'), 'and in a hyper';

{
    my &f = sub (\a, \b) { a = b };
    my $x = 1;
    my $ = $x >>[&f]>> 5;
    is $x, 5, 'a routine that writes its left operand';
}

{
    my &f = sub ($a, $b) { $a * $b };
    my @s = [\[&f]] 1..*;
    is-deeply @s[^5].List, (1, 2, 6, 24, 120), 'a lazy triangle reduction';
}

sub lazily(&f) { [\[&f]] 1..* }
is-deeply lazily(-> $a, $b { $a * $b })[^5].List, (1, 2, 6, 24, 120),
    'a lazy triangle reduction read outside its routine';

sub g($a, $b) { "outer$a$b" }
{
    sub g($a, $b) { "inner$a$b" }
    is-deeply ([\[&g]] 1, 2, 3).List, (1, 'inner12', 'innerinner123'),
        'a triangle reduction over an inner sub';
}

{
    my &infix:<+> = sub ($a, $b) { "o" };
    {
        my &infix:<+> = sub ($a, $b) { "i" };
        is ([+] 1, 2) ~ ((1, 2) >>+>> 3).join, 'iii', 'an operator lexical';
    }
}
