use Test;

# A BEGIN sees an unboxed lexical at its zero, and what it stores there is gone
# when the program runs (#23445).

plan 16;

my @seen;
{
    my int $n = 3;
    BEGIN { @seen.push: $n }
    is-deeply @seen[0], 0, 'an int in a block';
    is $n, 3, '... and its value at run time';
}
{
    my int $n;
    my sub a { $n }
    BEGIN { @seen.push: a() }
    is-deeply @seen[1], 0, 'read through a sub';
    is $n, 0, '... and at run time';
}
{
    my num $n;
    my str $s;
    BEGIN { @seen.push: $n, $s ~ 'x' }
    is-deeply @seen[2], 0e0, 'a num';
    is-deeply @seen[3], 'x', 'a str';
}
{
    my int $n;
    BEGIN { $n = 4; @seen.push: $n }
    BEGIN { @seen.push: $n }
    is-deeply @seen[4], 4, 'a store is seen by its own BEGIN';
    is-deeply @seen[5], 0, '... not by the next one';
    is $n, 0, '... nor at run time';
}
{
    my int $n = 1;
    my $c = BEGIN { $n + 1 };
    is $c, 1, 'the value of a BEGIN';
}
{
    my int $n = 4;
    my constant C = $n + 1;
    is C, 1, 'a constant';
}
sub f { my int $n = 2; BEGIN { @seen.push: $n }; $n }
is f(), 2, 'a routine\'s lexical';
is-deeply @seen[6], 0, '... at BEGIN time';
class K { my int $n = 5; BEGIN { @seen.push: $n }; method m { $n } }
is K.m, 5, 'a class body\'s lexical';
is-deeply @seen[7], 0, '... at BEGIN time';
{
    my Int $n;
    BEGIN { $n = 4 }
    is $n, 4, 'a boxed one keeps what a BEGIN stored';
}
