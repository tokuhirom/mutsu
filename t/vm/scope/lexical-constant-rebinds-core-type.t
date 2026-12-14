use Test;

plan 7;

# A lexical `constant` that rebinds a core type name (`my constant Int =
# Str`) is what that name means in a signature declared in its scope (#21605).
{
    my constant Int = Str;
    sub f($a --> Int) { $a }
    is f("x"), 'x', 'a return constraint takes the rebound type';
    dies-ok { f(42) }, 'and refuses the core type';
}

{
    my constant Int = Str;
    sub g(Int $x) { $x }
    is g("y"), 'y', 'a parameter constraint takes the rebound type';
    my $n = 42;
    dies-ok { g($n) }, 'and refuses the core type';
    is &g.signature.gist, '(Str $x)', 'the signature names the rebound type';
}

# The rebinding is lexical: a routine outside the block keeps the core type.
sub k(Int $x) { $x }
{ my constant Int = Str; }
is k(5), 5, 'a routine outside the block still takes the core type';
is &k.signature.gist, '(Int $x)', 'and its signature names it';
