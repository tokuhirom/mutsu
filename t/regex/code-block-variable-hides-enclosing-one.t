use Test;

plan 20;

# A block nested in the code of a regex, a `where` clause or a default has its
# own variables: the one of the enclosing scope keeps its value.

{
    my $e = 7;
    "ab" ~~ /a { { my $e = 1; $e } }/;
    is $e, 7, 'a bare block';
    "ab" ~~ /a { { my $e = 1; } }/;
    is $e, 7, 'one that ends in a declaration';
    "ab" ~~ /a { { my $e; } }/;
    is $e, 7, 'one without an initializer';
    "ab" ~~ /a { if 1 { my $e = 1; $e = 2 } }/;
    is $e, 7, 'an `if`';
    "ab" ~~ /a { for 1..2 { my $e = 1; $e++ } }/;
    is $e, 7, 'a `for`';
    "ab" ~~ /a { { my ($e, $f) = 1, 2; } }/;
    is $e, 7, 'a list declaration';
    "ab" ~~ /a { given 1 { my $e = 3 } }/;
    is $e, 7, 'a `given`';
    "ab" ~~ /a { { my $e = 1; my &c = { $e++ }; c() } }/;
    is $e, 7, 'a variable that a closure captures';
    is EVAL(q[$e]), 7, 'an EVAL sees the enclosing variable, too';
}
{
    my $e = 7;
    "ab" ~~ /a { { my $e = 1; $e }; $e++ }/;
    is $e, 8, 'code after the block writes the enclosing variable';
    "ab" ~~ /a { if 1 -> $e { $e.so }; $e++ }/;
    is $e, 9, '... after an `if` with a parameter';
    "ab" ~~ /a { for 1..3 -> $e { $e.so }; $e++ }/;
    is $e, 10, '... after a `for` with one';
}
{
    my $e = 7;
    is "ab".subst(/a { { my $e = 1; } }/, { { my $e = 2; }; $e++; "z" }), 'zb', 'a substitution';
    is $e, 8, '... writes the enclosing variable';
}
{
    my Int $e = 7;
    "ab" ~~ /a { for 1..3 { my Str $e = "x"; $e ~= "y" }; $e++ }/;
    is $e, 8, 'a variable of another type';
}
{
    my @e = 7;
    my %e = a => 7;
    "ab" ~~ /a { { my @e = 3; my %e = b => 4; } }/;
    is-deeply @e, [7], 'an array';
    is-deeply %e, {a => 7}, 'a hash';
}
{
    my $e = 7;
    subset S where { { my $e = 1; }; $e++; 1 };
    ok 1 ~~ S, 'a `where` clause';
    is $e, 8, '... writes the enclosing variable';
}
{
    my $e = 7;
    my @r = (1..3).map({ { my $e = $_; } });
    is "@r[] $e", '1 2 3 7', 'the block of a `map`';
}
