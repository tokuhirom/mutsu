use v6;
use Test;

# Code that runs through an EVAL or a regex writes the variable its scope
# declares, not a variable of that name in a frame that called it (#24533).

plan 14;

is EVAL(q[my $x = 'outer'; my $r = (sub { my $x = 0; "abab" ~~ m:g/ a { $x++ } b /; $x })(); "$x $r"]),
    'outer 2', 'a regex block in a routine called for its value';
is EVAL(q[my $x = 'outer'; my $r = (sub { my $x; "abab" ~~ m:g/ a { $x = 1 } b /; 1 })(); "$x $r"]),
    'outer 1', 'a plain store in the block';
is EVAL(q[my $x = 'outer'; sub f { my $x = 0; "abab" ~~ m:g/ a { $x++ } b /; $x }; f() ~ f() ~ $x]),
    '22outer', 'a named routine, called twice';
is EVAL(q[my $x = 5; sub f { "abab" ~~ m:g/ a { $x++ } b /; $x }; f() ~ ' ' ~ f() ~ ' ' ~ $x]),
    '7 9 9', 'a routine that writes the outer variable';
is EVAL(q[my $x = 5; sub f { "abab" ~~ m:g/ a { $x++ } b / }; my $r = (sub { my $x = 1; f(); $x })(); "$r $x"]),
    '1 7', 'a frame in between has a variable of the same name';

{
    my $x = 9;
    my $inner = EVAL q[my $r = (sub { my $x = 1; EVAL q<$x = 7>; $x })(); "$r $x"];
    is $inner, '7 9', 'an EVAL in a routine of an EVAL';
    is $x, 9, '... leaves the outermost variable';
}
{
    my $x = 9;
    sub f(&c) { my $x = 1; c(); $x }
    is EVAL(q[f({ "aa" ~~ m:g/a { $x++ }/ }) ~ " $x"]), '1 11',
        'a block passed to a routine with a variable of that name';
    is $x, 11, '... writes its own scope';
}

# The two variables hold the same value: nothing but the scope tells them apart.
{
    my $x = 9;
    sub g { EVAL q[$x++]; EVAL q[$x++]; 1 }
    sub k { g() }
    sub f(&c) { my $x = 9; c(); $x }
    is f(&g), 9, 'a sub that writes the outer variable';
    is f(&k), 9, 'the same through another sub';
    is $x, 13, '... both write it';
    is f({ EVAL q[$x++] }), 9, 'a block that does';
    is $x, 14, '... writes it too';
}
