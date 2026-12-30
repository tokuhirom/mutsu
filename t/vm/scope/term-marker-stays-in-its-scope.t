use Test;

# Whether `\e` can be assigned to is a property of that `\e`: a term of the
# same name in a closure, gather, map or regex code block has its own (#25651).

plan 13;

my \e = 7;
my @blocks = { my (\e, \f) = 8, 9; e } xx 1;

for my $x = 1 -> \e {
    my $s = gather { my (\e, \f) = 8, 9; take e };
    is $s[0], 8, 'a gather with a term of its own';
    e = 2;
    is $x, 2, '... leaves the enclosing one writable';
}
for my $x = 1 -> \e {
    is-deeply (1, 2).map({ my (\e, \f) = $_, 9; e }).List, (1, 2), 'a map with a term of its own';
    e = 2;
    is $x, 2, '... leaves the enclosing one writable';
}
for my $x = 1 -> \e {
    my @s = (3, 1, 2).sort({ my (\e, \f) = $_, 9; e });
    e = 2;
    is $x, 2, 'after a sort';
}
for my $x = 1 -> \e {
    @blocks[0]();
    e = 2;
    is $x, 2, 'after a closure call';
}
for my $x = 1 -> \e {
    'ab' ~~ / a { my (\e, \f) = 8, 9 } <?{ my (\e, \f) = 8, 9; e }> /;
    is e, 1, 'a regex code block with a term of its own';
    e = 2;
    is $x, 2, '... leaves the enclosing one writable';
}
{
    my $x = 1;
    my \r = 5;
    -> \r { for 1..2 { my \r = 7; EVAL q[1] }; r++ }($x);
    is $x, 2, 'a block with a writable term';
    throws-like { r = 3 }, X::Assignment::RO, '... leaves the enclosing one read-only';
}

# The declarations of a regex code block are its own.
{
    my $a = 7;
    my @b = 7;
    'ab' ~~ / a { my ($a, @b) := 1, (2, 3) } /;
    is $a, 7, 'a list declaration in a regex code block, for a scalar';
    is-deeply @b, [7], '... and for an array';
    my grammar G { token TOP { a { my ($a, $c) = 1, 2 } } }
    G.parse('a');
    is $a, 7, '... in a token';
}
