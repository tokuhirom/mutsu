use Test;

# Code compiled apart from the scopes around it, a regex code block or a
# `where` clause: what a nested block declares there never writes the variable
# of an enclosing scope that has the same name.

plan 21;

{
    my $e = 7;
    ok 'ab' ~~ /a { for 1 { constant $e = 3 } }/, 'a constant in a loop of a regex code block';
    is $e, 7, 'leaves the outer variable';
    'ab' ~~ /a { while 1 { state $e = 3; last } }/;
    is $e, 7, 'a state variable in a while';
    my $o = 7;
    'ab' ~~ /a { for 1 { our $o = 3 } }/;
    is $o, 7, 'an our variable';
    'ab' ~~ /a <?{ for 1 { state $e = 3 }; True }>/;
    is $e, 7, 'a state variable in an assertion';
}

{
    my $e = 7;
    my $seen = '';
    'ab' ~~ /a { for 1..3 { state $e = 3; $e++; $seen ~= $e } }/;
    is $seen, '456', 'the state variable keeps its value between the passes';
    is $e, 7, 'and is not the outer one';
}

{
    my @e = 7, 8;
    'ab' ~~ /a { for 1 { state @e = 3 } }/;
    is-deeply @e, [7, 8], 'a state array';
}

{
    my $e = 7;
    grammar G { token TOP { a { for 1 { state $e = 3 } } } }
    ok G.parse('a'), 'a state variable in a token';
    is $e, 7, 'leaves the outer variable';
}

my @file = 7, 8;
my $file-seen;
sub in-do($p where { do { my @file = 3; 1 }; $file-seen = @file.elems; 1 }) { 1 }
in-do(1);
is $file-seen, 2, 'after a do block with a `my @file` in a where, @file is the outer one';
is-deeply @file, [7, 8], 'which was not written';
in-do(2);
is-deeply @file, [7, 8], 'nor in a second call';

my %file = a => 1;
sub in-if($p where { if 1 { my %file = b => 2 }; $file-seen = %file<a>; 1 }) { 1 }
in-if(1);
is $file-seen, 1, 'the same for a hash in an if';
is-deeply %file, %(a => 1), 'which was not written';

{
    my @e = 7, 8;
    my $seen;
    sub nested($p where { do { my @e = 3 }; $seen = @e.raku; 1 }) { 1 }
    nested(1);
    is $seen, '[7, 8]', 'the outer array is a variable of a block';
}

{
    my $x = 1;
    my \e = my $y;
    { my \e = $x.VAR };
    e<a> = 9;
    is-deeply $y, %(a => 9).item, 'a term is writable after a nested one bound to .VAR';
}

{
    my (%g, @a);
    my %h = k => 1;
    my \e = (%g<n> := %h<k>);
    e = 9;
    is %h<k>, 9, 'a term bound to the bind of an element to an element';
    my @b = 1, 2;
    my \f = (@a[0] := @b[5]);
    f = 9;
    is @b[5], 9, 'to an element that did not exist';
    my $x = 5;
    my \g = (@a[1] := (1 ?? $x !! 2));
    g = 9;
    is $x, 9, 'to what a conditional chose';
    sub value { 5 }
    my \v = (@a[2] := value());
    dies-ok { v = 9 }, 'to a value that a routine returned';
}
