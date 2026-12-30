use Test;

# A `state` or `constant` in an inner block hides the variable of its name
# there only (#25682).

plan 11;

{
    my $e = 7;
    "ab" ~~ /a { { state $e = 3 } }/;
    is $e, 7, 'a state in the last block of regex code';
}

{
    my $e = 7;
    my @seen;
    "ab" ~~ /a { if 1 { state $e = 3; @seen.push: $e }; @seen.push: $e }/;
    is-deeply @seen, [3, 7], 'a state in an if';
    is $e, 7, 'the outer variable keeps its value';
}

{
    my $e = 7;
    "ab" ~~ /a { given 1 { state $e = 3 } }/;
    is $e, 7, 'a state in a given';
}

{
    my $e = 7;
    my @seen;
    "ab" ~~ /a { { constant $e = 3; @seen.push: $e }; @seen.push: $e }/;
    is-deeply @seen, [3, 7], 'a constant in an inner block';
    is $e, 7, 'the outer variable keeps its value';
}

{
    my $e = 7;
    my @r = (1, 2).grep({ if 1 { state $e = 3 }; $e == 7 });
    is-deeply @r, [1, 2], 'the block of a grep reads the outer variable';
    is $e, 7, 'and leaves it alone';
}

{
    my @seen;
    my $e = 7;
    for 1..3 { "ab" ~~ /a { { state $e = 3; $e++; @seen.push: $e } }/ }
    is-deeply @seen, [4, 4, 4], 'each pass of the loop has the state of its own regex';
    is $e, 7, 'none of them writes the outer variable';
}

{
    my @seen;
    sub count { "ab" ~~ /a { { state $n = 3; $n++; @seen.push: $n } }/ }
    count for ^3;
    is @seen.elems, 3, 'a state in the regex of a routine runs at each call';
}
