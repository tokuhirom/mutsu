use Test;

# A `gather` that writes a captured variable writes the one it captured, not a
# variable of the same name in the routine that pulls it (#24395).

plan 13;

sub all($n, $s) { $s.eager; $n }
sub first-one($n, $s) { $s[0]; $n }
sub copied($n is copy, $s) { $s.eager; $n }
sub looped($n, $s) { my @seen; for $s.list { @seen.push: $n }; @seen.join(' ') }
sub joined(@n, $s) { $s.eager; @n.join(' ') }

{
    my $n = 6;
    is all(3, gather { $n = 1; take 1 }), 3, 'a full pull spares the parameter';
    is $n, 1, '... and writes the captured variable';
}
{
    my $n = 6;
    is first-one(3, gather { $n = 2; take 1; $n = 3; take 2 }), 3, 'so does an element read';
    is $n, 2, '... which runs the body up to there';
}
{
    my $n = 6;
    is copied(3, gather { $n = 1; take 1 }), 3, 'an `is copy` parameter';
    is $n, 1, '... beside the captured variable';
}
{
    my $n = 6;
    is looped(3, gather { $n++; take 1; $n++; take 2 }), '3 3', 'a `for` over it';
    is $n, 8, '... with both writes';
}
{
    my Int $n = 6;
    is all(3, gather { $n = 1; take 1 }), 3, 'a typed variable';
    is $n, 1, '... is written';
}
{
    my @n = 6;
    is joined([3], gather { @n = 1; take 1; @n = 3, 4 }), '3', 'an array';
    is @n.join(' '), '3 4', '... is written';
}

sub quiet($n, &c) { my $r = try c().raku; $n }
is quiet(3, { my $n = 6; gather { $n = 1; take 1 } }), 3, 'a constant elsewhere is not read';
{ constant $n = 5; }
