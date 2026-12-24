use Test;

# A declaration in a block nested in a loop, a branch with a phaser or the body
# of gather/map/grep/first leaves the enclosing variable of the same name alone
# (#23440).

plan 23;

# A nested block's declaration is not one of the loop around it: the loop's
# exit leaves what the iterations wrote.
{
    my $x = 0;
    for ^2 { $x++; { my $x = 9; $x.sink } }
    is $x, 2, 'a bare block in a for body';
}
{
    my $x = 0;
    for ^2 { $x++; try { my $x = 9; $x.sink } }
    is $x, 2, 'a try block in a for body';
}
{
    my $x = 0;
    for ^2 { $x++; my $k = do { my $x = 9 } }
    is $x, 2, 'a do block in a for body';
}
{
    my $x = 5;
    for ^2 { { my $x = 9; $x.sink }; my $x = 4; $x.sink }
    is $x, 5, 'a declaration of the body after the nested one';
}
{
    my @x;
    for ^2 { @x.push(1); { my @x = 9 } }
    is-deeply @x, [1, 1], 'an array';
}

# A branch with a phaser is a scope like any other.
{
    my $x = 3;
    if 1 { my $x = 5; $x.sink; LEAVE $x.sink }
    is $x, 3, 'an if branch with a LEAVE';
    if 0 { } else { my $x = 5; $x.sink; ENTER 1 }
    $x++;
    is $x, 4, 'an else branch with an ENTER';
}
{
    my $x = 3;
    sub f { if 1 { my $x = 5; $x.sink; LEAVE $x.sink }; $x++ }
    f;
    is $x, 4, 'an if branch with a LEAVE in a routine';
}

# The bodies of gather, map, grep and first.
{
    my $x = 3;
    my @g = gather { { my $x = 5; take $x }; take $x }
    is-deeply @g, [5, 3], 'gather, after a bare block';
    @g = gather { if 1 { my $x = 5; take $x }; take $x }
    is-deeply @g, [5, 3], 'gather, after an if';
    is-deeply (1, 2).map({ { my $x = 5; $x.sink }; $x + $_ }).List, (4, 5), 'map';
    is-deeply (1, 2).map({ if 1 { my $x = 5; $x.sink }; $x + $_ }).List, (4, 5), 'map, after an if';
    is-deeply (1, 2, 3).grep({ { my $x = 5; $x.sink }; $_ == $x }).List, (3,), 'grep';
    is (1, 2, 3).first({ { my $x = 5; $x.sink }; $_ == $x }), 3, 'first';
}
{
    my $x = 0;
    my @g = gather { for ^3 { $x++; { my $x = 5; $x.sink }; take $x } }
    is-deeply @g, [1, 2, 3], 'gather, a loop that writes the variable';
    is $x, 3, '... and its value after it';
}

# Blocks left by an exception, or that bind the name read-only (#23433).
{
    sub aa { my $x = 5; try { my $x := 3; die }; $x = 12; $x }
    is aa, 12, 'a try block left by an exception';
    sub b { my $x = 5; for ^3 { my $x := 3; next }; $x = 10; $x }
    is b, 10, 'a loop body left by next';
    sub c { my $x = 5; my $v = do { my $x := 3; $x }; $x = 11; "$v $x" }
    is c, '3 11', 'a do block';
    sub d { if 1 { my $x := 3; { my $x = 1; $x = 2 }; $x = 9 } }
    dies-ok { d }, 'the binding is read-only again after a nested block';
    sub ee($p) { { my $p = 3; $p = 9 }; $p = 4 }
    dies-ok { ee 1 }, 'so is a parameter after a bare block';
    sub f($p) { for ^2 { my $p = 3; $p = 9 }; $p = 4 }
    dies-ok { f 1 }, '... after a loop';
    sub i($p is copy) { if 1 { my $p := 3 }; $p = 4; $p }
    is i(1), 4, 'an is copy parameter stays writable';
}
