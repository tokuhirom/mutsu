use Test;

# A nested block's `my` hides an enclosing variable for that block only. The
# enclosing one is read, written and mutated as usual before and after it, and
# the block's declaration never reaches it.

plan 59;

{
    my $x = 5; sub f { { my $x = 3 }; $x++; 1 }; f; f;
    is $x, 7, '$x++ in a sub after a bare block';
}
{
    my $x = 5; sub f { if 1 { my $x = 3 }; $x += 2; 1 }; f;
    is $x, 7, '+= after an if';
}
{
    my $x = 'a'; sub f { for 1 { my $x = 3 }; $x ~= 'b'; 1 }; f;
    is $x, 'ab', '~= after a for';
}
{
    my $x = 5; sub f { { my $x = 3 }; $x = $x * 2; 1 }; f; f;
    is $x, 20, 'a read and an assignment';
}
{
    my $x = 5; sub f { { my $x = 3 }; my $y = $x++; $y }
    is f(), 5, 'the value of $x++';
    is $x, 6, '... and its write';
}
{
    my $x = 5; sub f { $x++; { my $x = 3; $x++ }; $x++; 1 }; f;
    is $x, 7, 'writes on both sides of the block';
}
{
    my @x = 5; sub f { if 1 { my @x = 3 }; @x.push(1); 1 }; f; f;
    is @x, [5, 1, 1], '@x.push';
}
{
    my @x = 5; sub f { { my @x = 3 }; @x[0] = 9; 1 }; f;
    is @x, [9], 'an element store';
}
{
    my %x = a => 5; sub f { with 1 { my %x = b => 3 }; %x<c>++; 1 }; f;
    is %x.sort, (a => 5, c => 1), '%x<c>++';
}
{
    my Int @x = 5; sub f { if 1 { my @x = 'a' }; @x.push('b'); 1 }
    throws-like { f }, X::TypeCheck, 'the enclosing array keeps its type';
    is @x, [5], '... and its elements';
}
{
    my $x = 5; sub bump($p is rw) { $p++ }; sub f { { my $x = 3 }; bump($x); 1 }; f;
    is $x, 6, 'an is rw argument';
}
{
    my $x = 5; sub f { { my $x = 3 }; ($x, my $y) = 1, 2; 1 }; f;
    is $x, 1, 'a list assignment';
}
{
    my $x = 5; my $c = { { my $x = 3 }; $x++; 1 }; $c(); $c();
    is $x, 7, 'in a closure';
}
{
    my $x = 5; class A { method m { { my $x = 3 }; $x++; 1 } }; A.m;
    is $x, 6, 'in a method';
}
{
    sub g { my $x = 5; my $h = -> { -> { { my $x = 3 }; $x++ } }; $h()(); $h()(); $x }
    is g(), 7, 'in a closure of a closure';
}
{
    my $x = 5; await start { { my $x = 3 }; $x++; 1 };
    is $x, 6, 'in a start block';
}

# The declaration as a block's last statement.
{
    my $x = 5; sub f { { my $x = 3 } }
    is f(), 3, 'a tail declaration is the value';
    is $x, 5, '... and leaves the enclosing $x';
}
{
    my @x = 5; sub f { do { my @x = 3, 4 } }
    is f(), [3, 4], 'a tail array declaration';
    is @x, [5], '... and the enclosing array';
}
{
    my $x = 5; sub f { do { state $x = 3 } }; f;
    is $x, 5, 'a tail state declaration';
}
{
    my &x = { 5 }; sub f { do { my &x = { 3 } } }
    is f()(), 3, 'a tail code declaration';
    is x(), 5, '... and the enclosing routine';
}
{
    my $x = 5; sub f { my $k = do given 1 { my $x = 3 }; my $r = $x; $x = 4; $r }
    is f(), 5, 'do given: a read afterwards';
    is $x, 4, '... and a write';
}
{
    my $x = 5; react { my $x = 3 };
    is $x, 5, 'react';
}

# The parameter of `if`, `with` and `repeat`.
{
    my $x = 5; sub f { if 1 -> $x { $x.sink }; $x++; 1 }; f;
    is $x, 6, 'a write after if -> $x';
}
{
    my $x = 5; my $r = do if 7 -> $x { $x }; 
    is $r, 7, 'if -> $x in value position';
    is $x, 5, '... keeps the enclosing $x';
}
{
    my $x = 5; my $r;
    if 0 -> $x { } else { $r = $x }
    is $r, 5, 'else sees the enclosing $x';
}
{
    my $x = 5; my $r;
    if 0 -> $x { } elsif $x == 5 { $r = 'outer' } else { $r = 'param' }
    is $r, 'outer', 'elsif sees the enclosing $x';
}
{
    my $x = 5; my $r;
    if 0 -> $x { } else -> $y { $r = "$x $y" }
    is $r, '5 0', 'else -> $y';
}
{
    my $x = 0; sub f { if $x -> $x { 1 } else { $x + 9 } }
    is f(), 9, 'the condition reads the enclosing $x';
}
{
    my \x = 4; my $r;
    if 0 -> \x { } else { $r = x }
    is $r, 4, 'a sigilless parameter';
}
{
    my @x = 5; if (1, 2) -> @x { @x.sink }; @x.push(6);
    is @x, [5, 6], 'an array parameter';
}
{
    my $x = 5; sub f { with 1 -> $x { $x.sink }; $x++; 1 }; f;
    is $x, 6, 'with -> $x';
}
{
    my $x = 5; sub f { repeat -> $x { $x.sink } while 0; $x = 4 }; f;
    is $x, 4, 'repeat -> $x';
}
{
    my $x = 0; my @r;
    repeat -> $x { @r.push($x.raku) } while $x++ < 2;
    is @r.join(' '), 'Mu Bool::True Bool::True', 'the condition of repeat -> $x';
    is $x, 3, '... writes the enclosing $x';
}

# The condition of `repeat` is outside the body's scope.
{
    my $x = 0; my $n = 0;
    repeat { my $x = 9; $n += $x } while $x++ < 2;
    is $n, 27, 'repeat with a same-named my in the body';
}
{
    my $n = 0;
    loop (my $i = 0; $i < 2; $i++) { my $i = 5; $n += $i }
    is $n, 10, 'loop with a same-named my in the body';
}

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
