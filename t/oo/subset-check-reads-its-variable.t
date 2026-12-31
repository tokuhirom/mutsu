use Test;

# The `where` of a variable's type may read that variable while a step or an
# `OP=` stores into it, and so may the operator.

plan 16;

my &chk = { True };
subset Checked of Int where { chk($_) };

{
    my Checked() $x = 2;
    &chk = { ($x // 0) < 9 };
    $x++;
    is $x, 3, '++ on a variable of a coercion type';
    my $c = { $x++; ++$x; $x-- };
    $c();
    is $x, 4, 'and in a closure';
    $x += 2;
    is $x, 6, 'and +=';
    &chk = { True };
}
{
    my Checked $x = 2;
    &chk = { ($x // 0) < 9 };
    my $c = { $x++; $x += 1; $x *= 2 };
    $c();
    is $x, 8, 'a variable of the subset, in a closure';
    sub f($y is rw) { $y--; $y -= 1 }
    f($x);
    is $x, 6, 'and through an rw parameter';
    &chk = { $_ < 8 };
    $c = { $x += 5 };
    dies-ok { $c() }, 'a refused += dies';
    is $x, 6, 'and stores nothing';
    $x = 7;
    $c = { $x++ };
    dies-ok { $c() }, 'a refused ++ dies';
    is $x, 7, 'and stores nothing';
    &chk = { True };
}
{
    my $x = 2;
    my $c = { $x += 1 };
    my $seen;
    {
        my sub infix:<plus>($a, $b) { $seen = $x; $a + $b }
        my $d = { $x plus= 3 };
        $d();
    }
    is $seen, 2, 'an operator reads the variable it updates';
    is $x, 5, 'and the update is stored';
}
{
    my Checked $n = 0;
    my $m = 0;
    await (^4).map: { start { for ^250 { $n++; $m += 1 } } };
    is $n, 1000, 'no ++ of several threads is lost';
    is $m, 1000, 'and no +=';
}
{
    my $r = Array[Int].new(1);
    throws-like { cas($r[3], { "s" }) }, X::TypeCheck::Assignment,
        'cas checks the type of an element that is not there';
}

{
    my $x = 1;
    my $calls = 0;
    my sub infix:<plus>($a, $b) { $calls++; $x = 100 + $calls; $a + $b }
    my $c = { $x plus= 3 };
    $c();
    is $x, 4, 'the result is stored over a write that the operator made';
    is $calls, 1, 'and the operator runs once';
}
