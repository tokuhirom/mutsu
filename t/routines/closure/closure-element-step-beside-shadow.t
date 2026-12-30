use Test;

# In a closure or a sub, `$f[0]++` and `$f[0]:delete` on an enclosing variable
# after an `if`, `for`, `given` or `try` block that declares its own `$f`
# (#25662).

plan 17;

{
    my $f = [1];
    my &d = { if 1 { my $f = 7 }; $f[0]++ };
    d();
    is-deeply $f, [2], 'if';
    d();
    is-deeply $f, [3], '... again';
}
{
    my $f = [1];
    my &d = { for 1 { my $f = 7 }; $f[0]++ };
    d();
    is-deeply $f, [2], 'for';
}
{
    my $f = {a => 1};
    my &d = { try { my $f = 7 }; $f<a>++; $f<b>-- };
    d();
    is-deeply $f, {a => 2, b => -1}, 'try, a key';
}
{
    my $f = [1];
    my &d = { given 1 { my $f = 7 }; $f[0]:delete };
    d();
    is $f.elems, 0, 'given and :delete';
}
{
    my $f = [1];
    sub d { if 1 { my $f = 7 }; --$f[0] }
    is d(), 0, 'a sub, prefix';
    is-deeply $f, [0], '... and the element';
}
{
    my $f;
    my &d = { if 1 { my $f = 7 }; $f[0]++ };
    d();
    is-deeply $f, [1], 'a variable that holds nothing';
}
{
    my $f = [1, 2];
    my &d = { if 1 { my $f = 7 }; $f[0, 1] = 5, 6 };
    d();
    is-deeply $f, [5, 6], 'a slice';
}
{
    my $f = [1];
    my &d = { if 1 { my $f = 7 }; $f[0] := my $z = 5; $z = 6 };
    d();
    is-deeply $f, [6], 'a bind of an element';
}
{
    my $f = [1];
    my @seen;
    my &d = { $f[0]++; if 1 { my $f = [7]; $f[0]++; @seen.push($f[0]) }; $f[0]++ };
    d(); d();
    is-deeply $f, [5], 'before and after the block';
    is-deeply @seen, [8, 8], '... which steps its own';
}
{
    my $f = [1];
    my &d = { if 1 { my $f = 7 }; my &e = { if 1 { my $f = 8 }; $f[0]++ }; e(); $f[0]++ };
    d();
    is-deeply $f, [3], 'a closure in a closure';
}
{
    sub f($f) { my &d = { if 1 { my $f = 7 }; $f[0]++ }; d(); $f }
    is-deeply f([1]), [2], 'a parameter';
}
{
    sub fo(\e) { my &c = { try { my \e = 7 }; e[0]++ }; c(); e }
    is-deeply fo([1]), [2], 'a sigilless parameter';
}
{
    my $f = 'abc';
    my &d = { if 1 { my $f = 'b' }; $f ~~ s/b/X/ };
    d();
    is $f, 'aXc', 's///';
}
{
    my @f = 1, 2;
    my &d = { if 1 { my @f = 7 }; @f[0]++; @f.push(4) };
    d();
    is-deeply @f, [2, 2, 4], 'an array';
}
