use Test;

plan 50;

# The value of `@a[0] := $x` is the container that was bound (#25705).

{
    my @a; my @b = 1, 2;
    (@a[0] := @b[0])++;
    is-deeply @b, [2, 2], 'a step reaches the element that was bound';
    is-deeply @a, [2], '... and the element it was bound to';
    (@a[0] := @b[1]) += 5;
    is-deeply @b, [2, 7], '+=';
    (@a[1] := @b[0]) = 9;
    is-deeply @b, [9, 7], '=';
    (@a[1] := @b[0]) .= succ;
    is-deeply @b, [10, 7], '.=';
}

{
    my @a; my $x = 1;
    (@a[0] := $x) += 5;
    is $x, 6, '+= on a bound scalar';
    (@a[0] := $x) ~= 'a';
    is $x, '6a', '~=';
    (@a[0] := $x) .= uc;
    is $x, '6A', '.= on a bound scalar';
    my $u;
    (@a[1] := $u) //= 7;
    is $u, 7, '//=';
    my $i = 0;
    (@a[$i++] := $x) = 3;
    is $x, 3, 'a subscript that steps';
    is $i, 1, '... runs once';
    my %h;
    (%h<a><b> := $x) += 4;
    is $x, 7, 'a nested hash element';
    is-deeply %h, { a => { b => 7 } }, '... holds the container';
}

{
    my @a;
    throws-like { (@a[0] := 5) += 7 }, X::Assignment::RO, 'a bound literal refuses +=';
    throws-like { (@a[0] := 5) .= succ }, X::Assignment::RO, '... and .=';
    is-deeply @a, [5], '... and stays';
}

{
    my @x = 3, 1; my @a;
    (@a[0] := @x) .= sort;
    is-deeply @x, [1, 3], '.= on a bound array';
    (@a[0] := @x) = 4, 5, 6;
    is-deeply @x, [4, 5, 6], 'a list assignment to a bound array';
    my @seen;
    for (@a[1] := @x) { @seen.push: $_ }
    is-deeply @seen, [4, 5, 6], 'a loop runs over its elements';
    my @copy = (@a[1] := @x);
    is-deeply @copy, [4, 5, 6], 'an array takes its elements';
    is-deeply [(@a[1] := @x), 1], [[4, 5, 6], 1], 'in a list it is one item';
}

{
    my $x = 1;
    (my $y := $x) .= succ;
    is $x, 2, '.= on a declaration that binds';
    is $y, 2, '... and its variable';
    my @x = 3, 1;
    (my @y := @x) .= sort;
    is-deeply @x, [1, 3], '... of an array';
    (my \s = $x) .= succ;
    is $x, 3, '... of a name without a sigil';
    is s, 3, '... which is declared for what follows';
    (my \t = $x) += 4;
    is $x, 7, '... with +=';
    is t, 7, '... and declared too';
}

{
    my @a; my @b = 1, 2; my %h; my $x = 1;
    sub element  { @a[0] := @b[0] }
    sub scalar   { %h<x> := $x }
    sub returned { return %h<x> := $x }
    is element(), 1, 'a routine that ends in a bind answers the value';
    throws-like { element()++ }, Exception, '... which cannot be stepped';
    throws-like { scalar()++ }, Exception, '... for a hash element';
    throws-like { returned()++ }, Exception, '... after a return';
    is-deeply @b, [1, 2], 'the bound element is as before';
    is $x, 1, '... and so is the scalar';
}

{
    my $x = 5; my @a;
    my $h = { v => (@a[0] := $x) };
    my @l = (@a[1] := $x), 1;
    $x = 1;
    is-deeply $h, { v => 5 }, 'a hash composer copies the value';
    is-deeply @l, [5, 1], '... as an array does';
    is-deeply @a, [1, 1], 'the elements follow the variable';
    sub f($v is rw) { $v = 8 }
    f((@a[0] := $x));
    is $x, 8, 'an rw parameter gets the container';
}

# A hash or an array held in a scalar.
{
    my @b = 4, 5; my $h = { k => 1 };
    ($h<k> := @b[0]) = 6;
    is-deeply $h, { k => 6 }, 'an assignment to an element bound in a held hash';
    is-deeply @b, [6, 5], '... reaches the source';
    ($h<k> := @b[1])++;
    is-deeply @b, [6, 6], '... as a step does';
    ($h{'k'} := @b[0]) += 2;
    is-deeply $h, { k => 8 }, '... and an operator assignment';
    sub f($v is rw) { $v = 9 }
    f($h<k> := @b[0]);
    is-deeply @b, [9, 6], '... and an rw parameter';
}
{
    my %b = a => 4; my $h = { k => { j => 1 } };
    ($h<k><j> := %b<a>) = 6;
    is-deeply $h, { k => { j => 6 } }, 'an element two levels down';
    is-deeply %b, { a => 6 }, '... reaches a hash element';
}
{
    class Holder { has %.h; has $.v is rw = 4 }
    my $o = Holder.new; my @b = 4, 5;
    ($o.h<k> := @b[0]) = 6;
    is-deeply $o.h, { k => 6 }, 'an element of an attribute';
    is-deeply @b, [6, 5], '... reaches the source';
    my $h = { k => 1 };
    ($h<k> := $o.v) = 7;
    is $o.v, 7, 'an attribute as the source';
}
{
    my %o{Any}; my @b = 4, 5;
    (%o{1} := @b[0]) = 6;
    is %o{1}, 6, 'an element of an object hash';
    is-deeply @b, [6, 5], '... reaches the source';
}
