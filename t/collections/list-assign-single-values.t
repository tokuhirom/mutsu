use Test;

# `($a, $b) = LIST` where every target takes one value: the values are read
# before any target is written, and nothing else of the list is (#25478).

plan 47;

{
    my ($p, $q) = 1, 2;
    ($p, $q) = ($q, $p);
    is-deeply ($p, $q), (2, 1), 'two scalars swap';
    ($p, $q) = $q, $p;
    is-deeply ($p, $q), (1, 2), 'and without parentheses';
    ($p, $q) = ($q, $p + 7);
    is-deeply ($p, $q), (2, 8), 'an infix reads the old value';
    ($p, $q) = ($p++, $p);
    is-deeply ($p, $q), (2, 3), 'the items run in order';
    ($p, $p) = 3, 4;
    is $p, 4, 'the targets are written in order';
}
{
    my ($a, $b, $c) = 1, 2, 3;
    ($a, $b, $c) = ($c, $a, $b);
    is-deeply ($a, $b, $c), (3, 1, 2), 'three scalars rotate';
    ($a, $b) = (9, 8, 7);
    is-deeply ($a, $b, $c), (9, 8, 2), 'what is left of the list is dropped';
    ($a, $b, $c) = (5,);
    is-deeply ($a, $b, $c), (5, Any, Any), 'a target without a value is reset';
    ($a, $b) = 5;
    is-deeply ($a, $b), (5, Any), 'a value that is no list';
    ($a, $b) = (1, 2), (3, 4);
    is-deeply $a, $(1, 2), 'an item that is a list';
}
{
    my Int $a = 1;
    my Str $b = 'x';
    ($a, $b) = (7,);
    is-deeply ($a, $b), (7, Str), 'a typed target is reset to its type';
    ($a, $b) = Nil, 'y';
    is-deeply ($a, $b), (Int, 'y'), 'a Nil resets it as well';
    throws-like { ($a, $b) = 'q', 'r' }, X::TypeCheck::Assignment, 'a wrong type is refused';
    throws-like { ($a, $b) = 5, 6 }, X::TypeCheck::Assignment, 'in the second target too';
    is-deeply ($a, $b), (5, 'y'), 'after the first is written';
    my $d is default(42) = 1;
    ($d, $b) = Nil, 'z';
    is $d, 42, 'a default';
    my int $i = 1;
    my int $j = 2;
    ($i, $j) = ($j, $i);
    is-deeply ($i, $j), (2, 1), 'native integers swap';
}
{
    my ($a, $b);
    my @l = 1, 2, 3;
    ($a, $b) = @l;
    $a = 99;
    is-deeply @l, [1, 2, 3], 'the variables are not the elements';
    my Int @t;
    @t[1] = 3;
    ($a, $b) = @t;
    is-deeply ($a, $b), (Int, 3), 'a hole of a typed array';
    my int @n = 4, 5;
    ($a, $b) = @n;
    is-deeply ($a, $b), (4, 5), 'a native array';
    ($a, $b) = 1 .. Inf;
    is-deeply ($a, $b), (1, 2), 'an endless range';
    my $ran = False;
    ($a, $b) = gather { take 1; take 2; $ran = True; take 3 };
    is-deeply ($a, $b, $ran), (1, 2, False), 'a gather runs as far as it is read';
    ($a, $b) = (1 .. 5).map(* * 2);
    is-deeply ($a, $b), (2, 4), 'a Seq';
    my $s = slip(1, 2);
    ($a, $b) = |(6, 7);
    is-deeply ($a, $b), (6, 7), 'a slip';
    ($a, $b) = $s, 3;
    is-deeply ($a, $b), (1, 2), 'a slip in a variable';
    my $u;
    ($a, $b) = ($u andthen 1), 2;
    is-deeply ($a, $b), (2, Any), 'an empty slip among the items';
}
{
    my @z = 1, 2, 3;
    (@z[0], @z[1]) = (@z[1], @z[0]);
    is-deeply @z, [2, 1, 3], 'two elements swap';
    (@z[0], @z[2]) = 7, 8;
    is-deeply @z, [7, 1, 8], 'two elements take values';
    my %h = a => 1, b => 2;
    (%h<a>, %h<b>) = %h<b>, %h<a>;
    is-deeply %h, %(a => 2, b => 1), 'two values of a hash swap';
    my $x = 4;
    (%h<a>, $x) = $x, %h<a>;
    is-deeply (%h<a>, $x), (4, 2), 'an element and a scalar swap';
    my $i = 0;
    @z = 1, 2, 3;
    ($i, @z[$i]) = 1, 9;
    is-deeply @z, [9, 2, 3], 'a subscript is evaluated before the assignment';
    (@z[0, 1], $x) = 7, 8, 9;
    is-deeply (@z.List, $x), ((7, 8, 3), 9), 'a slice takes as many values as it has';
    my @m = [1, 2], [3, 4];
    (@m[0][0], @m[1][0]) = (@m[1][0], @m[0][0]);
    is-deeply @m, [[3, 2], [1, 4]], 'nested elements swap';
    my $p;
    ($p, *, $x) = 1, 2, 3;
    is-deeply ($p, $x), (1, 3), 'a * drops one value';
    ($p, my @rest) = 1, 2, 3;
    is-deeply ($p, @rest), (1, [2, 3]), 'an array takes the rest';
}
{
    my ($a, $b);
    is-deeply [($a, $b) = 3, 4, 5], [3, 4], 'the value of the assignment is its targets';
    my ($d, $e);
    ($a, $b) = (($d, $e) = 8, 9);
    is-deeply ($a, $b, $d, $e), (8, 9, 8, 9), 'a chain';
}
{
    my $store = 5;
    my $p := Proxy.new(FETCH => method { $store }, STORE => method ($v) { $store = $v });
    my $q = 1;
    ($p, $q) = ($q, $p);
    is-deeply ($store, $q), (1, 5), 'a Proxy is fetched before it is stored';
}
{
    my ($a, $b) = 1, 2;
    my &swap = { ($a, $b) = ($b, $a); "$a$b" };
    is (swap(), swap(), swap()).join(' '), '21 12 21', 'captured variables';
    my $list = ($a, $b);
    ($a, $b) = ($b, $a);
    is-deeply ($a, $b), (1, 2), 'a list holds the variables';
    is $list.join, '12', 'and sees them change';
}
{
    class C {
        has $.x is rw;
        has $!y = 2;
        method swap { ($!x, $!y) = ($!y, $!x); $!y }
    }
    my $o = C.new(x => 1);
    is-deeply ($o.swap, $o.x), (1, 2), 'attributes swap';
    my $v = 9;
    ($o.x, $v) = ($v, $o.x);
    is-deeply ($o.x, $v), (9, 2), 'an accessor and a scalar swap';
}
{
    sub fib($n) { my ($a, $b) = 0, 1; ($a, $b) = $b, $a + $b for ^$n; $a }
    is fib(100), 354224848179261915075, 'a hot loop';
    sub depth($n) {
        my @z = 0, 0;
        (@z[0], @z[1]) = $n, ($n ?? depth($n - 1)[0] !! -1);
        @z
    }
    is-deeply depth(4), [4, 3], 'a recursive call among the values';
    is EVAL('my ($a, $b) = 1, 2; ($a, $b) = ($b, $a); "$a$b"'), '21', 'in an EVAL';
    is EVAL(q:to/CODE/), '12', "a comma operator of the program's own";
        sub infix:<,>(*@v) { @v.reverse.List }
        my $a = 1;
        my $b = 2;
        ($a, $b) = $a, $b;
        "$a$b"
        CODE
}
