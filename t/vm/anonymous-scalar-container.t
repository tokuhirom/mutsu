use v6;
use Test;

# An anonymous scalar in expression position keeps what a named one keeps: its
# default, its container and the item it holds (#24605).

plan 36;

{
    my $x = (my $ is default(3));
    is $x, 3, 'an anonymous scalar reads its default';
    my $p = (k => my $ is default(3));
    is $p.value, 3, 'so does the value of a Pair';
    sub f($x) { $x }
    is f(my $ is default(3)), 3, 'and an argument';
    my $y := (my $ is default(3));
    is $y, 3, 'and what a name is bound to';
    $y = 5;
    $y = Nil;
    is $y, 3, 'which a Nil resets to the default';
    is (my $ is default(3)).VAR.default, 3, 'the container answers the default';
}

{
    is Pair.new('k', my Any $ = (1, 2)).raku, ':k($(1, 2))', 'my Any $ holds one item';
    my $l = (my Any $ = (1, 2), 3);
    is $l.raku, '$($(1, 2), 3)', 'in a list too';
    my $m = (my List $ = (1, 2), 3);
    is $m.raku, '$($(1, 2), 3)', 'and with another type';
    my $p = (k => my Any $ = 1);
    $p.value = 2;
    is $p.value, 2, 'my Any $ in a Pair is written';
}

{
    my $p = (k => my $ = 1);
    $p.value = (3, 4);
    is $p.raku, ':k($(3, 4))', 'a list assigned through .value is one item';
    my @l = $p.value;
    is @l.elems, 1, 'and stays one';
    my $x = 3;
    my $q = (k => $x);
    $q.value = (1, 2);
    is $x.raku, '$(1, 2)', 'in a named variable too';
    my @a = 1, 2;
    my $r = (k => @a[0]);
    $r.value = (3, 4);
    is @a.elems, 2, 'and in an element';
    is @a[0].elems, 2, 'which holds the list';
    my @b = 1, 2;
    my $s = (k => @b);
    $s.value = (3, 4, 5);
    is @b.elems, 3, 'an array takes the elements';
    my %h = a => 1;
    my $t = (k => %h);
    $t.value = (b => 2);
    is %h.keys, 'b', 'and a hash the pairs';
}

{
    my $x is default(5) = 1;
    my $p = (a => $x);
    $p.value = Nil;
    is $x, 5, 'a Nil through .value resets to the default';
    my Int $y = 1;
    my $q = (a => $y);
    $q.value = Nil;
    ok $y =:= $y && $y === Int, 'or to the type';
    my $z = 1;
    my $r = (a => $z);
    $r.value = Nil;
    ok $z === Any, 'or to Any';
    my @a is default(7) = 1, 2;
    my $s = (a => @a[0]);
    $s.value = Nil;
    is-deeply @a.List, (7, 2), 'an element to the default of its array';
}

{
    my Int $x = 3;
    my $p = (k => $x);
    throws-like { $p.value = "a" }, X::TypeCheck::Assignment, 'the type of the variable is checked';
    is $x, 3, 'which keeps its value';
    subset Positive of Int where * > 0;
    my Positive $y = 3;
    my $q = (k => $y);
    dies-ok { $q.value = -1 }, 'and so is a subset';
    my class A { has Int $.x is rw = 1; method p { (k => $!x) } }
    my $a = A.new;
    my $r = $a.p;
    dies-ok { $r.value = "s" }, 'and the type of an attribute';
    $r.value = 4;
    is $a.x, 4, 'which takes another value';
}

{
    is Pair.new('k', state $ = 1).value.VAR.^name, 'Scalar', 'Pair.new holds the container of state $';
    sub f { my $p = Pair.new('k', state $ = 1); $p.value++; $p.value }
    f;
    is f(), 3, 'which is the same one at the next call';
    sub g { my $p = (k => state $ = 1); $p.value++; $p.value }
    g;
    is g(), 3, 'also in k => state $';
    sub h { my $p = Pair.new('k', state $n = 1); $p.value++; $n }
    h;
    is h(), 3, 'and with a name';
    sub in-list { my $l = (state $ = 1, 2); $l[0]++; $l[0] }
    in-list;
    is in-list(), 3, 'and in a list';
    sub j { my $l = (state $n = 1, 2); $l[0]++; $n }
    j;
    is j(), 3, 'with a name as well';
    sub k { my %h = a => (state $n = 1); %h<a>++; $n }
    k;
    is k(), 1, 'a hash copies the value';
    sub l { my $p = (a => (state Int $n = 1)); $p.value = "x" }
    dies-ok { l }, 'the type of a state variable is checked';
}

{
    sub f(*@a) { @a.elems }
    is f(my Any $ = (1, 2)), 1, 'a slurpy takes my Any $ as one item';
    is f(state $ = (1, 2)), 1, 'and state $';
}
