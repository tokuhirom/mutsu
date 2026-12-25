use Test;

plan 24;

# `pair($key, $value)` and `Pair.new` keep the container they get as a value (#23713)
{
    my $k = 'a';
    my $v = 1;
    my $p = pair($k, $v);
    $v = 2;
    $k = 'b';
    is-deeply $p.value, 2, 'pair() keeps the container of a variable';
    is $p.key, 'a', 'and the value of the key';
    $p.value = 3;
    is $v, 3, 'the value is assignable';
}
{
    my @a = 1, 2;
    my $p = Pair.new('x', @a[0]);
    my $q = pair('x', @a[1]);
    @a[0] = 5;
    @a[1] = 6;
    is $p.value, 5, 'Pair.new keeps the container of an element';
    is $q.value, 6, 'so does pair()';
    my %h = a => 1;
    my $r = pair('x', %h<a>);
    %h<a> = 7;
    is $r.value, 7, 'and of a hash element';
}
{
    my @b;
    my $p = Pair.new('x', @b[0]);
    is @b.elems, 0, 'a missing element is not made';
    $p.value = 7;
    is-deeply @b, [7], 'until the value is assigned';
    my %h;
    my $q = pair('x', %h<k>);
    is %h.elems, 0, 'nor is a missing key';
    $q.value = 1;
    is-deeply %h, %(k => 1), 'until the value is assigned';
}
{
    my &make = &pair;
    my $v = 1;
    my $p = make('a', $v);
    is-deeply $p, 'a' => 1, 'through a code variable';
}
isa-ok pair(5, 1).key, Int, 'the key keeps its type';
throws-like { pair('a', 1).value = 2 }, Exception, 'a plain value is immutable';
throws-like { EVAL 'pair("a", 1, :b)' }, X::Multi::NoMatch, 'a named argument is refused';
throws-like { EVAL 'pair("a")' }, Exception, 'one argument is too few';
{
    sub pair($a) { "mine $a" }
    is pair(3), 'mine 3', 'a routine of the program wins';
}

# the shape of &pair
is &pair.arity, 2, 'arity';
is &pair.count, 2, 'count';
is-deeply <a 1 b 2>.map(&pair).List, ('a' => <1>, 'b' => <2>), 'map takes two elements at a time';
throws-like { (1, 2, 3).map(&pair).eager }, Exception, 'and refuses a short group';
is-deeply ([[&pair]] 1, 2), (1 => 2), 'as a reduction operator';

# the same rule for the core operators
is-deeply (1, 2, 3).map(&infix:<+>).List, (3, 3), 'map takes the operands of + two at a time';
is-deeply <a b c>.map(&infix:<~>).List, <a b c>, 'and those of ~, which takes any number, one at a time';
is &infix:<~>.count, Inf, 'its count';
