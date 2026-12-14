use Test;

plan 5;

# A bare `h()` in a parameter default or `where` clause reaches a `my &h`
# visible at the routine's declaration, as it does in the routine's body,
# even when `&h` was assigned after it was declared (#22041).

sub h { "top" }
sub k($) { False }

{
    my &h;
    &h = sub { "inner" };
    my &g = sub ($v = h()) { $v };
    is g(), "inner", 'a default calling h() sees the later-assigned my &h';
}

{
    my &h;
    &h = sub { "a" };
}
{
    my &h = sub { "inner" };
    my &g = sub ($v = h()) { $v };
    is g(), "inner", 'an earlier block assigning its own &h does not break a later one';
}

{
    my &k;
    &k = sub ($x) { $x > 1 };
    sub f($v where k($v)) { "ok $v" }
    is f(2), "ok 2", 'a where clause calling k() sees the later-assigned my &k';
    nok (try f(0)), 'the where clause rejects through the same &k';
}

{
    my &k = sub ($x) { "dyn $x" };
    my @r = (1, 2).map(-> $n { my &g = sub ($v = k($n)) { $v }; g() });
    is-deeply @r, ["dyn 1", "dyn 2"], 'a default calling k() inside a map block';
}
