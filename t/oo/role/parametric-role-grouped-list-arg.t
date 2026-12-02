use Test;

# A parenthesized list or a scalar variable holding a list is ONE type
# argument of a parametric role, as `f((1, 2))` and `f($list)` are one
# argument of a call; `R[1, 2]` is two (#19881). The same subscript on a
# sigilless list, a constant or a sub's result is still a slice. Every
# expected value was checked against rakudo.

plan 14;

role R[$lib] { method the-lib() { $lib } }
role R2[$a, $lib] { method the-lib() { $lib } }
class C {}

{
    my $d = C.new;
    $d does R[("x", 5)];
    is-deeply $d.the-lib, ("x", 5), 'does R[(a, b)] on an instance';
}
is-deeply (C.new but R[("x", 5)]).the-lib, ("x", 5), 'but R[(a, b)]';
{
    my \r = R[("x", 5)];
    is-deeply (C.new but r).the-lib, ("x", 5), 'R[(a, b)] bound to a sigilless name';
}
is-deeply (C.new but R[(1,)]).the-lib, (1,), 'a one-element list';
is-deeply (C.new but R2[1, ("x", 5)]).the-lib, ("x", 5), 'a list as the second of two arguments';
{
    sub g() { }
    &g does R[("x", 5)];
    is-deeply &g.the-lib, ("x", 5), 'does R[(a, b)] on a routine';
}
{
    my $list = ("y", 6);
    is-deeply (C.new but R[$list]).the-lib, ("y", 6), 'R[$list] passes the list whole';
}
{
    multi trait_mod:<is>(Routine $r, :$probe!) { $r does R[$probe] }
    my $v;
    BEGIN { $v = 3 }
    sub h() is probe(("x", $v)) { }
    is-deeply &h.the-lib, ("x", 3), 'a trait handler mixing in R[$list]';
}
{
    my @a = 3, 4;
    is (C.new but R2[|@a]).the-lib, 4, 'a Slip still spreads into the arguments';
}
throws-like { C.new but R[1, 2] }, Exception, 'R[a, b] is still two arguments';

{
    sub foo { (1, 2, 3) }
    is-deeply foo[(0, 1)], (1, 2), 'a sub result still slices';
    my \t = (5, 6, 7);
    is-deeply t[(0, 1)], (5, 6), 'a sigilless list still slices';
    my $i = (0, 1);
    is-deeply t[$i], 7, 'a scalar list index on a sigilless list is an item';
    constant K = (5, 6, 7);
    is-deeply K[(0, 1)], (5, 6), 'a constant still slices';
}
