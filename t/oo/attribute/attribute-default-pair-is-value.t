use Test;

# `has $.p = k => 3`: the pair is the value, not a named argument of whatever
# the value is passed to later (#25766).
plan 13;

sub shape(|c) { c.list.elems ~ '/' ~ c.hash.elems }

{
    my class P { has $.p = k => 3 }
    is shape(P.new.p), '1/0', 'the default of an attribute';
    my $x = P.new.p;
    is shape($x), '1/0', 'copied to a variable';
    is P.new.p.fmt('%s=%s'), 'k=3', 'and it is still a pair';
}
{
    my class P { has $.p = :k }
    is shape(P.new.p), '1/0', 'a colon pair';
}
{
    my class P { has $!p = k => 3; method m { shape($!p) } }
    is P.new.m, '1/0', 'a private attribute';
}
{
    my class P { has @.p = k => 3 }
    is shape(P.new.p[0]), '1/0', 'the one element of an array attribute';
}
{
    my class P { has $.p is default(k => 3) }
    is shape(P.new.p), '1/0', 'is default';
}
{
    my class P { has $.p; submethod TWEAK { $!p := k => 3 } }
    is shape(P.new.p), '1/0', 'a pair bound to an attribute';
    my class Q { has $.p; submethod TWEAK { 1 && ($!p := k => 3) } }
    is shape(Q.new.p), '1/0', 'bound inside an expression';
}
{
    my role R { has $.p = k => 3 }
    my class P does R { }
    is shape(P.new.p), '1/0', 'the attribute of a composed role';
    is shape((5 but R).p), '1/0', 'of a role mixed into a value';
    is shape(R.new.p), '1/0', 'of a punned role';
}
{
    my role R[$v] { has $.p = k => $v }
    is shape((5 but R[4]).p), '1/0', 'of a role with a parameter';
}
