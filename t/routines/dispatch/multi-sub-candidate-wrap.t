use Test;

# A `.wrap` of one `multi sub` candidate reached through `&name.candidates`
# runs whenever a call of the name dispatches to that candidate (#21058).
# Outputs checked against rakudo 2026.11.

plan 9;

multi sub g(Int) { "i" }
multi sub g(Str) { "s" }
is g(1), 'i', 'before the wrap';
my $h = &g.candidates[0].wrap(-> |c { "C(" ~ callsame() ~ ")" });
is g(1) ~ g("x"), 'C(i)s', 'a call of the name runs the candidate wrap';
my $d = &g;
is $d(1), 'C(i)', 'so does a call of the dispatcher value';
is &g.candidates[0](1), 'C(i)', 'and a call of the candidate itself';
&g.wrap(-> |c { "D(" ~ callsame() ~ ")" });
is g(1) ~ g("x"), 'D(C(i))D(s)', 'a dispatcher wrap runs around a candidate wrap';
$h.restore;
is g(1), 'D(i)', 'restoring the candidate wrap leaves the dispatcher wrap';

{
    multi sub k(Int $x) { "k" ~ $x }
    multi sub k(Str $x) { "ks" }
    &k.candidates[1].wrap(-> $x { "W" ~ callsame() });
    is k(2) ~ k("a"), 'k2Wks', 'a block family candidate wrap';
}

multi sub n(Int $x) { $x < 1 ?? 0 !! n($x - 1) + 1 }
&n.candidates[0].wrap(-> $x { callsame() * 1 });
is n(3), 3, 'a recursive call goes through the wrap each time';

multi sub q(Int $x) { "q" }
&q.candidates[0].wrap(-> $x { "Q" ~ callsame() });
is (1, 2).map({ q($_) }).join(','), 'Qq,Qq', 'a call from a closure';
