use Test;

# `Seq.rotate(0)` answers the Seq itself and does not take its iterator
# (rakudo #6972, fixed in 2026.12).

plan 14;

{
    my $s := (1, 2, 3).Seq;
    ok $s.rotate(0) =:= $s, 'rotate(0) is the Seq itself';
    is-deeply $s.List, (1, 2, 3), 'which was not consumed';
}
for "0", 0.5, False -> $by {
    my $s := (1, 2, 3).Seq;
    ok $s.rotate($by) =:= $s, "so is rotate({$by.raku})";
}
{
    my $s := (1..3).map(* + 1);
    ok $s.rotate(0) =:= $s, 'a map';
    is-deeply $s.List, (2, 3, 4), 'its elements are still to be read';
    throws-like { $s.rotate(1) }, X::Seq::Consumed, 'and are read once';
}
{
    my $s := gather { take 1; take 2 };
    ok $s.rotate(0) =:= $s, 'a gather';
    is-deeply $s.List, (1, 2), 'a gather is not consumed';
}
{
    my $s := (1..*).map(* + 1);
    ok $s.rotate(0) =:= $s, 'a lazy Seq';
}
{
    my $s := (1, 2, 3).Seq;
    $s.rotate(3);
    throws-like { $s.List }, X::Seq::Consumed, 'a full turn does consume';
}

is "foo".comb.rotate(0).join, "foo", 'in a chain';
is-deeply rotate((1, 2, 3).Seq, 1).List, (2, 3, 1), 'sub rotate takes a Seq';
