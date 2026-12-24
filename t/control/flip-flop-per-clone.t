use Test;

# A flip-flop's state belongs to the clone of the block it is in, as that of a
# `state` variable does (#23506).

plan 16;

sub run-of(@a) { @a.map({ so ($_ == 1 ff $_ == 3) }).List }
is-deeply run-of((0, 1, 2)), (False, True, True), "a block of a routine, left switched on";
is-deeply run-of((0, 1, 2, 3, 0)), (False, True, True, True, False), "... is off again on the next call";

sub mk { -> $x { so ($x == 1 ff $x == 3) } }
is-deeply (0, 1, 2).map(mk()).List, (False, True, True), "a returned closure";
is-deeply (0, 1, 2, 3, 0).map(mk()).List, (False, True, True, True, False), "... another clone of it";
{
    my ($a, $b) = mk(), mk();
    is-deeply ($a(1), $b(2), $a(2), $b(1), $a(3), $a(2), $b(2)),
        (True, False, True, True, True, False, True), "two clones do not share";
}

sub f($x) { so ($x == 1 ff $x == 3) }
is-deeply (f(1), f(2), f(3), f(2)), (True, True, True, False), "a named routine keeps it from call to call";
{
    my &g = &f.clone;
    is-deeply (f(1), g(2), f(2), g(1), f(3)), (True, False, True, True, True), "... and its clone has its own";
}

is (do for ^2 { (for 0, 1, 2 -> $x { so ($x == 1 ff $x == 3) }).map(+*).join }).join(","),
    "011,011", "a loop body restarts with its loop";
is (^3).map({ (0, 1, 2).map({ +so ($_ == 1 ff $_ == 3) }).join }).join(","),
    "011,011,011", "a block in a block";

sub inner-block($x) { my $r; { $r = so ($x == 1 ff $x == 3) }; $r }
is-deeply (inner-block(1), inner-block(2)), (True, False), "a bare block of a routine";
sub inner-if($x) { if $x { return so ($x == 1 ff $x == 3) }; Nil }
is-deeply (inner-if(1), inner-if(2)), (True, False), "an if block of a routine";
sub inner-sub($x) { sub i($y) { so ($y == 1 ff $y == 3) }; i($x) }
is-deeply (inner-sub(1), inner-sub(2)), (True, False), "a routine in a routine";

{
    my $seen = "";
    my $c = 0;
    while $c < 6 { $c++; $seen ~= +so ($c == 2 ff $c == 4) }
    is $seen, "011100", "a while loop is one clone";
}

sub evens(@a) { @a.grep({ $_ == 1 fff $_ == 3 }).List }
is-deeply (evens((0, 1, 2)), evens((0, 1, 2, 3, 0))), ((1, 2), (1, 2, 3)), "fff";
is-deeply (0, 1, 2, 3, 0).map({ $_ == 1 ff $_ == 3 }).List, (Nil, 1, 2, 3, Nil), "the value counts the run";

sub matched(@a) { @a.map({ .Str if $_ ~~ (1 ff 3) }).join("|") }
is matched((0, 1, 2)) ~ "," ~ matched((0, 1, 2, 3, 0)), "1|2,1|2|3", "as the pattern of a smartmatch";
