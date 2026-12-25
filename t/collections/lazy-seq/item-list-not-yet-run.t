use v6;
use Test;

plan 16;

# A List whose elements were not made yet, held in a `$`.
sub fresh { my @x = 1, 2, 3; my $l = @x.map(* + 4).List; $l }

is-deeply ^(my $a = fresh), ^3, '^$l counts the elements';
is-deeply (0 .. (my $b = fresh)), 0..3, '0..$l';
is ((my $c = fresh) +| 4), 7, '$l +| 4';
is-deeply ((my $d = fresh) max 2), (5, 6, 7), '$l max 2 compares the count';
is-deeply ((my $e = fresh) min 2), 2, '$l min 2';
is-deeply ((my $f = fresh) X+ 1).List, (4,), '$l X+ 1 has one item';
is-deeply ((my $g = fresh) Z (my $h = fresh)).List, (((5, 6, 7), (5, 6, 7)),), '$l Z $l has one item';
is ([+] (my $i = fresh)), 3, '[+] $l adds one item';
is-deeply map({ .elems }, (my $j = fresh)).List, (3,), 'map(…, $l) has one item';
is-deeply grep({ .elems == 3 }, (my $k = fresh)).List, ((5, 6, 7),), 'grep(…, $l)';
is-deeply first({ .elems == 3 }, (my $l = fresh)), $(5, 6, 7), 'first(…, $l)';
is abs(my $m = fresh), 3, 'abs($l)';
is substr("abcdef", (my $n = fresh)), 'def', 'substr("…", $l)';
is-deeply max(my $o = fresh), $(5, 6, 7), 'max($l) has one item';
is-deeply min(my $p = fresh), $(5, 6, 7), 'min($l) has one item';
my @y = 1, 2, 3;
is-deeply ^@y.map(* + 1), ^3, '^ of a map counts the elements';
