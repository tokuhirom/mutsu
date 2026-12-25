use Test;

# .cando takes a Capture held in an item (#24176).

plan 5;

multi many(1, 2) { }
multi many(1)    { }

for (\(1, 2), \(1)).map(*.item).List -> $c {
    is &many.cando($c).elems, 1, "one candidate for {$c.raku}";
}
my @captures = \(1, 2), \(3);
is &many.cando(@captures[0]).elems, 1, 'an element of an Array';
is &many.cando(@captures[1]).elems, 0, 'and one no candidate takes';
is (-> $a, :$b { }).cando($(\(1, :b(2)))).elems, 1, 'a block, with a named argument';
