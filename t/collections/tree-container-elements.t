use Test;

plan 6;

# `.tree(&first, *@rest)` follows rakudo's
# `first(@rest ?? self.map({ .tree(|@rest) }) !! self)`. An Array element
# a routine parameter was once bound to is read through its container, and
# `.tree` must still descend into it (#20179: zef's `plugin-lookup` walk
# left `Zef::Client`'s repository tree unmapped, so `mzef` could not fetch
# the ecosystem). Each expected value is rakudo 2026.11's.

my %h = r => [ [ {a => 1}, ], [ {b => 2}, ] ];
is %h<r>.tree({$_}, *.map({ "M" })).raku, '(("M",).Seq, ("M",).Seq).Seq',
    'closures map each nested list';

sub walk($n) {
    if $n ~~ Hash { for @$n -> $s { walk($s.value) } }
    elsif $n ~~ Array { walk($_) for $n.cache }
}
walk(%h);
is %h<r>.tree({$_}, *.map({ "M" })).raku, '(("M",).Seq, ("M",).Seq).Seq',
    'closures still map each nested list after a parameter walked them';

is [[1, [2, 3]], 4].tree(*.raku, *.raku), '("[1, [2, 3]]", 4).Seq',
    'the last closure gets the element list itself, not its item container';
is [[1, [2, 3]], 4].tree(*.raku, *.raku, *.raku),
    '("(1, \"[2, 3]\").Seq", 4).Seq',
    'an inner closure gets the mapped Seq';
is (1, (2, 3)).tree(*.raku, { "X" }), '(1, "X").Seq',
    'a non-Iterable element is left as is';
is [[1, 2], [3]].tree({ .elems }, { .sum }), 2,
    'the first closure sees the mapped top level';
