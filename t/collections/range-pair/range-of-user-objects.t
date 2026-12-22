use v6;
use Test;

plan 8;

# A Range between two user objects that do not do `Real` iterates like
# rakudo's generic Range iterator: the start, then `.succ` while the value
# is not `after` the end (`before` it for `^`), compared as strings
# (NepaliDateTime, #22966).
class D {
    has $.n;
    method succ { D.new(n => $!n + 1) }
    method Str  { "d" ~ $!n }
}

is-deeply (D.new(n => 1) .. D.new(n => 3)).list.map(*.n).List, (1, 2, 3),
    '.list of a literal Range';
is (D.new(n => 1) .. D.new(n => 3)).elems, 3, '.elems of a literal Range';

my $r = D.new(n => 1) .. D.new(n => 3);
is-deeply $r.map(*.n).List, (1, 2, 3), '.map on a Range held in a $ variable';
is $r.elems, 3, '.elems on a Range held in a $ variable';
is $r.^name, 'Range', 'the variable still holds the Range';

my @a = D.new(n => 1) .. D.new(n => 3);
is @a.elems, 3, 'assigning to an array expands the Range';

is-deeply (D.new(n => 1) ..^ D.new(n => 3)).list.map(*.n).List, (1, 2),
    'an excluded end stops before it';
my $seen = '';
for D.new(n => 1) ^.. D.new(n => 3) -> $x { $seen ~= $x.n }
is $seen, '23', 'for over a Range with an excluded start';
