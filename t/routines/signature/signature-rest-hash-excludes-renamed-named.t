use Test;

# A slurpy `*%rest` excludes every key a named parameter binds, including
# each level of a rename chain; a signature without a slurpy rejects an
# unknown named argument. The exclusion set is built only when a slurpy
# reads it (#7573), so both shapes must behave as before.

plan 7;

sub rest(:color(:$colour), *%rest) { "$colour|" ~ %rest.keys.sort.join(',') }
is rest(:color<red>, :size<L>), 'red|size', 'outer rename key is excluded from %rest';
is rest(:colour<red>, :size<L>), 'red|size', 'inner rename key is excluded from %rest';

sub chain(:variety(:style(:$sort)), *%r) { "$sort|" ~ %r.keys.sort.join(',') }
is chain(:style<a>, :x(1)), 'a|x', 'a nested rename chain excludes every level';

sub hot(:color(:$colour)) { $colour + 1 }
my $s = 0;
$s += hot(:color($_)) for ^1000;
is $s, [+](1..1000), 'a renamed named parameter binds in a hot loop';
is hot(:colour(41)), 42, 'the inner name binds too';
throws-like { hot(:shade(1)) }, X::AdHoc, message => /'Unexpected named argument'/,
    'an unknown named argument is still rejected';

sub pos-rest(:$a, *@r) { "$a|{@r.elems}" }
is pos-rest(1, 2, :a<x>), 'x|2', 'a positional slurpy does not take the named argument';
