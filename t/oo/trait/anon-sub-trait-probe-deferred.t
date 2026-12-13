use Test;

# A routine literal asks for a `trait_mod:<is>` handler only once it carries a
# custom trait: one with none builds without the probe, and one with a trait
# still reaches the user's handler, or is refused in EVAL without one.

plan 4;

my @made = (^3).map: { sub ($x) { $x * 2 } };
is @made.map({ .(5) }).join(','), '10,10,10', 'trait-less routine literals build and run';

my @seen;
multi trait_mod:<is>(Routine $r, :$tagged!) { @seen.push: $tagged }
my $s = sub ($y) is tagged('yes') { $y + 1 };
is $s(1), 2, 'a routine literal with a custom trait still runs';
is @seen.join(','), 'yes', 'its trait reached the trait_mod:<is> handler';

my $other = sub () is test-assertion { 42 };
is $other(), 42, 'is test-assertion on a literal is accepted';
