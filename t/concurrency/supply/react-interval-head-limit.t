use v6;
use Test;

# A `.head(N)` over `Supply.interval` limits what a react's `whenever` gets
# and ends it (#21769).

plan 3;

my @g;
react { whenever Supply.interval(0.02).head(2) { @g.push: $_ } }
is @g.join(' '), '0 1', 'a react whenever gets the first two ticks, then ends';

my $last = False;
react { whenever Supply.interval(0.02).head(1) { LAST { $last = True } } }
ok $last, 'its LAST phaser runs';

my @h;
react { whenever supply { whenever Supply.interval(0.02).head(2) -> $e { emit $e } } { @h.push: $_ } }
is @h.join(' '), '0 1', 'inside a supply block';
