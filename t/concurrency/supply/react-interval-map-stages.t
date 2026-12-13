use v6;
use Test;

# A react whenever over a stage (`.map`, `.grep`) of `Supply.interval` gets the
# ticks instead of ending at once (#21808).

plan 4;

my @g;
react { whenever Supply.interval(0.02).map(*.Str) { @g.push: $_; done if @g == 2 } }
is @g.join(' '), '0 1', 'a mapped interval delivers its ticks';

my @h;
react { whenever Supply.interval(0.02).head(2).map(*.Str) { @h.push: $_ } }
is @h.join(' '), '0 1', 'a head-limited mapped interval delivers two ticks and ends';

my @i;
react { whenever supply { whenever Supply.interval(0.02).head(2).map(* + 10) -> $e { emit $e } } { @i.push: $_ } }
is @i.join(' '), '10 11', 'inside a supply block';

my $closed = False;
react { whenever Supply.interval(0.02).head(2).on-close({ $closed = True }) { } }
ok $closed, 'an on-close callback runs when the head limit ends the react';
