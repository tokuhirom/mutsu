use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A slang's `pointy-block-starter` token runs on the slang host where the
# parser looks for a pointy block (ADR-15762 slice 5), so a token that is a
# regex rather than an alternation of literals works too: a character class
# with a lookahead.

plan 4;

use PointyStarterTokenSlang;

is-deeply (1, 2, 3).map(λ $x { $x + 1 }), (2, 3, 4).Seq, 'one class member opens a pointy block';
is (Λ $a, $b { $a ~ $b })('x', 'y'), 'xy', 'so does the other';
is (-> $x { $x * 2 })(3), 6, 'the built-in -> still does';
is (<-> $x { $x = 5; $x })(my $y = 1), 5, 'and <-> stays the read-write form';
