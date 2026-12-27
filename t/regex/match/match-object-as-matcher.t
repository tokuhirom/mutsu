use v6;
use Test;

# Smartmatching against a Match answers that Match.

plan 3;

my $match = "abc" ~~ /b/;
my $text = "zzz";
isa-ok ($text ~~ $match), Match, "the answer is a Match";
is ($text ~~ $match).from, 1, "the one on the right";
ok ($text ~~ $match) === $match, "itself";
