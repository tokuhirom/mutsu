use Test;

# A regex value a parse-time BEGIN (or a constant's initializer, which runs at
# parse time) leaves is carried into the unit as it is: the RakuAST frontend
# holds it in a literal node, as rakudo's `RakuAST::Literal` does (#20558).
# Outputs checked against rakudo 2026.11.

plan 8;

my $r = BEGIN rx/a/;
ok "a" ~~ $r, 'BEGIN rx/.../ gives a regex';

my $s = BEGIN { my $n = "q"; rx/<$n>/ };
ok "q" ~~ $s, 'a regex closing over a BEGIN block variable';

BEGIN my $w = rx:i/b/;
ok "B" ~~ $w, 'BEGIN my $x = rx:i/.../ keeps the adverb';

constant R = rx/a/;
ok "a" ~~ R, 'a constant holding a regex';

constant M = "abc" ~~ /b/;
is ~M, 'b', 'a constant holding a match';

constant T = "xyz".subst(/y/, "Y");
is T, 'xYz', 'a constant computed with a regex';

constant L = (rx/c/, rx/d/);
ok "d" ~~ L[1], 'a constant list of regexes';

my @a = 1, 2;
constant N = do { "aa" ~~ m:g/a/; @a.elems };
is N, 0, 'a regex in a constant initializer runs at parse time';
