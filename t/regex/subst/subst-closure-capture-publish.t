use Test;

# A `.subst` replacement block sees the match's `$/`, its positional captures
# (`$0` .. `$11` and beyond) and its named ones while it runs, and the caller's
# `$_` afterwards. Expected values are rakudo's.

plan 10;

is "user3 user42".subst(/ 'user' (\d+) /, { 'u' ~ $0 }, :g), 'u3 u42',
    'a positional capture inside the block';

is "ab".subst(/ (a) (b) /, { "$1$0" }), 'ba', 'two positional captures';

my $twelve = "abcdefghijkl";
is $twelve.subst(/ (.)(.)(.)(.)(.)(.)(.)(.)(.)(.)(.)(.) /, { "$11$10$0" }), 'lka',
    'positional captures past the ninth';

is "k=v".subst(/ $<key>=(\w) '=' $<val>=(\w) /, { "$<val>=$<key>" }), 'v=k',
    'named captures inside the block';

is "x1 y2".subst(/ (\w) (\d) /, -> $m { $m[1] ~ $m[0] }, :g), '1x 2y',
    'a pointy block receives the Match';

$_ = 'outer';
"a1".subst(/ (\d) /, { $_ });
is $_, 'outer', 'the caller topic is restored after the block';

"q9" ~~ / (q) /;
my $s = "z7".subst(/ (\d) /, { "<$0>" });
is $s, 'z<7>', 'the block sees the subst match, not an earlier one';
is ~$0, '7', "afterwards the caller's \$0 is the subst's, as .subst sets \$/";

my $n = 0;
is "aaa".subst(/a/, { ++$n }, :g) ~ " $n", '123 3', 'a closed-over counter across :g matches';

is "1x2".subst(/ [ $<d>=(\d) | $<w>=(<[a..z]>) ] /, { $<d> ?? "D" !! "W" }, :g), 'DWD',
    'a named capture present in one match and absent in the next';
