use Test;

# A regex literal interpolating a plain scalar keeps its parsed plan between
# matches (#19684). The plan must still follow everything it depends on:
# the variable's current value and kind, a code block's writes, a constant,
# and the package the match runs in.

plan 16;

# The value is read per match, not baked into the remembered plan.
my @got;
for <host port nope> -> $needle {
    @got.push: ~("x host12 port34" ~~ / $needle \d+ / // 'none');
}
is-deeply @got, ['host12', 'port34', 'none'], 'the value is read on each match';

# The same literal, its variable rebound between matches in one loop.
my $word = 'a';
my @seen;
for ^3 {
    @seen.push: so "b" ~~ / $word /;
    $word = 'b';
}
is-deeply @seen, [False, True, True], 'a rebound variable matches its new value';

# Metacharacters in the value stay literal on every match.
my $meta = '.+';
nok "abc" ~~ / $meta /, 'a value with metacharacters matches literally (miss)';
ok "a.+c" ~~ / $meta /, 'a value with metacharacters matches literally (hit)';

# A variable that changes kind between matches: Str, then Regex, then Str.
my $v = 'b';
my @kinds;
for 'b', / \d /, 'z' -> $x {
    $v = $x;
    @kinds.push: so "ab1" ~~ / a $v /;
}
is-deeply @kinds, [True, False, False], 'a value that changes kind is honoured';
$v = / b /;
ok "ab1" ~~ / a $v /, 'a Regex value interpolates as a regex';

# A code block's write is read where the cursor reaches the atom.
my $late = 'x';
is ~("ab" ~~ / a { $late = 'b' } $late /), 'ab', 'a code block write is seen';
$late = 'x';
is ~("ab" ~~ / a { $late = 'b' } $late /), 'ab', 'and seen again on the next match';

# A constant is spliced, and stays so.
constant $K = 'q';
ok "xq" ~~ / x $K /, 'a constant interpolates';
nok "xr" ~~ / x $K /, 'a constant does not match other text';

# The captures of a memoized plan are fresh per match.
my $n = 'k';
"k1 k2" ~~ / $n (\d) /;
is ~$0, '1', 'first capture';
"k7" ~~ / $n (\d) /;
is ~$0, '7', 'a later match binds its own capture';

# `<$rx>` keeps its parse while `$rx` holds the same Regex, and re-parses
# when it is rebound: to another Regex, or to a Str.
my $rx = / 'ab' /;
my @rx-hits;
for ^2 { @rx-hits.push: so "xaby" ~~ / <$rx> / }
$rx = / 'zz' /;
@rx-hits.push: so "xaby" ~~ / <$rx> /;
@rx-hits.push: so "xzzy" ~~ / <$rx> /;
is-deeply @rx-hits, [True, True, False, True], 'a rebound Regex is honoured';
$rx = 'y';
ok "xaby" ~~ / <$rx> /, 'a Str value interpolates as a pattern';
$rx = 'q';
nok "xaby" ~~ / <$rx> /, 'and a new Str value is read';
$rx = / 'ab' /;
is ~("xaby" ~~ / x <$rx> /), 'xab', 'back to a Regex value';
