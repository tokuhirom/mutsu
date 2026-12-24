use Test;

# The `$_` in a regex literal is the one of the scope the literal is written
# in, also when it is passed to a routine that matches it (#23607).

plan 15;

sub matches($text, $regex) { so $text ~~ $regex }
class Matcher { method matches($text, $regex) { so $text ~~ $regex } }

for a => 'b' {
    ok matches('xb', /"x{.value}"/), 'an interpolated block';
    ok matches('xb', /x <{ .value }>/), 'a regex block';
    ok matches('xb', rx/"x{.value}"/), 'an rx literal';
    ok matches('XB', rx:i/"x{.value}"/), 'an rx literal with an adverb';
    ok Matcher.matches('xb', /"x{.value}"/), 'passed to a method';
}
for 'b' {
    ok matches('xb', /x $_/), 'the bare topic';
    ok matches('xb', /x $(.lc)/), 'an interpolated expression';
    nok matches('xc', /x $_/), 'it is not the subject';
    is-deeply <xb xc>.grep(/x "{$_}"/).List, ('xb',), 'grep with an interpolated block';
    is <xb xc>.first(/x $_/), 'xb', 'first';
    my $seen;
    matches('xb', /x { $seen = $_ }/);
    is $seen, 'b', 'a code block';
}
sub named(:$regex) { so 'xb' ~~ $regex }
for 'b' { ok named(regex => /x $_/), 'a named argument' }

# ---- an rx literal as the needle of contains ----

ok 'xb'.contains(rx/xb/), 'contains takes an rx literal';
ok 'xB'.contains(rx:i/xb/), '... with an adverb';
nok 'xB'.contains(rx/xb/), '... which matches as a regex';
