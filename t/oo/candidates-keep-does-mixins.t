use Test;

# #19955: a routine's `.candidates` are its dispatcher's own objects, as in
# rakudo: a role a `does` mixed into one is still on it the next time
# `.candidates` is asked, for a proto method reached through `.^find_method`
# (including through the Method object already held) and for a proto sub.
# Expectations are rakudo 2026.11's.

plan 9;

role CP { has $.definition is rw }

class Fam {
    proto method item(|) {*}
    multi method item(Int $x) { 1 }
    multi method item(Str $x) { 2 }
}

my $m = Fam.^find_method('item');
$_ does CP for $m.candidates;
is $m.candidates.grep({ .^can('definition') }).elems, 2,
    'a role mixed into each method candidate is still on it';
.definition = 'x' for $m.candidates;
is-deeply $m.candidates.map(*.definition).List, <x x>,
    'an attribute the role added keeps its value';
is Fam.^find_method('item').candidates[0].^name, 'Method+{CP}',
    'a fresh lookup sees it too';
ok $m.candidates[0] === $m.candidates[0], 'one candidate is one object';
is Fam.item(1), 1, 'the method still dispatches';

proto sub fam(|) {*}
multi sub fam(Int $x) { 1 }
multi sub fam(Str $x) { 2 }

my $c = &fam.candidates[1];
$c does CP;
is &fam.candidates[1].^name, 'Sub+{CP}', 'a role mixed into a sub candidate is still on it';
ok so &fam.candidates[1].^can('definition'), '... with its attribute';
is &fam.candidates[0].^name, 'Sub', 'the other candidate is untouched';
is fam("a"), 2, 'the sub still dispatches';
