use Test;

# https://github.com/tokuhirom/mutsu/issues/24549
# The Pairs a list method hands out of a hash share the containers of its values.

plan 37;

{ my %h = a => 2, b => 1; .value = 1 for %h.reverse; is-deeply %h, {a => 1, b => 1}, '.value = 1 for %h.reverse' }
{ my %h = a => 2, b => 1; .value = 1 for %h.head(2); is-deeply %h, {a => 1, b => 1}, '.value = 1 for %h.head(2)' }
{ my %h = a => 2, b => 1; .value++ for %h.sort; is-deeply %h, {a => 3, b => 2}, '.value++ for %h.sort' }
{ my %h = a => 2, b => 1; .value++ for %h.sort(*.value); is-deeply %h, {a => 3, b => 2}, '.value++ for %h.sort(*.value)' }
{ my %h = a => 2, b => 1; .value = 7 for %h.sort({ $^a.key leg $^b.key }); is-deeply %h, {a => 7, b => 7}, '.value = 7 for %h.sort({ $^a.key leg $^b.key })' }
{ my %h = a => 2, b => 1; %h.sort(*.key)[0].value = 9; is-deeply %h, {a => 9, b => 1}, '%h.sort(*.key)[0].value = 9' }
{ my %h = a => 2, b => 1; $_++ for %h.sort(*.value)>>.value; is-deeply %h, {a => 3, b => 2}, '$_++ for %h.sort(*.value)>>.value' }
{ my %h = a => 2, b => 1; my @p = %h.sort; @p[0].value = 9; is-deeply %h, {a => 9, b => 1}, 'my @p = %h.sort; @p[0].value = 9' }
{ my %h = a => 2, b => 1; my $p = %h.sort.head; $p.value = 9; is-deeply %h, {a => 9, b => 1}, 'my $p = %h.sort.head; $p.value = 9' }
{ my %h = a => 2, b => 1; my $p = %h.first; $p.value++; $p.value = 9 if $p.key eq 'a'; %h = c => 1; is-deeply %h, {c => 1}, 'a kept Pair' }
{ my %h = a => 2, b => 1; .value = 3 for %h.tail(2); is-deeply %h, {a => 3, b => 3}, '.value = 3 for %h.tail(2)' }
{ my %h = a => 2, b => 1; .value = 3 for %h.grep(*.value > 1); is-deeply %h, {a => 3, b => 1}, '.value = 3 for %h.grep(*.value > 1)' }
{ my %h = a => 2, b => 1; .value = 3 for %h.skip(0); is-deeply %h, {a => 3, b => 3}, '.value = 3 for %h.skip(0)' }
{ my %h = a => 2, b => 1; %h.sort.map({ .value = 4 }); is-deeply %h, {a => 4, b => 4}, '%h.sort.map({ .value = 4 })' }
{ my %h = a => 2, b => 1; %h.sort(*.value).map({ .value = 4 }); is-deeply %h, {a => 4, b => 4}, '%h.sort(*.value).map({ .value = 4 })' }
{ my %h = a => 2, b => 1; for %h.sort -> $p { $p.value *= 3 }; is-deeply %h, {a => 6, b => 3}, 'for %h.sort -> $p { $p.value *= 3 }' }
{ my %h = a => 2, b => 1; for %h.sort(-*.value) -> (:$key, :$value! is raw) { $value = $key }; is-deeply %h, {a => 'a', b => 'b'}, 'for %h.sort(-*.value) -> (:$key, :$value! is raw) { $value = $key }' }
{ my %h = a => 2, b => 1; for %h.sort -> $p, $q { $p.value = $q.value }; is-deeply %h, {a => 1, b => 1}, 'for %h.sort -> $p, $q { $p.value = $q.value }' }
{ my %h = a => 2, b => 1; %h.min(*.value).value = 40; is-deeply %h, {a => 2, b => 40}, '%h.min(*.value).value = 40' }
{ my %h = a => 2, b => 1; %h.max(*.value).value = 40; is-deeply %h, {a => 40, b => 1}, '%h.max(*.value).value = 40' }
{ my %h = a => 2, b => 1; my ($p, $q) = %h.sort; $p.value = 6; is-deeply %h, {a => 6, b => 1}, 'my ($p, $q) = %h.sort; $p.value = 6' }
{ my %h = a => 2, b => 1; .value = 3 for %h.sort.reverse; is-deeply %h, {a => 3, b => 3}, '.value = 3 for %h.sort.reverse' }
{ my %h = a => 2, b => 1; .value = 3 for reverse %h; is-deeply %h, {a => 3, b => 3}, '.value = 3 for reverse %h' }
{ my %h = a => 2, b => 1; .value = 3 for sort %h; is-deeply %h, {a => 3, b => 3}, '.value = 3 for sort %h' }
{ my %h = a => 2, b => 1; sub f($p) { $p.value = 8 }; f($_) for %h.sort; is-deeply %h, {a => 8, b => 8}, 'sub f($p) { $p.value = 8 }; f($_) for %h.sort' }
{ my %h = a => 2, b => 1; my @s = %h.sort(*.value); .value = 0 for @s; is-deeply %h, {a => 0, b => 0}, 'my @s = %h.sort(*.value); .value = 0 for @s' }
{ my %h = a => 2, b => 1; %h.sort.head.value = 0; is-deeply %h, {a => 0, b => 1}, '%h.sort.head.value = 0' }
{ my %h = a => 2, b => 1; .value.=succ for %h.sort; is-deeply %h, {a => 3, b => 2}, '.value.=succ for %h.sort' }
{ my %h = a => 2, b => 1; given %h.sort[0] { .value = 11 }; is-deeply %h, {a => 11, b => 1}, 'given %h.sort[0] { .value = 11 }' }
{ my $h = {a => 2, b => 1}; .value++ for $h.sort; is-deeply $h, {a => 3, b => 2}, 'a hash in a scalar' }
{ my %h = x => {a => 2, b => 1}; .value++ for %h<x>.sort; is-deeply %h<x>, {a => 3, b => 2}, 'in an element' }
{ my %m is Map = a => 2; throws-like { .value = 1 for %m.sort }, X::Assignment::RO, 'a Map has no containers' }
{ my Int %h = a => 2; throws-like { .value = 'x' for %h.sort }, X::TypeCheck::Assignment, 'the type is checked' }
{ my %h = a => 2, b => 1; my @k; for %h.sort { @k.push(.key); .value = 0 }; is @k, <a b>, 'the order stays' }
{ my %h{Int} = 1 => 2; for %h.sort { .value = .key }; is-deeply %h{1}, 1, 'an object hash' }
{ class S is Hash { method sort { 'mine' } }; my $s = S.new; is $s.sort, 'mine', 'a method of a subclass' }
{ my @a = 3, 1; is @a.sort, (1, 3), 'an array' }
