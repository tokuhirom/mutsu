use Test;

plan 9;

# `-> @_` / `-> %_` on a control statement declares the variable for its block
# (#23454, #23462).
my @seen;
for [1, 2], [3, 4] -> @_ { @seen.push: @_.map(-> $x { $x + @_.elems }).List }
is-deeply @seen, [(3, 4), (5, 6)], 'for -> @_';

my %h = a => [1, 2];
my @w;
with %h<a> -> @_ { @w = @_.map(-> $x { $x * 2 }) }
is-deeply @w, [2, 4], 'with -> @_';

my $keys;
with %h -> %_ { $keys = do { %_.keys.join } }
is $keys, 'a', 'with -> %_';

if [5] -> @_ { is-deeply @_, [5], 'if -> @_' }

for [1], 'x' -> @_, $x { is "@_[0]$x", '1x', 'beside another parameter' }

throws-like 'for 1 -> $x { @_ }', X::Signature::Placeholder, 'a pointy block without one';

# A coercion to an enum leaves the enum's type object alone (#23458).
enum Mode (:System<system>, :User<user>);
sub inner(Mode(Str) :$m) { $m }
sub outer(Mode(Str) :$m) { inner(:$m) }
ok outer() === Mode, 'an omitted enum argument passed on';
is outer(m => 'user'), User, 'a converted one';
ok inner(m => 'none') ~~ Failure, 'no such value';
