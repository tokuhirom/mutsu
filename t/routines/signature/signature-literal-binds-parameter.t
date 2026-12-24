use Test;

# https://github.com/tokuhirom/mutsu/issues/23442
# `$p := …` to a read-only parameter is refused, but a signature literal on
# the left may name that parameter: rakudo binds it.

plan 5;

is (sub ($p) { :($p) := \(4); $p })(1), 4, 'a parameter';
is (sub ($p, $q) { my $z; :($z, $q) := \(4, 5); "$z $q" })(1, 2), '4 5',
    'a variable and a parameter';
my @seen;
for 1, 2 -> $p { :($p) := \($p + 3); @seen.push: $p }
is-deeply @seen, [4, 5], 'a loop variable';

throws-like 'sub f($p) { $p := 4 }', X::Bind::Rebind, 'a plain bind is refused';
throws-like 'sub f($p) { :(\a) := \(4); $p := 4 }', X::Bind::Rebind,
    'and so is one after a signature literal';
