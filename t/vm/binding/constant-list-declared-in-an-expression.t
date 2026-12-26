use Test;

# `(constant @L = 1, 2)` as part of an expression binds and gives the List, as
# the statement does.

plan 8;

is (constant @L = 1, 2).^name, 'List', 'the value of @L';
is-deeply @L, (1, 2), 'and the constant';
is (constant @A = [1, 2]).^name, 'Array', 'an Array stays one';
is (constant %M = a => 1, b => 2).^name, 'Map', 'a Map from pairs';
is (constant %P = a => 1).^name, 'Pair', 'a single Pair';
is (constant @ = 1, 2).^name, 'List', 'without a name';
sub kind(@l) { @l.^name }
is kind(constant @Z = 1, 2), 'List', 'an argument';
is (do { constant @K = 3, 4 }).^name, 'List', 'the value of a do block';
