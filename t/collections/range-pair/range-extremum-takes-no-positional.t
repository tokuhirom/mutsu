use Test;

# Range.max and Range.min have a `:by` and no positional parameter.
plan 8;

throws-like { (1 .. 5).max({ -$_ }) }, X::Multi::NoMatch, 'max with a block';
throws-like { (1 .. 5).min(&infix:<cmp>) }, X::Multi::NoMatch, 'min with a routine';
throws-like { (1 .. 5).max(1) }, X::Multi::NoMatch, 'max with a number';
is (1 .. 5).max(:by({ -$_ })), 1, 'max with :by';
is (1 .. 5).min(:by({ -$_ })), 5, 'min with :by';
is (1 .. 5).max, 5, 'max alone';
is (1, 2, 3).max({ -$_ }), 1, 'a List takes a block';
is max(1 .. 5, :by({ -$_ })), 1, 'so does the sub, by name';
