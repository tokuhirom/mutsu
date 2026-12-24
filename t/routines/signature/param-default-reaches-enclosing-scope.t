use Test;

# A parameter's default and `where` clause belong to the scope that declares
# the routine (#23522): the routines and variables of that scope are reached
# on every entry of it, and a write to a variable is kept.

plan 12;

sub twice(&c) { (c(1), c(2)) }

is twice(-> $x { my sub t($v) { $x * 10 + $v }; my sub f($v, $w = t($v)) { $w }; f(3) }), (13, 23),
    'a default calls a sub of the same block, on each entry';
is twice(-> $x { my sub t($v) { 2 * $v }; my sub f($v, &c = &t) { c($v) }; f($x) }), (2, 4),
    'a default names a sub of the same block';
is twice(-> $x { my sub t($v) { $v > 0 }; my sub f($v where { t($v) }) { $v }; f($x) }), (1, 2),
    'a where clause calls one';
is twice(-> $x { my sub t($v) { $x * $v }; my &f = -> $v, $w = t($v) { $w }; f(5) }), (5, 10),
    'so does the default of a pointy block';
is twice(-> $x { my sub t($v) { $x * $v }; my sub f([$v, $w = t($v)]) { $w }; f((5,)) }), (5, 10),
    'and a default in a sub-signature';

sub in-sub($x) { my sub t($v) { $x * $v }; my sub f($v, $w = t($v)) { $w }; f($x) }
is (in-sub(3), in-sub(4)), (9, 16), 'the same in a routine body';

is twice(-> $x { my $n = 0; my sub f($w = $n++) { $w }; f(); f(); $n }), (2, 2),
    'a write in a default is kept';
is twice(-> $x { my $n = 0; my sub f($w = do { $n++; 3 }) { $w }; f(); f(); $n }), (2, 2),
    'also from a block in the default';
is twice(-> $x { my $n = 0; my sub f($w where { $n++; 1 }) { $w }; f(1); f(1); $n }), (2, 2),
    'and from a where clause';
is twice(-> $x { my $n = 0; my sub f($w = $n++) { $n }; f(); f() }), (2, 2),
    'the body sees the write';
is twice(-> $x { my @r; my sub f($w = @r.push(1)) { $w }; f(); f(); @r.elems }), (2, 2),
    'a push in a default is kept';
is twice(-> $x { my $n = 0; my sub f($w = $n++) { $w }; f(7); f(8); $n }), (0, 0),
    'a default that is not needed does not run';
