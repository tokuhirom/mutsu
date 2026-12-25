use Test;

# A parenthesis glued to a parameter's variable is reserved for a shape; with a
# space it is a subsignature.

plan 19;

for 'sub f(@($a, $b)) { }', 'sub f(%(:$c)) { }', 'sub f($($a)) { }', 'sub f(&($a)) { }',
    '-> @($a, $b) { }', 'sub f(@x($a)) { }', 'sub f(%h(:$c)) { }', 'sub f($x($a)) { }',
    'sub f(Int @($a)) { }', 'for 1 -> @($a) { }', 'for 1, 2 -> $x, @($a) { }',
    'for 1 -> $x($a) { }' -> $code {
    try EVAL $code;
    ok ($! // '').Str.starts-with('Shape declaration with () is reserved'), $code;
}

sub spaced(@ ($a, $b)) { $a + $b }
is spaced((1, 2)), 3, 'a space makes it a subsignature';
sub named(@x ($a, $b)) { $a + @x.elems }
is named((1, 2)), 3, 'after a name too';
sub renamed(:x($y)) { $y }
is renamed(x => 4), 4, 'a renamed named parameter';
sub nested(:x($y) ($a, $b)) { $b }
is nested(x => (1, 2)), 2, 'a renamed parameter with a subsignature';
sub code(&c:(Int)) { c(1) }
is code(-> Int $a { $a + 1 }), 2, 'the signature of a code parameter';
sub defaulted($x = (5)) { $x }
is defaulted(), 5, 'a default in parentheses';
sub coerced(Int() $x) { $x }
is coerced("6"), 6, 'a coercion type';
