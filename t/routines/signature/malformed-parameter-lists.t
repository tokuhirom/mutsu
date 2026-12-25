use Test;

# What may follow a parameter (#23872).

plan 9;

for 'sub q($x,, $y) { }', '-> $x,, $y { }', ':($x = 1 X 5)', 'for 1 -> $x 5 { }',
    'if 1 -> $x 5 { }', 'my $b = -> $x 5 { }' -> $code {
    throws-like $code, X::Syntax::Malformed, "$code is malformed";
}

lives-ok { EVAL 'sub q1($x, $y,) { }' }, 'one trailing comma';
is EVAL('(if 1 -> $x { $x + 1 })'), 2, 'if with a parameter';
is EVAL('(for 1, 2 -> $x, { $x + 1 }).join(",")'), '2,3', 'a trailing comma before the block';
