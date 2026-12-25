use Test;

# A placeholder whose plain name the block has declared already is a
# redeclaration (#24249), also in a block that is run in place.

plan 9;

for '{ my $foo; $^foo }',        '$^foo',
    '{ my $foo; $:foo }',        '$:foo',
    '{ my @foo; @^foo }',        '@^foo',
    '{ my ($a, $b); $^b }',      '$^b',
    '{ state $foo; $^foo }',     '$^foo',
    'sub f { my $foo; $^foo }',  '$^foo' -> $code, $symbol {
    throws-like $code, X::Redeclaration, "$code", :$symbol,
        postfix => 'as a placeholder parameter';
}

lives-ok { EVAL '{ my $foo; my &b = { $^foo } }' }, 'a nested block has its own placeholder';
is EVAL('my &f = { my $x = $^foo; my $foo; $x }; f(1)'), 1,
    'a variable declared after the placeholder is only a worry';
is EVAL('my &f = { if True { my $foo = 3 }; $^foo }; f(1)'), 1,
    'a variable of a nested block does not count';
