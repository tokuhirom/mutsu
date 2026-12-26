use v6;
use Test;

# A bare word does not name a variable that has a sigil (#24778).

plan 45;

sub refused(Str $code) {
    throws-like $code, X::Undeclared::Symbols, $code, message => /'Undeclared routine' .* 'foo'/;
}

refused 'my $foo = 1; say foo';
refused 'state $foo = 1; say foo';
refused 'constant @foo = 1; say foo';
refused 'my $foo; $foo = 1; say foo';
refused 'my @foo; say foo';
refused 'my @foo; say foo.elems';
refused 'my @foo; foo[0] = 1';
refused 'my %foo; foo<a> = 1';
refused 'my $foo; foo';
refused 'my $foo; foo()';
refused 'sub f($foo) { foo }';
refused 'sub f($foo) { return foo }';
refused 'sub f($foo) { "a{foo}" }';
refused 'sub f($foo) { my $x = foo; }';
refused 'sub f(@foo) { foo.elems }';
refused 'sub f(:$foo) { foo }';
refused 'sub f(*@foo) { foo }';
refused 'class C { method m($foo) { foo } }';
refused '-> $foo { foo }';
refused 'for 1 -> $foo { foo }';
refused 'our $foo = 1; say foo';
refused 'constant $foo = 1; say foo';

for 'my $foo = 5; foo = 6', 'my $foo; my $bar; foo = $bar', 'sub f($foo is rw) { foo = 6 }' -> $code {
    throws-like $code, X::Syntax::InfixInTermPosition, $code, infix => '=';
}

# Nor does it name one of the scope around an `EVAL`.
{
    my $foo = 1;
    refused 'say foo';
    refused 'foo + 1';
    refused 'foo()';
    throws-like 'foo = 2', X::Syntax::InfixInTermPosition, 'an assignment to an outer `$foo`';
}
{
    my \foo = 1;
    is EVAL('foo + 1'), 2, 'an outer `\foo`';
    is (-> \bar { EVAL('bar') })(3), 3, 'an outer parameter `\bar`';
    my enum Kind <baz qux>;
    is EVAL('qux'), 'qux', 'an outer enum key';
    my class thing { };
    is EVAL('thing').^name, 'thing', 'an outer type with a lowercase name';
    my constant bletch = 4;
    is EVAL('bletch'), 4, 'an outer constant';
}

# What a bare word does name.
is EVAL('my \foo = 1; foo'), 1, '`my \foo`';
is EVAL('my constant foo = 2; foo'), 2, '`constant foo`';
is EVAL('my &foo = { 3 }; foo'), 3, '`my &foo`';
is EVAL('sub f(&foo) { foo }; f({ 4 })'), 4, 'a parameter `&foo`';
is EVAL('sub f(\foo) { return foo }; f(5)'), 5, 'a parameter `\foo`';
is EVAL('(-> \foo { foo })(6)'), 6, 'a block parameter `\foo`';
is EVAL('sub f(\foo) { foo = 7 }; f(my $x); $x'), 7, 'a store to a parameter `\foo`';
is EVAL('my \foo = my $; foo = 8; foo'), 8, 'a store to `\foo`';
is EVAL('my $foo = 1; my \bar = $foo; { my \foo = my $; foo = 9; foo }'), 9,
    '`\foo` beside an outer `$foo`';
is EVAL('my $foo = 1; sub foo { 10 }; foo'), 10, 'a routine beside `$foo`';
is EVAL('my @l; foo: for 1..3 -> $foo { push @l, $foo; next foo }; @l.elems'), 3,
    'a label beside `$foo`';
