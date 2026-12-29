use Test;

# What rakudo refuses while it parses: a trait's argument that breaks off, a
# dynamic variable in a package, a number behind a method's name.

plan 34;

my &missing = { throws-like $^code, X::Comp::AdHoc, message => /'Missing required term after infix'/, $code };

missing 'class A is foo(1 +) { }';
missing 'role A is foo(1 +) { }';
missing 'grammar A is foo(1 +) { }';
missing 'class A { has $.x is foo(1 +) }';
missing 'subset A of Int is foo(1 +)';
missing 'enum A is foo(1 +) <a b>';
missing 'constant A is foo(1 +) = 3';
missing 'class A is repr(1 +) { }';
missing 'class A is foo[1 +] { }';
throws-like 'class A is foo(1 2) { }', X::Syntax::Confused, 'two terms in an argument';

for <$ @ % &> -> $sigil {
    my $symbol = $sigil ~ '*A::B';
    throws-like "say $symbol", X::Dynamic::Package, symbol => $symbol, "say $symbol";
}
for '$*A::B = 3', 'my $*A::B = 3', 'our $*A::B', 'say "{$*A::B}"', 'say "$*A::B"',
    'say "@*A::B[]"', 'say "%*A::B<a>"', 'try { $*A::B }' -> $code {
    throws-like $code, X::Dynamic::Package, $code;
}
throws-like 'say $*A::', X::Dynamic::Package, symbol => '$*A::', 'no name behind the package';
throws-like 'say $*ENV::<A>', X::Dynamic::Package, symbol => '$*ENV::', 'a stash';
throws-like 'sub f($*A::B) { }', X::Syntax::Malformed, what => 'parameter', 'a parameter';
is '$*A::B', "\$*A::B", 'a string that says it is one';
is "a@*A::B.com", 'a@*A::B.com', 'an address';

throws-like '"a".substr :1', X::Syntax::Confused, 'a number behind a method';
throws-like '"a".uc :2<101>', X::Syntax::Confused, 'a radix number';
is 'abc'.substr(:from(1)) // 'abc', 'abc', 'a named argument';
is 'abc'.uc :a, 'ABC', 'an adverb';

throws-like 'say A::B * 1', X::Syntax::Confused, 'an operator behind an unknown name';
throws-like 'say A::B ** 2', X::Syntax::Confused, 'a power';
throws-like 'say A::B X 3', X::Syntax::Confused, 'a cross';
