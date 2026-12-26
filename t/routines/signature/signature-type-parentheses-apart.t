use Test;

# Parentheses apart from a type are no coercion (#24339), and who can declare
# an `@_`. This file passes under both mutsu and raku.

plan 18;

for 'sub f(Int (Str) $x) { }', 'sub f(Int () $x) { }', '-> Int (Str) $x { }' {
    throws-like $_, X::Syntax::Malformed, $_, what => 'parameter';
}
throws-like 'sub f(--> Int ()) { "3" }', X::Syntax::Malformed, 'a return type';
is (sub (Int(Str) $x) { $x.raku })("3"), '3', 'Int(Str) is a coercion';
is (sub (Int() $x) { $x.raku })("3"), '3', 'Int() is a coercion';
is (sub (--> Int()) { "3" })().raku, '3', '... of what a routine returns';
is (sub (List ($a, $b)) { "$a-$b" })((1, 2)), '1-2', 'a type and a sub-signature';

for '-> { my @_ = 1 }' => '@_',
    '-> $x { my %_ }' => '%_',
    'for 1 -> $x { my @_ = 5 }' => '@_',
    'if 1 -> $x { my @_ = 5 }' => '@_',
    'my class A { method m { my @_ = 1 } }' => '@_' {
    throws-like .key, X::Redeclaration, .key, symbol => .value,
        message => /"Redeclaration of symbol '{.value}' as a placeholder parameter"/;
}
dies-ok { EVAL 'my class A { method m { my ($a, %_) = 1, 2, 3 } }' }, 'a method has a %_';
is (-> $x { my ($a, @_) = 1, 2; "$a @_[]" })(3), '1 2', 'a list in a pointy block';
is (-> $x { my ($a, @_) = 1, 2; 5 })(3), '5', '... that does not read it';

{
    my class A { has $.a = &?BLOCK }
    is A.new.a.arity, 2, 'the method of an attribute default takes a topic';
    is A.new.a.count, 2, '... and no more';
}
