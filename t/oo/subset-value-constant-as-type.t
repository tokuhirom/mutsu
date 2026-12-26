use v6;
use Test;

# A constant with a value, or a number the setting names, as the type of a
# declaration: a parameter takes that value only, a variable and an attribute
# have nothing to start from.
plan 11;

constant K = 5;

throws-like 'constant K = 5; my K $x;', X::Syntax::Variable::MissingInitializer,
    'a variable without an initializer';
throws-like 'my pi $x;', X::Syntax::Variable::MissingInitializer,
    '... typed by a number of the setting';
throws-like 'enum E <a b>; my E::a $x;', X::Syntax::Variable::MissingInitializer,
    '... typed by an enum value';
throws-like 'constant J = 5; class B { has J $.x }', X::Syntax::Variable::MissingInitializer,
    'an attribute without a default';

throws-like { my $six = 6; my K $x = $six }, X::TypeCheck::Assignment,
    message => /'expected 5 but got 6'/, 'a variable names the value it wants';
throws-like { my $a = 'a'; my K $x = $a }, X::TypeCheck::Assignment,
    message => /'expected Int but got Str ("a")'/, '... or its type';
class A { has K $.x is required }
throws-like { A.new(x => 6) }, X::TypeCheck::Assignment,
    message => /'expected 5 but got 6'/, 'so does an attribute';

sub f(K $x) { "K $x" }
is f(5), 'K 5', 'a parameter';
dies-ok { f(6) }, '... takes no other value';
sub g(pi $x) { 'pi' }
is g(pi), 'pi', 'a number of the setting as the type of a parameter';
dies-ok { g(3e0) }, '... takes no other value';
