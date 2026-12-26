use Test;

# The error for inheriting from a stubbed `my class` names it as written.

plan 3;

try EVAL 'my class Stubbed { ... }; my class Child is Stubbed { }';
my $error = $! ~~ X::Comp::Group ?? $!.sorrows[0] !! $!;
isa-ok $error, X::Inheritance::NotComposed, 'the parent is not composed';
is $error.parent-name, 'Stubbed', 'the name of the parent';
is $error.child-name, 'Child', 'the name of the child';
