use v6;
use Test;

# The code of an `EVAL` with a trait nothing takes never starts (#24578).

plan 18;

my @ran;
sub refused(Str $code, Mu $type) {
    @ran = ();
    throws-like { EVAL '@ran.push: 1; ' ~ $code }, $type, $code;
    is +@ran, 0, "$code: nothing ran";
}

my constant Trait = X::Comp::Trait::Unknown;
my constant Parent = X::Inheritance::UnknownParent;

refused 'my class A { method f is foo { } }', Trait;
refused 'my sub f is foo { }', Trait;
refused 'my class A { has $.x is foo }', Trait;
refused 'my class A is foo { }', Parent;
refused 'my class A is Foo { }', Parent;
refused 'my grammar A is foo { }', Parent;

{
    my @seen;
    multi sub trait_mod:<is>(Method $m, :$foo!) { @seen.push: 'method' }
    multi sub trait_mod:<is>(Mu:U $m, :$foo!) { @seen.push: 'type' }
    EVAL 'my class A is foo { method f is foo { } }';
    is @seen.sort.join(' '), 'method type', 'a handler around the EVAL takes the trait';
}
{
    my class lower { }
    is EVAL('my class A is lower { }; A.^mro[1].^name'), 'lower', 'a type around the EVAL is a parent';
    my class Store is Hash { }
    is EVAL('my %h is Store; %h.^name'), 'Store', 'or the type of a variable';
}
lives-ok { EVAL 'my sub f is test-assertion { }' }, "Test's own trait";
lives-ok { EVAL 'my class A { class B { }; also is B }' }, 'a parent the body declares';
is EVAL('my class A is Hash::Ordered { }; A.new("b", 1, "a", 2).keys.join'.AST), 'ba',
    'a tree with a parent of the setting';
