use Test;

# `∘` composes Callables alone (#23740).

plan 8;

throws-like { 5 ∘ 4 }, X::Multi::NoMatch, message => /'infix:<o>(Int:D, Int:D)'/, 'two Ints';
throws-like { { 4 } ∘ 5 }, X::Multi::NoMatch, 'a Callable and an Int';
throws-like { &abs ∘ Int }, X::Multi::NoMatch, 'a type object';
throws-like { [o] 5, 4 }, X::Multi::NoMatch, 'the reduction';
is (&abs ∘ -*)(3), 3, 'two Callables';
is ([o] &abs, -*, * + 1)(3), 4, 'a reduction of Callables';
throws-like { class { has $.x; submethod BUILD(:$!x!) { } }.new }, Exception,
    message => "Required named parameter 'x' not passed", 'an attributive parameter is named without its twigil';
throws-like 'class { has Int:D $.x }', X::Syntax::Variable::MissingInitializer,
    message => /'Attribute definition of type Int:D needs to be marked as required'/, 'an attribute that wants a value';
