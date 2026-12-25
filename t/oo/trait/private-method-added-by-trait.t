use lib 't/lib';
use Test;
use AddsPrivateMethodTrait;

# A trait can add private methods while the class is composed, so the check of
# private calls must not refuse a class one of whose members has such a trait
# (AttrX::Mooish, #24209).

plan 5;

class ByAttribute {
    has $.foo is with-checker;
    method ask { self!has-foo }
}
is ByAttribute.new.ask, 'has foo', 'a private method added by the trait of an attribute';

class ByPrivateAttribute {
    has $!bar is with-checker;
    method ask { self!has-bar }
}
is ByPrivateAttribute.new.ask, 'has bar', '... of a private attribute';

class ByMethod {
    method baz is with-twin { }
    method ask { self!twin-baz }
}
is ByMethod.new.ask, 'twin of baz', '... and of a method';

subtest 'a class in a nested block' => {
    plan 1;
    my class Nested {
        has $.foo is with-checker;
        method ask { self!has-foo }
    }
    is Nested.new.ask, 'has foo', 'the call finds the method';
};

throws-like 'class NoTrait { has $.foo is rw; method ask { self!has-foo } }',
    X::Method::NotFound, 'a class without such a trait is still checked';
