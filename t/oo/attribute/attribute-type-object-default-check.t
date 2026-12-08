use Test;

plan 9;

throws-like 'class { has Int:D $.a = Int }', X::TypeCheck::Attribute::Default,
    name => '$!a', 'a type-object default never satisfies :D';
throws-like 'class { has Int $.a = Str }', X::TypeCheck::Attribute::Default,
    'a type-object default of the wrong type';
throws-like 'class { has Int $.a = Any }', X::TypeCheck::Attribute::Default,
    'a wider type object does not match';
throws-like 'use attributes :D; class { has Int $.a = Int }', X::TypeCheck::Attribute::Default,
    'the :D default from use attributes applies';

is class { has Int:U $.a = Int }.new.a, Int, 'Int:U takes Int';
is class { has Int   $.a = Int }.new.a, Int, 'Int takes Int';
is class { has Numeric $.a = Int }.new.a, Int, 'a subtype matches';
lives-ok { EVAL 'class { has Any $.a = Mu }' }, 'a Mu default is left to construction';

sub Foo() { 42 }
is class { has Int $.a = Foo }.new.a, 42, 'a bare word that is not a type runs';
