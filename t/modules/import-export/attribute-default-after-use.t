use Test;
use lib $?FILE.IO.parent(3).add('lib').Str;
use AliasHeadClass;

# In a unit that imports a module, a type object that can never be the default
# of an attribute was not refused at the declaration (RakuLaws).

plan 4;

throws-like 'class A1 { has Int:D $.a = Int }', X::TypeCheck::Attribute::Default, 'a type object under :D',
    name => '$!a';
throws-like 'class A2 { has Int $.a = Str }', X::TypeCheck::Attribute::Default, 'another type';
throws-like 'class { has Int:D $.a = Int }.new', X::TypeCheck::Attribute::Default, 'of an anonymous class';
lives-ok { EVAL 'class A3 { has Int $.a = Int }' }, 'its own type';
