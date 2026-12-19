use Test;
use lib 't/lib-return-type-module-my-class';
use ReturnTypeMyClass;

# An exported sub whose return type is a `my class` of its module accepts its
# own instance in the caller, also when the value comes out of a block
# (hide-methods, #22726).

plan 4;

class A { }

my $v = A.&make-vault;
ok $v.defined, 'a block-produced value passes the module-lexical return type';
is $v.class-name, 'A', 'and is the module class instance';
ok make-vault(Int).defined, 'again on a later call';
ok make-vault-direct().defined, 'a directly returned instance passes too';
