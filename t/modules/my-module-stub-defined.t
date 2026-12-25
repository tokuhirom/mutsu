use Test;

# The definition of a stubbed `my module` did not count as one, and the
# program ended with "packages were stubbed but not defined" (RakuLaws).

plan 4;

lives-ok { EVAL 'my module S { ... }; my module S { }; 1' }, 'a my module';
is EVAL('my module T { ... }; my module T { our $x = 3 }; $T::x'), 3, 'its members are found';
throws-like 'my module U { ... }; 1', X::Package::Stubbed, 'an undefined one is still reported',
    message => /'U'/;
lives-ok { EVAL 'module V { ... }; module V { }; 1' }, 'an our module as before';
