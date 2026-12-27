use v6;
use Test;
use lib 't/lib';
use TraitOnNestedSub;

# `Inner::make()` in `module TraitOnNestedSub` calls the code object that a
# trait changed, not the routine's own body (Cairo's `is native` subs).

plan 6;

is TraitOnNestedSub::of-class(1), "role:1", "an our sub of a nested class, by its short name";
is TraitOnNestedSub::of-package(2), "role:2", "an our sub of a nested package, by its short name";
is TraitOnNestedSub::Inner::make(3), "role:3", "by its full name";
is TraitOnNestedSub::Inner.make-one(4), "role:4", "from a method of its class";
is $at-load, "role:0", "while the module loads";
is TraitOnNestedSub::of-class(5), "role:5", "a second call";
