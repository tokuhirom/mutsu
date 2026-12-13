use v6;
use Test;

# Inside a role with a defaulted type parameter the role's own name in a
# return type (`--> Fu:D`) accepts an object made from the role type object
# (`Fu.bless`, `Fu!priv`), not only one made from `self`. Found with the
# Future distribution. Identical under raku.

plan 6;

role Fu[::T = Any] {
    has $.x;
    method !nf { self.bless(x => 1) }
    method via-private(--> Fu:D) { Fu!nf }
    method via-bless(--> Fu) { Fu.bless(x => 2) }
    method via-self(--> Fu:D) { self.bless(x => 3) }
    method wrong(--> Fu) { 42 }
    method param(Fu $f --> Fu:D) { $f }
}

is Fu.via-private.x, 1, "RoleName!private result passes --> Fu:D";
is Fu.via-bless.x, 2, "RoleName.bless result passes --> Fu";
is Fu.via-self.x, 3, "self.bless result still passes";
ok Fu.via-bless ~~ Fu, "the result is a Fu";
throws-like { Fu.wrong }, X::TypeCheck::Return, "a non-Fu still fails the check";
is Fu.param(Fu.new(x => 4)).x, 4, "a typed parameter accepts it too";
