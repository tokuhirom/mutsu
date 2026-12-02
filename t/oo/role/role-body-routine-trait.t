use Test;

# A user routine trait on a sub or method declared in a class or role body
# (#19944). The trait's argument reads the unit's compile-time lexicals (a
# `constant`, a BEGIN-set variable), and a trait that wraps the routine wraps
# what callers reach: the class's sub, the role's sub, the method a composing
# class or a pun dispatches to. `NativeHelpers::CStruct` declares
# `sub calloc(...) is native(stdlib)` in a parameterized role this way.
#
# Every package below names its sub differently: same-named subs of a
# parameterized role and another package share a wrap chain (#19979).

plan 9;

constant libname = 'nosuchlib-xyz';
my $begin-var;
BEGIN $begin-var = 'set at BEGIN';

multi sub trait_mod:<is>(Routine $r, :$probe!) { $r.wrap(-> |c { "probe=" ~ $probe.raku }) }

class K { sub qk() is probe(libname) { }; method m { qk() } }
role R { sub qr() is probe(libname) { }; method m { qr() } }
role P[::T] { sub qp() is probe(libname) { }; method m { qp() } }
role S { method m() is probe(libname) { 'plain' } }
class D does S { }

is K.m, 'probe="nosuchlib-xyz"', 'a class-body sub gets its trait, reading an outer constant';
is R.new.m, 'probe="nosuchlib-xyz"', 'a role-body sub reads the outer constant';
is P[Int].new.m, 'probe="nosuchlib-xyz"', '... in a parameterized role too';
is S.new.m, 'probe="nosuchlib-xyz"', "a punned role's method runs its trait's wrap";
is D.m, 'probe="nosuchlib-xyz"', 'a class composing the role runs it too';

role RB { sub qb() is probe($begin-var) { }; method m { qb() } }
is RB.new.m, 'probe="set at BEGIN"', 'a BEGIN-set variable reaches a role-body trait';

role RG { sub qg() is probe(GLOBAL::<libname>) { }; method m { qg() } }
is RG.new.m, 'probe="nosuchlib-xyz"', 'so does a package-qualified constant';

# A class's sub keeps its own trait when a later role declares the same name.
class K2 { sub qq() is probe(1) { }; method m { qq() } }
role R2 { sub qq() is probe(2) { }; method m { qq() } }
is (K2.m, R2.new.m).join(' '), 'probe=1 probe=2', 'a class and a role keep their own sub';

# A wrapper that calls the wrapped method sees the role's attributes.
multi sub trait_mod:<is>(Method $r, :$tag!) { $r.wrap(-> |c { "<" ~ callsame() ~ ">" }) }
role RT { has $.x = 5; method mt() is tag { "x=$!x" } }
is RT.new.mt, '<x=5>', "a punned role's wrapped method defers to its body";
