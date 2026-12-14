use Test;

plan 7;

# A parametric role whose body declares a class, composed twice.
role Holder[::T] {
    my class Box { method kind { T.^name } }
    method box { Box }
}
class HI does Holder[Int] {}
class HS does Holder[Str] {}
ok HI.new.box.^name.contains('Box'), 'first composition reaches its nested class';
ok HS.new.box.^name.contains('Box'), 'second composition reaches its nested class';

# A routine-valued role argument mixed in at runtime, once per routine (the
# shape of NativeCall's `$r does Native[$r, $lib]`).
role Tagged[Routine $r, $lib] {
    method lib { $lib }
    method target { $r.name }
}
sub a { 1 }
sub b { 2 }
&a does Tagged[&a, 'liba'];
&b does Tagged[&b, 'libb'];
is &a.lib, 'liba', 'first runtime mixin keeps its argument';
is &b.lib, 'libb', 'second runtime mixin keeps its own';
is (&a.target, &b.target, a() + b()).join(','), 'a,b,3', 'each mixin binds its own routine';

# A class body's own sub and a sub it imports stay callable from its methods.
module HelperMod { sub helper is export { 'helped' } }
class WithSubs {
    import HelperMod;
    sub own { 'own' }
    method run-own { own() }
    method run-imported { helper() }
}
is WithSubs.run-own, 'own', 'class-body sub is reachable from a method';
is WithSubs.run-imported, 'helped', 'class-body import is reachable from a method';
