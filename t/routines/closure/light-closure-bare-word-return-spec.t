use Test;

plan 16;

# A pointy block that reads a bare word (`Less`) or carries a core-type
# return spec (`--> Bool:D`) runs on the light closure call; each call must
# still answer as the closure's own scope does, and check its return value.
my &lt = -> Mu $x, Mu $y --> Bool:D { ($x cmp $y) === Less };
is (^5).map({ lt($_, 2) }).join(','), 'True,True,False,False,False', 'bare enum key and Bool:D';

my &ord = -> $x, $y { $x < $y ?? Less !! More };
sub shadowed() {
    my constant Less = 42;
    (ord(1, 2), ord(2, 1), Less).join(',')
}
is shadowed(), 'Less,More,42', "a caller's own constant does not reach the closure";
is ord(1, 2), 'Less', 'and the closure still answers after it';

my class Box { method v { 'outer' } }
my &mk = -> $x { Box };
sub inner-box() {
    my class Box { method v { 'inner' } }
    (mk(1).v, Box.v).join(',')
}
is inner-box(), 'outer,inner', "a caller's lexical class does not reach the closure";
is mk(2).v, 'outer', 'repeated call keeps the closure scope';

my &b = -> $x --> Bool:D { $x };
ok b(True), 'Bool:D passes a Bool';
throws-like { b(Bool) }, X::TypeCheck::Return, 'Bool:D refuses a type object';
throws-like { b(1) }, X::TypeCheck::Return, 'Bool:D refuses an Int';
my &i = -> $x --> Int { $x };
is i(Int).raku, 'Int', 'Int accepts its type object';
throws-like { i('a') }, X::TypeCheck::Return, 'Int refuses a Str';

my &same = -> $x, $y { $x === $y };
is (same(1, 1), same(1, 2), same('a', 'a')).join(','), 'True,False,True', '=== in a light body';
my &diff = -> $x, $y { $x !=== $y };
is (diff(1, 1), diff(1, 2)).join(','), 'False,True', '!=== in a light body';

# A closure calling a captured `my &name` reads it by upvalue; the binding is
# the one its declaration made.
sub make-test(&cmp) {
    my &source = &cmp;
    -> Mu $x, Mu $y --> Bool:D { &source($x, $y) === Less }
}
my &t = make-test(-> $a, $b { $a cmp $b });
is (t(1, 2), t(2, 1), t(1, 2)).join(','), 'True,False,True', 'captured &source called by a light closure';
my &r = make-test(-> $a, $b { $b cmp $a });
is (r(1, 2), t(1, 2)).join(','), 'False,True', 'each closure keeps its own binding';

sub rebound() {
    my &f = -> $x { 'first' };
    my &g = -> $x { f($x) };
    &f = -> $x { 'second' };
    g(1)
}
is rebound(), 'second', 'an assigned &name is read live, not frozen';

multi sub fam(Int $x) { 'int' }
multi sub fam(Str $x) { 'str' }
my &h = -> $x { fam($x) };
is (h(1), h('a')).join(','), 'int,str', 'a multi family called from a closure';
