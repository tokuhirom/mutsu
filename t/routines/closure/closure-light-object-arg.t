use Test;

# An instance or a type object handed to a block's untyped parameter binds
# through the light closure bind (the block parameter defaults to `Mu`, so
# there is no implicit `Any` check). A routine's untyped parameter still
# checks `Any`: a `Mu` subclass or the `Mu` type object fails it.

plan 12;

class M is Mu { }
class C {
    has $.v = 3;
    method go(&f, $x) { f self, $x }
}

my &d = -> $s, $t { $s.v + $t };
is C.new.go(&d, 4), 7, 'self handed to a pointy block from a method';
is C.new.go(&d, 4) + C.new.go(&d, 5), 15, 'repeated calls stay correct';

my &e = -> $s, $t { $s.^name ~ $t };
is e(Int, 1), 'Int1', 'a type object binds to a block parameter';
is e(M.new, 2), 'M2', 'an instance of a Mu subclass binds to a block parameter';
is e(Mu, 3), 'Mu3', 'Mu binds to a block parameter';
is (^3).map({ e(C, $_) }).join(','), 'C0,C1,C2', 'a type object in a loop';

my &r = -> $s is raw, $t { $s.^name };
is C.new.go(&r, 1), 'C', 'self handed to an is raw block parameter';

my sub s($a, $b) { $a.^name }
is s(C.new, 1), 'C', 'an Any instance binds to a routine parameter';
dies-ok { s(M.new, 1) }, 'a Mu-subclass instance fails a routine parameter';
dies-ok { s(Mu, 1) }, 'Mu fails a routine parameter';

my sub m(Mu $a, $b) { $a.^name }
is m(M.new, 1), 'M', 'a declared Mu parameter takes a Mu-subclass instance';

my &w = -> $s, $t { $s.v = $t; $s.v };
throws-like { w(C.new, 1) }, Exception, 'the bound instance is still the object';
