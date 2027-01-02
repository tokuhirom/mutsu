use Test;

# A `sub f` of a package, a class or a role is nearer to the code of its body
# than a `my &f` of the file. `&OUR::f` is a symbol of the package only.

plan 30;

my &f = { 39 };

module M {
    sub f { 40 }
    our sub plain  { f() }
    our sub word   { f }
    our sub sigil  { &f() }
    our sub value  { &f.() }
    our sub evalled { EVAL 'f()' }
    our sub evalled-sigil { EVAL '&f()' }
    our sub named  { ::('&f')() }
    our sub mapped { (1, 2).map({ f() }).List }
    our sub own    { my &f = { 41 }; f() }
    our sub own-evalled { my &f = { 41 }; EVAL '&f()' }
    our sub param(&f) { f() }
}
is M::plain, 40, "a call in the module's sub";
is M::word, 40, 'a call without parentheses';
is M::sigil, 40, 'a call through the sigil';
is M::value, 40, 'a call of the value';
is M::evalled, 40, 'a call in an EVAL';
is M::evalled-sigil, 40, 'a call through the sigil in an EVAL';
is M::named, 40, 'a symbolic name';
is-deeply M::mapped, (40, 40), 'a call in a block of the sub';
is M::own, 41, 'a variable of the sub is nearer';
is M::own-evalled, 41, 'and nearer in an EVAL';
is M::param({ 42 }), 42, 'so is a parameter';

class C {
    sub f { 40 }
    has $.default = f();
    has $.sigil = &f();
    my $block = { f() };
    method call { f() }
    method evalled { EVAL '&f()' }
    method block { $block() }
    class Inner { method call { f() } }
    class Own { my &f = { 41 }; method call { f() } }
}
is C.call, 40, "a call in a class's method";
is C.evalled, 40, 'in an EVAL of the method';
is C.new.default, 40, "in an attribute's default";
is C.new.sigil, 40, 'through the sigil in the default';
is C.block, 40, 'in a block of the class body';
is C::Inner.call, 40, 'in a class inside the class';
is C::Own.call, 41, 'a variable of the inner class is nearer';

role R { sub f { 40 }; method call { f() } }
class D does R { }
is D.call, 40, "a call in a role's method";

module Block { { our sub f { 40 } }; our sub call { f() } }
is Block::call, 39, 'an our sub of an inner block does not hide the variable';
module Later { our sub call { (1,).map({ EVAL '&f()' })[0] }; sub f { 40 } }
is Later::call, 40, 'an EVAL in a block that map runs';
module Passed { our sub call { (1..2).map(&f).List }; sub f($x) { $x + 40 } }
is-deeply Passed::call, (41, 42), 'the routine as a value';

grammar G { sub f { 40 }; our $seen; token TOP { a { $seen = (f(), f, &f()) } } }
G.parse('a');
is-deeply $G::seen, (40, 40, 40), "calls in a grammar's token";

class Multi { multi sub f(Int $x) { $x }; method call { f(7) } }
is Multi.call, 7, 'a multi of the class';

is f(), 39, "the file's variable is as it was";

module O {
    my &v = { 1 };
    sub s { 1 }
    our sub o { 1 }
    our sub defined-ones {
        (&OUR::v.defined, &OUR::s.defined, &OUR::o.defined)
    }
}
is-deeply O::defined-ones, (False, False, True), 'OUR:: has only what is declared our';
sub lexical { 1 }
our sub global { 1 }
nok &OUR::lexical.defined, 'a sub of the file is no symbol of GLOBAL';
nok &GLOBAL::lexical.defined, 'nor through GLOBAL::';
ok &OUR::global.defined, 'an our sub is';
ok &GLOBAL::global.defined, 'and through GLOBAL::';
