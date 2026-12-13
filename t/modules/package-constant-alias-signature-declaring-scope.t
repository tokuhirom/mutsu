use Test;

# A `my constant` alias of a type declared in the same package block names
# that type in the block's routine signatures, whatever the asking scope
# binds under the alias's name (#21638). The routines' signatures are
# resolved by the package body itself, not by the declaration-only prepass
# that runs before the package's constants are bound. Checked against
# rakudo 2026.11.
plan 9;

module M {
    class Inner::Thing { has $.v }
    my constant Thing = Inner::Thing;
    our proto f($) {*}
    our multi f(Thing:D $x) { 'thing' }
    our multi f($x) { 'other' }
    our sub g(Thing $x) { 'g ok' }
    our sub call-g($v) { g($v) }
}
my constant Thing = Str;

is &M::f.candidates[0].signature.params[0].type.^name, 'M::Inner::Thing',
    'a multi candidate reflects the aliased type';
is &M::f.candidates[1].signature.params[0].type.^name, 'Any',
    'the candidates keep their declaration order';
is &M::g.signature.params[0].type.^name, 'M::Inner::Thing',
    'a sub reflects the aliased type';
is M::f(M::Inner::Thing.new), 'thing', 'multi dispatch uses the aliased type';
is M::f('x'), 'other', 'and falls back to the other candidate';
is &M::g(M::Inner::Thing.new), 'g ok', 'a call through the code object binds';
is M::call-g(M::Inner::Thing.new), 'g ok', 'a call from inside the package binds';

module N {
    class Plain { }
    my constant P = Plain;
    our sub h(P $x --> P) { $x }
}
is &N::h.signature.params[0].type.^name, 'N::Plain', 'a plain nested type too';
is &N::h.returns.^name, 'N::Plain', 'and a return type naming the alias';
