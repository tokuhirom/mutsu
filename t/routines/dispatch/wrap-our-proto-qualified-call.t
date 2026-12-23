use Test;

# `.wrap` on the `our proto` of a package (#23187): a call by the qualified
# name, by the short name inside the package, and through `&M::f` all run it.

plan 21;

module M {
    our proto sub kind($a, $?) {*}
    multi sub kind(Int:D $a) { 'int' }
    multi sub kind(Str:D $a, $b = 1) { 'str' ~ $b }
    our sub inner($x) { kind($x) }
}
is &M::kind.candidates.elems, 2, '&M::kind holds the candidates';
is &M::kind.name, 'kind', 'and has the short name';

my $handle = &M::kind.wrap(-> |c { 'w ' ~ callsame() });
is M::kind(1), 'w int', 'qualified call';
is M::kind('a', 5), 'w str5', 'qualified call of another candidate';
is &M::kind(1), 'w int', 'call through the code value';
is M::inner(1), 'w int', 'short-name call inside the package';
my &held = &M::kind;
is held('b'), 'w str1', 'through a variable';
my $second = &M::kind.wrap(-> |c { 'x ' ~ callwith('q') });
is M::kind(1), 'x w str1', 'two wrappers, the outer with its own arguments';
&M::kind.unwrap($second);
is M::kind(1), 'w int', 'the outer one unwrapped';
&M::kind.unwrap($handle);
is M::kind(1) ~ M::inner(1), 'intint', 'both unwrapped';

module N { our proto sub kind($a) {*}; multi sub kind(Int:D $a) { 'N' } }
&M::kind.wrap(-> $c { 'only ' ~ callwith($c) });
is M::kind(1), 'only int', 'a wrapper with a plain parameter';
is N::kind(1), 'N', 'a family of the same name in another package is not wrapped';
proto sub kind($a) {*}
multi sub kind(Int:D $a) { 'main' }
is kind(1), 'main', 'nor is one of the program';

module P { our proto sub b($a) { 'body ' ~ {*} }; multi sub b(Int:D $a) { 'int' } }
&P::b.wrap(-> |c { 'w ' ~ callsame() });
is P::b(1), 'w body int', 'a proto with a body of its own';

module Q {
    our proto sub g($a) {*}
    multi sub g(Int:D $a) { 'g' }
    &g.wrap(-> |c { 'wg ' ~ callsame() });
}
is Q::g(1), 'wg g', 'wrapped inside the package, called from outside';

class K { our proto sub z($a) {*}; multi sub z(Int:D $a) { 'z' } }
&K::z.wrap(-> |c { 'wz ' ~ callsame() });
is K::z(1), 'wz z', 'in a class';
module A::B { our proto sub z($a) {*}; multi sub z(Int:D $a) { 'ab' } }
&A::B::z.wrap(-> |c { 'w ' ~ callsame() });
is A::B::z(1), 'w ab', 'in a nested package';

# A package's own proto starts a family of its own.
module Own {
    our proto sub fam($a) {*}
    multi sub fam(Int:D $a) { 'own' }
    our sub count() { &fam.candidates.elems }
    our sub call($a) { fam($a) }
}
proto sub fam($a) {*}
multi sub fam(Int:D $a) { 'outer' }
multi sub fam(Str:D $a) { 'outer str' }
is Own::count(), 1, 'the outer family adds no candidate to it';
&Own::fam.wrap(-> |c { 'w ' ~ callsame() });
is Own::call(1), 'w own', 'and its wrapper runs';
is fam(1), 'outer', 'the outer family is not wrapped';

# `callwith` in an outer wrapper: the inner one's `callsame` passes those
# arguments on.
sub plain($a) { "f$a" }
&plain.wrap(-> |c { 'in' ~ callsame() });
&plain.wrap(-> |c { 'out ' ~ callwith('q') });
is plain(1), 'out infq', 'callwith, then callsame';
