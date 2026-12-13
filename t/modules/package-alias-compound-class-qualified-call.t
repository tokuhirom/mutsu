use Test;

# A package's `my constant` alias of a class the package declares under a
# compound short name (`class In::K {}; my constant T = In::K`) names that
# class in the package's signatures, so a direct qualified call binds the
# argument against it even where the caller binds its own `T` (#21726).
# Checked against rakudo 2026.11.
plan 6;

package P {
    class In::K { }
    class Flat { }
    my constant T = In::K;
    my constant F = Flat;
    our sub h2(T $x) { 'ok' }
    our sub h3(T:D $x) { 'ok' }
    our sub flat(F $x) { 'ok' }
    our proto m($) {*}
    our multi m(T $x) { 'k' }
    our multi m($x) { 'other' }
}
my constant T = Str;
my constant F = Str;

is P::h2(P::In::K.new), 'ok', 'a direct call binds the aliased compound class';
is P::h3(P::In::K.new), 'ok', 'with a definiteness smiley too';
is &P::h2(P::In::K.new), 'ok', 'a call through the code object as well';
is P::flat(P::Flat.new), 'ok', 'a flat class alias already did';
is P::m(P::In::K.new), 'k', 'multi dispatch picks the aliased class';
throws-like { P::h2('x') }, X::TypeCheck::Binding::Parameter,
    'a Str argument is still refused';
