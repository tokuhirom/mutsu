use Test;

# `@a.push($v)` on an `@` variable that is not a local of the running sub (a
# routine-nested sub's free variable, a unit lexical) takes an in-place append
# lane when the receiver is a plain Array (#18274). Every shape must answer what
# the generic push does.

plan 16;

sub collect(@words) {
    my @out;
    sub add($w) { @out.push($w) }
    add($_) for @words;
    @out.join(',')
}
is collect(<a b c>), 'a,b,c', 'a nested sub pushes onto its routine\'s array';

my @log;
sub note-it($v) { @log.push($v); @log.elems }
is note-it('x'), 1, 'a top-level sub pushes onto a unit array';
is note-it(2), 2, 'and returns the array (its .elems here)';
is @log.raku, '["x", 2]', 'the unit array holds the pushed values';

my @alias := @log;
note-it(3.5);
is @alias.elems, 3, 'an alias of the array sees the push';

my Int @typed;
sub push-typed($v) { @typed.push($v) }
push-typed(5);
is @typed.join, '5', 'a typed array takes a value of its type';
throws-like { push-typed('nope') }, X::TypeCheck, 'and rejects one of another type';

my @dflt is default(42);
sub push-nil() { @dflt.push(Nil) }
push-nil();
is @dflt[0], 42, 'Nil decays to the array\'s default';

my int @native;
sub push-native($v) { @native.push($v) }
push-native(7);
is @native.join, '7', 'a native int array';

my @nested;
sub push-list() { @nested.push((1, 2)) }
push-list();
is @nested.elems, 1, 'a pushed List is one element';

my @slipped;
sub push-slip() { @slipped.push(|(1, 2)) }
push-slip();
is @slipped.elems, 2, 'a pushed Slip flattens';

my $item = 'held';
my @held;
sub push-var() { @held.push($item) }
push-var();
$item = 'changed';
is @held[0], 'held', 'a pushed variable is copied, not aliased';

my @frozen := (1, 2).List;
sub push-list-bound() { @frozen.push(3) }
throws-like { push-list-bound() }, X::Immutable, 'a List bound to an @ variable stays immutable';

class Tok { has $.kind }
sub tokens() {
    my @toks;
    sub emit($k) { @toks.push: Tok.new(kind => $k) }
    emit($_) for <a b>;
    @toks.map(*.kind).join
}
is tokens(), 'ab', 'a nested sub pushes objects onto its routine\'s array';


{
    dies-ok { EVAL '@typed.push("abc")' }, 'a push hoisted above a typed declaration checks its type';
    my Int @typed; #OK
}
sub typed-outer() { my Int @t; sub add($v) { @t.push($v) }; add(1); add(2); @t.join(',') }
is typed-outer(), '1,2', 'a nested sub pushes onto a typed outer array';
