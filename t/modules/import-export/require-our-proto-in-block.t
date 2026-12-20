use Test;
use MONKEY-SEE-NO-EVAL;
use lib $*PROGRAM.parent(3).add('lib-require-our-proto');

# #22935: a block that `require`s a module put the routine registry back on
# exit, and with it dropped the module's `our proto sub`s while the module
# stayed loaded. The next `require` then installed nothing: `::('M::&f')`
# was Nil, and a proto value taken earlier died with "Code object has no
# compiled body" (BDD::Behave's lazily required DSL).

plan 3;

my @seen;
for ^2 {
    @seen.push: EVAL q[require ::('RequireOurProto'); ::('RequireOurProto::&greet')('a')];
}
is-deeply @seen, ['hello a', 'hello a'], 'a second EVAL that requires the module finds its proto';

my $f;
sub call(|c) {
    $f //= do { require ::('RequireOurProto'); ::('RequireOurProto::&greet') };
    $f(|c);
}
is EVAL(q[call('b')]), 'hello b', 'a proto value taken inside a block runs';
is EVAL(q[call(7)]), 'number 7', 'and still dispatches its candidates from a later EVAL';

