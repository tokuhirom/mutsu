use Test;

# A `BEGIN` that adds a dispatchee to a `proto` of the program's top level
# runs at parse time: the dispatchee goes on the declaration's static
# prototype, and the unit's registration of the `proto` starts from it, as
# rakudo's compile-time proto object carries it (#20895).

plan 9;

proto p(|) {*}
multi p(Int $x) { 'i' }
sub f { BEGIN &p.add_dispatchee(sub (Str $) { 's' }); 1 }
is p('a'), 's', "a nested BEGIN's dispatchee is a candidate of the unit's proto";
is p(1), 'i', 'the declared candidate still dispatches';

proto pq(|) {*}
multi pq(Int $x) { 'i' }
BEGIN &pq.add_dispatchee(sub (Str $) { 's' });
sub g { BEGIN &pq.add_dispatchee(sub (Rat $) { 'r' }); pq(1) ~ pq('a') ~ pq(1.5) }
is g(), 'isr', 'top-level and nested dispatchees, called from a routine';
is pq(2) ~ pq('b') ~ pq(2.5), 'isr', 'and from the top level';
is &pq.candidates.elems, 3, 'the proto lists the added candidates';

# A scope that adds candidates of its own derives a dispatcher of its own
# (rakudo), which `&pr` there names: its dispatchee is not put on the unit
# proto's prototype. (That it stays out of the unit's family is #20908.)
proto pr(|) {*}
multi pr(Int $x) { 'i' }
sub h { multi pr(Rat $) { 'r' }; BEGIN &pr.add_dispatchee(sub (Str $) { 's' }); pr('a') ~ pr(1.5) ~ pr(1) }
is h(), 'sri', "a scope's derived dispatcher dispatches to the dispatchee";

# `MUTSU_TRACE=begin` would name a BEGIN kept in the prologue.
my $code = q:to/CODE/;
    proto p(|) {*}; multi p(Int $x) { 'i' }
    sub f { BEGIN &p.add_dispatchee(sub (Str $) { 's' }); 1 }
    my $s;
    BEGIN $s = 'parse';
    say $s, ' ', p('a'), p(1);
    CODE
my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close), "parse si\n", 'the program runs';
nok $proc.err.slurp(:close).contains('kept in the prologue'),
    "a BEGIN adding a dispatchee to the unit's proto keeps nothing in the prologue";

# The compile-time refutation of a call no declared candidate takes counts
# the added dispatchee.
my $refuted = run $*EXECUTABLE, '-e',
    q[proto p(|) {*}; multi p(Int $) { 'i' }; BEGIN &p.add_dispatchee(sub (Str $) { 's' }); say p('a')],
    :out, :err;
is $refuted.out.slurp(:close), "s\n", 'a call only the dispatchee takes is not refuted';
