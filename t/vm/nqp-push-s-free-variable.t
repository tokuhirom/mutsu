use v6;
use Test;
use nqp;

# A sub nested in the one that declares `my str @out` appends to it with
# `nqp::push_s(@out, VALUE)`: `GetLexFree{@out}; LoadConst|GetLexFree;
# NqpOp{push_s}`, then a sink. The VM runs that in one step when every op
# would take its own fast path (`src/vm/vm_push_s_lexfree.rs`). Each shape
# below must append exactly what the ops do one at a time: a constant, a
# captured scalar, a value that is not a `Str` (coerced by the general op),
# a used result, and a list that is not an `array[str]`.

plan 11;

sub build(@words, :$sep = ',') {
    my str @out;
    my $comma = $sep;
    sub add(\w --> Nil) {
        nqp::push_s(@out, '[');
        nqp::push_s(@out, w);
        nqp::push_s(@out, ']');
        nqp::push_s(@out, $comma);
    }
    add($_) for @words;
    nqp::pop_s(@out) if nqp::elems(@out);
    nqp::join('', @out)
}

is build(<a b c>), '[a],[b],[c]', 'constants and a captured scalar, repeated';
is build(<x y>, :sep<;>), '[x];[y]', 'each call appends to its own array';
is build(()), '', 'no appends';

sub numbers() {
    my str @out;
    my $n = <42>;
    sub add(--> Nil) {
        nqp::push_s(@out, $n);     # an IntStr: not a plain Str
        nqp::push_s(@out, 'z');
    }
    add() for ^2;
    nqp::join('|', @out)
}
is numbers(), '42|z|42|z', 'an allomorph captured value';

sub result() {
    my str @out;
    sub add() { my $r = nqp::push_s(@out, 'v'); $r ~ '!' }
    my @r = (add() for ^3);
    @r.join(' ') ~ ' / ' ~ nqp::join(',', @out)
}
is result(), 'v! v! v! / v,v,v', 'the pushed string is the result when it is used';

sub vm-list() {
    my $out := nqp::list_s();
    sub add(--> Nil) { nqp::push_s($out, 'u') }
    add() for ^3;
    nqp::join(',', $out)
}
is vm-list(), 'u,u,u', 'a VM list in a scalar takes the general path';

class Collector {
    method run() {
        my str @out;
        my $sep = '-';
        my &add = sub ($w --> Nil) { nqp::push_s(@out, $w); nqp::push_s(@out, $sep) };
        add($_) for <p q>;
        nqp::join('', @out)
    }
}
is Collector.run, 'p-q-', 'from a closure stored in a variable';

my @threads = (^4).map: -> $t { start { build(("t$t" xx 50).List) } };
is-deeply @threads.map({ .result.chars }).List, (50 * 5 - 1 xx 4).List,
    'concurrent callers each build their own array';

# The JIT's fast tier runs straight-line ops through the `step` and
# `step_run` shims, one op per call; a `GetLexFree` there must not answer the
# run after it, or the generated code appends a second time.
my $program = q:to/END/;
    use nqp;
    sub build(@words) {
        my str @out;
        my $comma = ',';
        sub add(\w --> Nil) {
            nqp::push_s(@out, '[');
            nqp::push_s(@out, w);
            nqp::push_s(@out, ']');
            nqp::push_s(@out, $comma);
        }
        for @words { add($_); nqp::push_s(@out, '|') }
        nqp::join('', @out)
    }
    my $s;
    $s = build(<a b>) for ^50;
    say $s;
    END
my %fast = %*ENV, MUTSU_JIT_FAST_TIER_OPS => '0', MUTSU_JIT_THRESHOLD => '1';
my $run = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%fast));
my $out = $run.out.slurp(:close);
my $err = $run.err.slurp(:close);
is $run.exitcode, 0, 'the appends run under the fast JIT tier';
is $err, '', 'without an error';
is $out, "[a],|[b],|\n", 'and append each string once';
