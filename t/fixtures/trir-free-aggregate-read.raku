use nqp;

# Fixture for t/vm/codegen/adr20992-trir-free-aggregate-read.t: a TRIR
# routine reads a free `@`/`%` variable of an enclosing scope (ADR-20992
# B.3, JSON::Fast's `@out`). Every routine is called twice.

# Nested subs that push onto the enclosing activation's `str` array, the
# shape of JSON::Fast's `to-json` helpers. Each call of `render` has its own
# `@out`, so a helper must reach the CURRENT activation's array.
sub render(\items, str $sep) {
    my str @out;
    my %seen;
    sub emit(\s --> Nil) {
        nqp::push_s(@out, s);
        nqp::push_s(@out, $sep);
    }
    sub count-seen(\k) { nqp::existskey(%seen, k) }
    sub emit-all(\list --> Nil) {
        my $buf := nqp::getattr(list, List, '$!reified');
        my int $i = -1;
        my int $n = nqp::elems($buf);
        nqp::while(nqp::islt_i(++$i, $n), emit(nqp::decont(nqp::atpos($buf, $i))));
    }
    %seen<a> = 1;
    emit-all(items);
    nqp::join('', @out) ~ ' ' ~ count-seen('a') ~ count-seen('b') ~ ' ' ~ nqp::elems(@out)
}

# A program-scope aggregate read from a routine, also when the caller has a
# same-named aggregate of its own: the routine's `@log` and `%config` are
# the ones it closes over.
my str @log;
my %config = depth => 3;
sub log-line(\s --> Nil) { nqp::push_s(@log, s) }
sub depth(\k) { nqp::atkey(%config, k) }
sub shadowing() {
    my str @log;
    my %config = depth => 99;
    log-line('x');
    log-line('y');
    nqp::elems(@log) ~ ' ' ~ depth('depth')
}

for ^2 {
    my $first := ('a', 'b').List;
    my $second := ('x', 'y', 'z').List;
    say 'render => ', render($first, ','), ' | ', render($second, ';');
    log-line('one');
    log-line('two');
    say 'shadowing => ', shadowing();
    say 'log => ', nqp::join(',', @log), ' ', depth('depth');
}
