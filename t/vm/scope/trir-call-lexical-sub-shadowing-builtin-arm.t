use Test;
use nqp;

# A routine-nested `sub` named like a name the built-in funnel answers but
# that is not on `BUILTIN_FUNCTION_NAMES` (`emit`, `first`, `take`) shadows
# the core routine for a call made from a routine the typed IR (TRIR) admits,
# as it does on the bytecode path (#21045). The TRIR call reached the core
# `emit` and died with "emit without supply or react".

plan 4;

sub render(\items) {
    my str @out;
    sub put(\s --> Nil) { nqp::push_s(@out, s) }
    sub emit(\s --> Nil) { put(s) }
    sub emit-all(\list --> Nil) {
        my $buf := nqp::getattr(list, List, '$!reified');
        my int $i = -1;
        my int $n = nqp::elems($buf);
        nqp::while(nqp::islt_i(++$i, $n), emit(nqp::decont(nqp::atpos($buf, $i))));
    }
    emit-all(items);
    nqp::join('', @out)
}

# Called twice: a TRIR bug gives a right first answer and a wrong later one.
is render(<a b>.List), 'ab', 'a TRIR call of a nested `emit` reaches the sub';
is render(<c d>.List), 'cd', '... and again';

sub pick-first(Int $n --> Str) {
    sub first(Int $x --> Str) { "mine:$x" }
    sub take(Int $x --> Str) { "took:$x" }
    sub go(Int $x --> Str) { first($x) ~ ',' ~ take($x) }
    go($n)
}

is pick-first(1), 'mine:1,took:1', 'nested `first` and `take` shadow the core routines';
is pick-first(2), 'mine:2,took:2', '... and again';
