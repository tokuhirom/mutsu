use nqp;

# Fixture for t/vm/scope/adr20992-trir-frame-lexical-call.t: a frame-lexical
# routine (ADR-0113, a `my sub` its declaring routine only calls by bare
# name) runs its TRIR chunk when it is called, from bytecode and from another
# TRIR body. Every routine is called at least twice.

# Called from bytecode: each `render` activation has its own `@out`.
sub render(\items, str $sep) {
    my str @out;
    sub keep(\s --> Nil) {
        nqp::push_s(@out, s);
        nqp::push_s(@out, $sep);
    }
    # Siblings called from another frame-lexical routine's TRIR body: the
    # name denotes the sibling, which no registry holds. `out-one` runs its
    # own chunk; `mark` has none (its `for` declines TRIR) and runs untyped.
    sub out-one(Str $s --> Nil) { keep($s) }
    sub mark(\s --> Nil) { for s.comb { keep($_) } }
    sub out-all(\list --> Nil) {
        my $buf := nqp::getattr(list, List, '$!reified');
        my int $i = -1;
        my int $n = nqp::elems($buf);
        nqp::while(nqp::islt_i(++$i, $n), out-one(nqp::decont(nqp::atpos($buf, $i))));
        mark('<>');
    }
    out-all(items);
    keep('!');
    nqp::join('', @out)
}

# A program-scope routine and a nested one of the same name, package, file
# and body: each reads its own `$s`, whichever ran first.
my $s = 'main-s';
sub sv(--> Str) { $s }
sub mk(Str $v) {
    my $s = $v;
    my $r = sv();
    sub sv(--> Str) { $s }
    $r ~ '/' ~ sv()
}

# A recursive declaring routine: each activation's helper pushes onto that
# activation's own array.
sub nest(Int $n) {
    my str @acc;
    sub add(\s --> Nil) { nqp::push_s(@acc, s) }
    add("in$n");
    my $inner = $n > 0 ?? nest($n - 1) !! '-';
    add("out$n");
    nqp::join(',', @acc) ~ '[' ~ $inner ~ ']'
}

# A closure that outlives its declaring call reaches that call's array.
sub maker(str $tag) {
    my str @log;
    sub log-it(\s --> Nil) { nqp::push_s(@log, s) }
    -> \s { log-it(s); log-it($tag); nqp::join('', @log) }
}

for ^2 {
    say 'render => ', render(('a', 'b').List, ','), ' | ', render(('x', 'y', 'z').List, ';');
    say 'sv => ', sv(), ' ', mk('one'), ' ', mk('two'), ' ', sv();
    say 'nest => ', nest(2);
    my &m1 = maker('1');
    my &m2 = maker('2');
    say 'maker => ', m1('a'), ' ', m2('b'), ' ', m1('c');
}
