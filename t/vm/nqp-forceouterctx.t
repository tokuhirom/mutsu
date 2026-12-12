use v6;
use Test;
use nqp;

# `nqp::forceouterctx($do, $ctx)` re-points a routine's outer at the frame
# `$ctx` captured, in place: every holder of the routine then reads that
# frame's lexicals (ADR-11504 §2.1). Answers checked against rakudo. A context
# that is not a frame of the code's static outer raises here, where rakudo
# fails bytecode validation on the next call (docs/rakudo-divergences.md D8).

plan 9;

sub mk($v) { my $x = $v; my &f = sub () { $x }; my $c := nqp::ctx(); [&f, $c] }

{
    my $a := mk(1);
    my $b := mk(2);
    my $f1 := nqp::decont($a[0]);
    my $alias := $f1;
    nqp::forceouterctx(nqp::getattr($f1, Code, '$!do'), nqp::decont($b[1]));
    is $f1(), 2, 'the routine now reads the other frame\'s lexical';
    is $alias(), 2, 'so does every other holder of it';
    is nqp::decont($b[0])(), 2, 'the other frame\'s own closure is unchanged';
    is $f1.clone()(), 2, 'a clone keeps the new outer';
}

{
    sub mk2($v) { my $x = $v; my &f = sub () { $x }; my $c := nqp::ctx(); $x = $v * 10; [&f, $c] }
    my $p := mk2(3);
    my $q := mk2(4);
    nqp::forceouterctx(nqp::getattr(nqp::decont($p[0]), Code, '$!do'), nqp::decont($q[1]));
    is nqp::decont($p[0])(), 40, 'a lexical assigned after nqp::ctx reads its current value';
}

{
    my $a := mk(1);
    my $b := mk(2);
    my $f := nqp::decont($a[0]);
    my $msg = '';
    try {
        nqp::forceouterctx($f, nqp::decont($b[1]));
        CATCH { default { $msg = .message } }
    }
    is $msg, 'forceouterctx needs a code ref', 'the Code object itself is not a code ref';
    is $f(), 1, 'and is left as it was';
}

{
    my $a := mk(1);
    sub other() { my $x = 5; nqp::ctx() }
    my $msg = '';
    try {
        nqp::forceouterctx(nqp::getattr(nqp::decont($a[0]), Code, '$!do'), other());
        CATCH { default { $msg = .message } }
    }
    like $msg, /'not a frame of the code\'s static outer'/,
        'a context from an unrelated frame is refused';
}

{
    my $msg = '';
    try {
        nqp::forceouterctx(42, 1);
        CATCH { default { $msg = .message } }
    }
    is $msg, 'forceouterctx needs a code ref', 'a non-code operand is refused';
}
