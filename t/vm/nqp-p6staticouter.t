use v6;
use Test;
use nqp;

# `nqp::p6staticouter($do)` answers a code object for the code `$do` was
# declared in: the enclosing routine, or `<unit>` at the top, and the answer's
# own static outer continues the chain until `nqp::null` (ADR-11505 §2.6,
# ADR-21159). Names checked against rakudo; the chain above the program's
# `<unit>` is shorter than rakudo's (docs/rakudo-divergences.md D7).

plan 12;

sub chain($code) {
    my $s := nqp::getattr($code, Code, '$!do');
    my @names;
    while !nqp::isnull($s) && @names < 10 {
        @names.push: nqp::getcodename($s);
        $s := nqp::p6staticouter($s);
    }
    @names
}

sub top() { 1 }
is chain(&top).join(','), 'top,<unit>', 'a top-level routine sits in <unit>';

sub outer() { sub inner() { 1 }; &inner }
is chain(outer()).join(','), 'inner,outer,<unit>',
    'a nested routine names its enclosing routine, then <unit>';

sub a() { sub b() { sub c() { 1 }; &c }; b() }
is chain(a()).join(','), 'c,b,a,<unit>', 'the chain follows every level';

{
    my $so := nqp::p6staticouter(nqp::getattr(outer(), Code, '$!do'));
    ok nqp::iscoderef($so), 'the answer is a code ref';
    is nqp::getcodename($so), 'outer', 'named as the enclosing routine';
    my $unit := nqp::p6staticouter($so);
    is nqp::getcodename($unit), '<unit>', 'its static outer is <unit>';
    ok nqp::isnull(nqp::p6staticouter($unit)), 'above <unit> the chain ends in null';
}

{
    my $do := nqp::getattr(outer(), Code, '$!do');
    my $x := nqp::p6staticouter($do);
    my $y := nqp::p6staticouter($do);
    isnt $x.WHICH, $y.WHICH, 'each call answers a fresh object';
    nok $x.WHICH eq nqp::getattr(&outer, Code, '$!do').WHICH,
        'the static code, not the running routine';
}

{
    sub host() { my &blk = -> $v { $v }; &blk }
    is chain(host()).join(','), ',host,<unit>',
        'a pointy block declared in a routine has that routine as static outer';
}

{
    my $name = '';
    try {
        nqp::p6staticouter(42);
        CATCH { default { $name = .message } }
    }
    is $name, 'p6staticouter requires a CodeRef', 'a non-code operand is refused';
}

{
    my $answer := nqp::p6staticouter(nqp::getattr(&top, Code, '$!do'));
    lives-ok { $answer() }, 'calling the answer runs nothing and does not die';
}
