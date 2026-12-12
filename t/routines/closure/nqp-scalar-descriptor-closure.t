use v6;
use nqp;
use Test;

# A closure created over a variable whose container a parse-time trait run
# hooked with a custom Scalar descriptor (ADR-20492) stores through that same
# container (#21329): the `BEGIN` replay that adopts the pad container is not
# a rebind, so the capture is not given a binding cell that hides it.

plan 8;

my @log;

class Hook {
    has Mu $.d;
    method of { Int }
    method default { $!d.default }
    method dynamic { 0 }
    method name { 'hooked $w' }
    method next { self }
    method assigned(Mu $r is raw) is raw { @log.push: "assigned $r"; $r }
}

multi trait_mod:<is>(Variable $v, :$hooked!) {
    my Mu $var := $v.var;
    nqp::bindattr($var, Scalar, '$!descriptor',
        Hook.new(d => nqp::getattr($var, Scalar, '$!descriptor')));
}

my $w is hooked = 1;
my $before = $w.VAR.WHICH;
my &c = { $w = 3 };
is $w.VAR.WHICH, $before, 'creating a closure keeps the hooked container';
$w = 2;
c();
is-deeply @log, ['assigned 1', 'assigned 2', 'assigned 3'],
    'stores before and from the closure run the descriptor';
is $w, 3, '...and the closure store lands in the variable';

my $error;
my &bad = { $w = 'str' };
try { bad(); CATCH { default { $error = $_ } } }
ok $error ~~ X::TypeCheck::Assignment && $error.symbol eq 'hooked $w',
    "a closure's store is type-checked against the descriptor";
is $w, 3, '...and the failed store leaves the value';

{
    @log = ();
    my $b is hooked = 1;
    my &cb = { $b = 3 };
    $b = 2;
    cb();
    is-deeply @log, ['assigned 1', 'assigned 2', 'assigned 3'],
        'a block-nested declaration hooks its closure stores too';
}

{
    @log = ();
    my $r is hooked = 1;
    my &rd = { $r };
    $r = 2;
    is-deeply @log, ['assigned 1', 'assigned 2'],
        'a closure that only reads the variable leaves the hook in place';
    is rd(), 2, '...and reads the stored value';
}
