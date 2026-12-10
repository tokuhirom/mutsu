use Test;

# A scope that declares its own `multi` candidates under an outer `proto` sees
# a dispatcher derived from the outer one, and `&name` there is the derived
# one. A parse-time `BEGIN` that adds a dispatchee through it changes only the
# derived dispatcher: the outer family does not get it. Each entry of the
# scope starts from what the BEGIN added (#20908, ADR-20879 R1). Every
# expectation is what rakudo prints.

plan 10;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
my %r = run-code 'proto p(|) {*}; multi p(Int) { 1 }; sub f { multi p(Rat) { 2 }; BEGIN { &p.add_dispatchee(sub (Str $) { 3 }); say "early" } }; 1 +;';
is %r<out>, "early\n", 'the BEGIN runs at parse time';

proto p(|) {*}
multi p(Int $x) { 'i' }

sub f {
    multi p(Rat $) { 'r' }
    BEGIN &p.add_dispatchee(sub (Str $) { 's' });
    p('a') ~ p(1.5) ~ p(1)
}
is f(), 'sri', 'the derived dispatcher has the added dispatchee';
is f(), 'sri', 'every entry of the scope starts from it';
is &p.cando(\("a")).elems, 0, 'the outer family does not get it';

{
    multi p(Rat $) { 'r' }
    BEGIN &p.add_dispatchee(sub (Str $) { 's' });
    is p('a') ~ p(1), 'si', 'in a bare block';
}
is &p.cando(\("a")).elems, 0, 'the outer family still does not get it';

sub g {
    multi p(Rat $) { 'r' }
    { BEGIN &p.add_dispatchee(sub (Num $) { 'n' }) }
    BEGIN &p.add_dispatchee(sub (Str $) { 's' });
    p('a') ~ p(1e0) ~ p(1.5)
}
is g(), 'snr', 'two BEGINs, one in a block inside the scope, add to it';

sub h {
    multi p(Rat $) { 'r' }
    sub inner {
        multi p(Num $) { 'n' }
        BEGIN &p.add_dispatchee(sub (Str $) { 's' });
        p('a') ~ p(1e0) ~ p(1.5) ~ p(1)
    }
    inner() ~ '|' ~ &p.cando(\("a")).elems
}
is h(), 'snri|0', 'the deepest scope adding candidates is the one changed';
is &p.cando(\(1e0)).elems, 0, 'no scope candidate leaks to the outer family';
is p(7), 'i', 'the outer family dispatches as before';
