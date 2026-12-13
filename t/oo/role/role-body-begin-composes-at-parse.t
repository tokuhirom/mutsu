use Test;

# A BEGIN in a role body runs once, at parse time; what it leaves in the
# role body is its replay, which the unit runs once ahead of its mainline,
# not per class that composes the role. So such a role, and a class that does
# it, compose when the parser closes them, and a later BEGIN is not held in
# the prologue (#20911 slice 5). Every expectation is what rakudo prints.

plan 5;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
is run-code('my @l; role R { BEGIN @l.push(1); method r { 1 } }; class C does R { }; BEGIN say "early {@l}"; 1 +;'),
    "early 1\n", 'a BEGIN after a class doing a role with a BEGIN in its body runs at parse time';

my @log;
my $n = 0;
role R { BEGIN { @log.push('R-body'); $n++ }; method r { 'r' } }
class C does R { }
class D does R { }
my $seen;
BEGIN $seen = @log.join(',');
role P[$v] { BEGIN @log.push('P-body'); method p { $v } }
class E does P[3] { }
my $o = 5 but R;
@log.push('main');

is $seen, 'R-body', 'the role body BEGIN ran once, before the later BEGIN';
is-deeply @log, ['R-body', 'P-body', 'main'], 'once each, however many classes compose the role';
is $n, 0, 'a scalar the BEGIN wrote is reset by its declaration at run time';
is (C.r, D.new.r, E.p, $o.r).join, 'rr3r', 'the composed methods work, a mixin too';
