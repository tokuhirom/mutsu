use v6;
use Test;

# A value-form BEGIN in an `is default(...)` trait that ran at parse time
# and reached a unit variable leaves its value behind the bindings of its
# replay (ADR-20414). The declaration is then a scalar with a literal default,
# no BEGIN-time prologue effect, so a later BEGIN still runs at parse time
# (#20166). Every expectation is what rakudo prints.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error at the end: the later BEGIN's output precedes the error only
# if it ran at parse time.
for (
    'my @l; my $x is default(BEGIN { @l.push(1); 5 }); BEGIN say "later"; 1 +;',
        'at the top level',
    'my @l; if False { my $x is default(BEGIN { @l.push(1); 5 }) }; BEGIN say "later"; 1 +;',
        'in a block',
) -> $code, $where {
    my %r = run-code $code;
    is %r<out>, "later\n", "a BEGIN after a defaulted declaration $where runs at parse time";
}

my @log;
my $x is default(BEGIN { @log.push('default'); 5 });
is $x, 5, 'the variable starts from the default';
$x = 1;
$x = Nil;
is $x, 5, 'Nil restores it';
is @log.join(','), 'default', 'the BEGIN ran once';
my $seen;
BEGIN $seen = $x;
is $seen, 5, 'a later BEGIN sees the default';
