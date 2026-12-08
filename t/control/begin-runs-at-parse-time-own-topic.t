use v6;
use Test;

# ADR-20414: a top-level `BEGIN` of the program has its own `$_`, a fresh
# container in its static state. It runs at parse time even when it reads or
# writes `$_`, and what it writes never reaches the unit's run-time `$_`.
# Every expectation is what rakudo prints.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'BEGIN say $_.raku; 1 +;', "Any\n", 'a BEGIN reading $_',
    'BEGIN { $_ = 5; say $_ }; 1 +;', "5\n", 'a BEGIN writing $_',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

{
    my %r = run-code 'BEGIN $_ = 5; say $_';
    is %r<out>, "(Any)\n", 'a BEGIN\'s $_ is not the unit\'s run-time $_';
}

{
    my %r = run-code '$_ = 3; BEGIN say $_.raku; say $_';
    is %r<out>, "Any\n3\n", 'the unit\'s run-time $_ is not the BEGIN\'s';
}

my $name;
BEGIN { $name = $_.^name; CATCH { default { } } }
is $name, 'Any', 'a BEGIN reading $_ with a CATCH';

my @seen;
BEGIN { for 1, 2 { @seen.push: $_ } }
is @seen, [1, 2], 'a loop in a BEGIN binds its own topic';
