use v6;
use Test;

# ADR-20166 (#20166): a top-level `BEGIN` whose `CATCH` reads its topic (the
# exception it handles, `.message`) runs at parse time. The handler's `$_` is
# its own, as a closure's is, not a read of the unit's `$_`. A BEGIN that reads
# the unit's `$_` itself still waits for the prologue. Every expectation is
# what rakudo prints.

plan 3;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
is run-code('BEGIN { die "caught"; CATCH { default { say .message } } }; 1 +;'), "caught\n",
    'a CATCH reading its exception runs at parse time';

my @seen;
BEGIN {
    sub boom { die "from a call" }
    boom();
    CATCH { default { @seen.push: .message } }
}
is @seen, ['from a call'], 'the unit sees what its handler recorded';

my $topic;
BEGIN { $topic = $_.^name; CATCH { default { } } }
is $topic, 'Any', 'a BEGIN reading the unit topic itself still sees it';
