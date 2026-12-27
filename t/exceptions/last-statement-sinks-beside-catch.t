use v6;
use Test;

# The value of the last statement is sunk where nobody takes it, also in a
# block with a CATCH and in a `start` that is a statement of its own.

plan 6;

class Seen { has $.log; method sink { $!log.push: 'sunk' } }

sub out-of(Str $program) {
    my $p = run $*EXECUTABLE, '-e', $program, :out, :err;
    my $err = $p.err.slurp(:close);
    ($p.out.slurp(:close), $err)
}

is out-of('CATCH { default { print "c" } }; +"x"')[0], 'c',
    'the last statement of a program with a CATCH';
is out-of('{ CATCH { default { print "c" } }; +"x" }; print 1')[0], 'c1',
    'the last statement of a bare block with a CATCH';
is out-of('CATCH { default { print "c" } }; sub f { fail 3 }; f()')[0], 'c',
    'a Failure there reaches the CATCH';
{
    my @log;
    my $done = Promise.new;
    start { LEAVE $done.keep; Seen.new(:@log) };
    await $done;
    for ^100 { last if @log; sleep 0.05 }
    is @log.join(','), 'sunk', 'a start statement sinks the value of its block';
}
{
    my @log;
    my $p = start { Seen.new(:@log) };
    my $seen = await $p;
    is @log.join(','), '', 'a start whose Promise is kept does not';
}
like out-of('sub f { fail "zap" }; start { f() }; sleep 5')[1], /zap/,
    'a Failure that a start statement answers is reported';
