use Test;

# A module's value-position `BEGIN` (`my $x = BEGIN EXPR`) runs at the
# module's parse, in source order, as on rakudo (ADR-21056 M1): the cached tree
# replays its value, so a load from the cache runs none of them, and a later
# `BEGIN` is no longer held in the module's prologue behind them.
# (One whose effect the entry cannot record still waits for the prologue.)

plan 4;

my $cache = $*TMPDIR.add("mutsu-module-begin-value-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program(Str $code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/ModuleBeginReplayUnsafe', '-e', $code,
        :out, :err, :%env;
    ($proc.out.slurp(:close), $proc.err.slurp(:close).lines.grep(/begin/).join(','))
}

my $code = 'use MBRUValue; say mbru-value';
my ($out, $err) = run-program($code);
is $out, "3 00 01 7\n", 'the parse that compiles the module gives each value';
is $err, 'MBRUValue begin-safe,MBRUValue begin-list,MBRUValue begin-sub,MBRUValue begin-after',
    'every BEGIN ran once, at the parse, in source order';
($out, $err) = run-program($code);
is "$out|$err", "3 00 01 7\n|", 'a load from the cache gives them and runs no BEGIN';
($out, $err) = run-program($code);
is "$out|$err", "3 00 01 7\n|", 'and so does the next one';

