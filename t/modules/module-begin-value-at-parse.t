use Test;

# A module's value-position `BEGIN` (`my $x = BEGIN EXPR`) runs at the
# module's parse, in source order, as on rakudo (ADR-21056 M1): the cached tree
# replays its value. One whose effect the precompilation entry cannot record (a
# method call) keeps the phaser as written beside its replay (amendment A2),
# so a load from the cached tree runs it again; a later `BEGIN` is no longer
# held in the prologue behind it.

plan 6;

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
is $out, "3 00 01 02 7\n", 'the parse that compiles the module gives each value';
is $err, 'MBRUValue begin-safe,MBRUValue begin-unsafe,MBRUValue begin-sub,MBRUValue begin-after',
    'every BEGIN ran once, at the parse, in source order';
($out, $err) = run-program($code);
is $out, "3 00 01 02 7\n", 'a load from the cached tree gives them too';
is $err, 'MBRUValue begin-unsafe', 'it runs only the BEGIN whose effect is not recorded';
($out, $err) = run-program($code);
is "$out|$err", "3 00 01 02 7\n|MBRUValue begin-unsafe", 'and so does a bytecode hit';

my $program = run $*EXECUTABLE, '-e', 'my @h = BEGIN (^2)>>.fmt("%02x"); say @h', :out;
is $program.out.slurp(:close), "[00 01]\n", 'the program form is unchanged';
