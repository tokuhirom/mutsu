use Test;

# A module's value-position `BEGIN` whose effect the precompilation entry
# cannot record (a method call) runs at the module's parse too, keeping the
# phaser as written beside its replay (ADR-21056 A2): a load from the cached
# tree runs it again, and a later `BEGIN` is no longer held in the prologue
# behind it. Rakudo runs each `BEGIN` once, at the module's compile; mutsu's
# cached loads re-run only the unrecordable one.

plan 6;

my $cache = $*TMPDIR.add("mutsu-module-begin-value-unsafe-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program(Str $code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/ModuleBeginReplayUnsafe', '-e', $code,
        :out, :err, :%env;
    ($proc.out.slurp(:close), $proc.err.slurp(:close).lines.grep(/begin/).join(','))
}

my $code = 'use MBRUValueUnsafe; say mbru-value-unsafe';
my ($out, $err) = run-program($code);
is $out, "3 00 01 02\n", 'the parse that compiles the module gives each value';
is $err, 'MBRUValueUnsafe begin-safe,MBRUValueUnsafe begin-unsafe,MBRUValueUnsafe begin-after',
    'every BEGIN ran once, at the parse, in source order';
($out, $err) = run-program($code);
is $out, "3 00 01 02\n", 'a load from the cached tree gives them too';
is $err, 'MBRUValueUnsafe begin-unsafe', 'it runs only the BEGIN whose effect is not recorded';
($out, $err) = run-program($code);
is "$out|$err", "3 00 01 02\n|MBRUValueUnsafe begin-unsafe", 'and so does a bytecode hit';

my $program = run $*EXECUTABLE, '-e', 'my @h = BEGIN (^2)>>.fmt("%02x"); say @h', :out;
is $program.out.slurp(:close), "[00 01]\n", 'the program form is unchanged';
