use Test;

# A module's top-level `BEGIN my %h = EXPR` whose effect the precompilation
# entry cannot record (a method call) runs at the module's parse, in source
# order, and keeps its declaration as written beside the one holding what the
# run left (ADR-21056 amendment A2). A load from the cached tree runs it again
# in the module's prologue; a later replay-safe BEGIN is no longer held in the
# prologue behind it, so it runs only at the compile.

plan 9;

my $cache = $*TMPDIR.add("mutsu-module-begin-unrecorded-declaring-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program(Str $code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/ModuleBeginReplayUnsafe', '-e', $code,
        :out, :err, :%env;
    ($proc.out.slurp(:close), $proc.err.slurp(:close).lines.grep(/begin/).join(','))
}

my $code = 'use MBRUDeclare; say mbru-declare';
my ($out, $err) = run-program($code);
is $out, "AB\n", 'the parse that compiles the module declares the variable';
is $err, 'MBRUDeclare begin,MBRUDeclare begin2', 'both BEGINs ran once, at the parse, in order';
($out, $err) = run-program($code);
is $out, "AB\n", 'a load from the cached tree declares it too';
is $err, 'MBRUDeclare begin', 'it runs only the declaring BEGIN again';
($out, $err) = run-program($code);
is "$out|$err", "AB\n|MBRUDeclare begin", 'and so does a bytecode hit';
# A top-level one (no `unit` package) declaring a list of variables.
$code = 'use MBRUDeclareTop; say mbru-declare-top';
($out, $err) = run-program($code);
is "$out|$err", "X P Q\n|MBRUDeclareTop begin,MBRUDeclareTop begin2", 'the top-level form at the parse';
($out, $err) = run-program($code);
is "$out|$err", "X P Q\n|MBRUDeclareTop begin", 'a load from the cached tree';
($out, $err) = run-program($code);
is "$out|$err", "X P Q\n|MBRUDeclareTop begin", 'a bytecode hit';

my $raku = run $*EXECUTABLE, '-e', 'BEGIN my %h = <a>.map({ $_ => 1 }).hash; say %h', :out;
is $raku.out.slurp(:close), "\{a => 1}\n", 'the program form is unchanged';
