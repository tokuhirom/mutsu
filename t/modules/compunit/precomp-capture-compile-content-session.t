use Test;

# #21821: a module that declares a `state` sub is compiled once more before its
# mainline, to capture the shared sub bodies. That compile ran under a process
# counter session and filled the parameter chunks the mainline compile reuses,
# so the cached compile carried process-local ids. A BEGIN-time call (the
# `constant`) shifts the counter between the cold and the warm run, and the
# warm run under MUTSU_PRECOMP_VERIFY=1 stopped with status 70.
plan 6;

my $dir = $*TMPDIR.add("mutsu-capture-session-{$*PID}");
$dir.add('lib').mkdir;
$dir.add('lib/CaptureProbe.rakumod').spurt: q:to/MODULE/;
    unit module CaptureProbe;
    sub tidy($name) { $name.uc }
    constant NAMES = ('a', 'b').map: { tidy($_) };
    sub counter() is export { state $n = 0; ++$n }
    sub greet(:$who = NAMES.join(',')) is export { "hi $who" }
    MODULE
my $script = $dir.add('probe.raku');
$script.spurt: q:to/PROBE/;
    use CaptureProbe;
    say greet();
    say counter() + counter();
    PROBE

my %env = %*ENV;
%env<XDG_CACHE_HOME> = $dir.add('cache').Str;
%env<MUTSU_PRECOMP_VERIFY> = '1';
for <cold warm> -> $phase {
    my $proc = run($*EXECUTABLE, '-I', $dir.add('lib').Str, $script.Str, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    is $proc.exitcode, 0, "$phase run verifies" or diag $err;
    is $out.lines[0], 'hi A,B', "$phase run: the default reads the constant";
    is $out.lines[1], '3', "$phase run: the state sub keeps its state";
}

LEAVE { run 'rm', '-rf', $dir.Str }
