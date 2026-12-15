use Test;

# A builtin prelude is parsed on the first unit that needs it, between that
# unit's parse and its compile. The prelude's parse used to reset the parser's
# lexical scopes, so the unit's compile no longer saw the types the unit
# declared (`NativeCall::Types` and its `void`), while a warm load, which
# replays those names, did. The warm run then found a recorded input changed
# and compiled the module again; only the third run hit the cache (#22317).
plan 3;

my $cache = $*TMPDIR.add("mutsu-prelude-scopes-{$*PID}");
$cache.mkdir;

%*ENV<XDG_CACHE_HOME> = $cache.Str;
%*ENV<MUTSU_PRECOMP_TRACE> = '1';

sub run-probe() {
    my $proc = run($*EXECUTABLE, '-e', 'use NativeCall::Types; say "ok"', :out, :err);
    ($proc.out.slurp.chomp, $proc.err.slurp);
}

my ($cold-out, $cold-err) = run-probe();
my ($warm-out, $warm-err) = run-probe();

unlike $warm-err, /'input changed'/, 'the warm run finds every recorded input unchanged';
like $warm-err, /'NativeCall/Types.rakumod: hit'/, 'the warm run is served from the bytecode cache';
is $warm-out, $cold-out, 'warm output matches cold output';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
