use Test;

# #21547 (ADR-21203): a unit served from the precompilation cache registers
# its plain routines on the first lookup instead of while its mainline runs.
# That replay happens in the importer's scope, so an importer lexical with the
# same name (`my &publish`) is visible there; it is neither a redeclaration of
# the module's `sub publish` nor what the module's own call to `publish`
# resolves to. Cold, warm and eager warm runs must agree.
plan 5;

my $lib = 't/lib-pending-caller-writeback';
my $cache = $*TMPDIR.add("mutsu-deferred-importer-lexical-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use PendingCache;
    my &publish = do \{
        my \$cache = Map.new;
        sub (\$key, \$value) \{ \$cache \}
    \};
    say cached(Int);
    say publish(1, 2);
    say cached(Str);
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe(*%env) {
    temp %*ENV;
    %*ENV{.key} = .value for %env;
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    my $err = $proc.err.slurp;
    $proc.out.slurp.chomp ~ ($err ?? "\nSTDERR: $err" !! '');
}

my $expected = join "\n", 'Int', 'Map.new(())', 'Str';

my $cold = run-probe();
my $warm = run-probe();
my $eager = run-probe(:MUTSU_EAGER_REGISTRATION<1>);

is $cold, $expected, 'cold run';
is $warm, $expected, 'warm run: the module calls its own sub, not the importer lexical';
is $eager, $expected, 'warm run with eager registration';
is $warm, $eager, 'deferred and eager warm runs agree';
is run-probe(), $expected, 'a second warm run agrees';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
