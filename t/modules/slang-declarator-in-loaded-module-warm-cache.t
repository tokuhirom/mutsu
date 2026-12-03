use Test;

# A module whose own packages run a declarator slang's actions composes each
# package when its parser closes it, in the module's package (ADR-19959
# slice 4). Those actions run only while the module parses, so its compile is
# not cached: a second run of the same program gives the same packages, where
# a cached AST would have skipped every action. Checked against rakudo
# (RakuAST frontend).
plan 4;

my $lib = $*CWD.add('t/lib').Str;
my $cache = $*TMPDIR.add("mutsu-slang-decl-cache-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use UnitDeclaratorSlangUser;
    say Greeting.^name, ' ', Greeting.HOW.collected.join(','), ' ', Greeting.hello;
    say UnitDeclaratorSlangUser::Farewell.HOW.collected.join(','), ' ',
        UnitDeclaratorSlangUser::Farewell.later;
    PROBE

# Our own cache directory, so the first run really is cold whatever the
# developer's ~/.cache holds.
%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    $proc.err.slurp;
    $proc.out.slurp.chomp;
}

my $cold = run-probe();
my $warm = run-probe();

my $expected = "UnitDeclaratorSlangUser::Greeting hello hi\nbye,later later";
is $cold.lines[0], $expected.lines[0],
    'an exported package of a unit module collects its own routine';
is $cold.lines[1], $expected.lines[1],
    'so does the next package, under the module\'s name';
is $warm, $cold, 'a second run gives the same packages';
is $warm, $expected, 'with every action run again';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
