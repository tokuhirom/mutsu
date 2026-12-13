use Test;

# A class's `multi method bar is export` registers its sub form while a
# routine of the same short name (`multi sub bar`, imported by a later
# block's `use`) is still deferred from a warm precompilation cache. The
# deferred family registers first, as in source order (ADR-21203), so the
# warm run behaves as the cold one (#21652). Checked against rakudo.
plan 4;

my $lib = $*CWD.add('t/lib').Str;
my $cache = $*TMPDIR.add("mutsu-warm-pending-bar-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    \{
        class Bar \{ multi method bar (\$baz = 'default') is export \{ \$baz } }
        say Bar.new.bar;
        say Bar.new.bar('moonlight');
    }
    \{
        use WarmPendingMultiBar;
        say bar('x');
        say warm-foo('y');
    }
    PROBE

# Our own cache directory, so the first run really is cold whatever the
# developer's ~/.cache holds.
%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    my $err = $proc.err.slurp;
    my $out = $proc.out.slurp.chomp;
    diag $err if $err;
    $out;
}

my $expected = "default\nmoonlight\nsub bar x\nfoo y";
my $cold = run-probe();
my $warm = run-probe();

is $cold, $expected, 'cold run: the exported method and the imported multi sub both work';
is $warm, $expected, 'warm run: the same';
is run-probe(), $expected, 'a third run too';
is $warm, $cold, 'the warm run matches the cold one';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
