use Test;

# A module's cached compile must encode exactly as a fresh compile in any
# later process (ADR-11756 §2.5). Two passes once built tables in the hash
# order of a name set, which differs between processes: the frame-lexical
# routine passes (a TRIR body's sibling-call table, the block's call-site
# constants), and the stored grammar rule plans were checked against a parse
# path the miss does not take (an empty `''` token). The nightly
# precomp-verify job failed JSON::Fast and Cro::Iri on these.
plan 7;

my $lib = $?FILE.IO.parent(2).sibling('lib').Str;
my $cache = $*TMPDIR.add("mutsu-precomp-order-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use PrecompVerifyLexicalOrder;
    say render(7);
    say checked('t', 3);
    say checked('t', 9);
    say so EmptyToken.parse('x');
    PROBE

sub run-probe() {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = $cache.Str;
    %env<MUTSU_PRECOMP_VERIFY> = '1';
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err, :%env);
    my $out = $proc.out.slurp(:close).chomp;
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my $expected = "a7,b7,c7,d7,e7,f7\nthree t at 3\nfine t\nTrue";

my ($cold-code, $cold-out, $cold-err) = run-probe();
is $cold-code, 0, 'cold run exits cleanly' or diag $cold-err;
is $cold-out, $expected, 'cold run: the module answers correctly';

# One hash order in five or more names repeats by chance; several warm runs
# make a nondeterministic table all but certain to show.
for 1..4 -> $n {
    my ($code, $out, $err) = run-probe();
    if $n == 1 {
        is $out, $expected, 'warm run: the cached compile gives the same answers';
    }
    is $code, 0, "warm run $n: the cached compile verifies against a fresh one"
        or diag $err;
}

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e { $e.d ?? rmtree($e) !! $e.unlink }
    $d.rmdir;
}
