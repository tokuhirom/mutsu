use Test;

# The hidden parameter of a `react` block is named while the block compiles.
# The name came from a counter of the process, so the cached compile of a
# module with a `react` block differed from a fresh one when other blocks had
# been compiled before it in only one of the two processes, and a warm load
# under MUTSU_PRECOMP_VERIFY=1 stopped with status 70.
plan 4;

my $dir = $*TMPDIR.add("mutsu-verify-react-{$*PID}");
my $lib = $dir.add('lib');
$lib.mkdir;
LEAVE { run 'rm', '-rf', $dir.Str }

$lib.add('VerifyReact.rakumod').spurt: q:to/MOD/;
    unit module VerifyReact;
    sub total(*@values) is export {
        my $sum = 0;
        react { whenever Supply.from-list(@values) { $sum += $_ } }
        react { whenever Supply.from-list(@values) { $sum += $_ } }
        $sum
    }
    MOD

# The second script compiles `react` blocks of its own ahead of the module.
my $plain = $dir.add('plain.raku');
$plain.spurt: "use lib '$lib'; use VerifyReact; say total(1, 2, 3);\n";
my $after = $dir.add('after.raku');
$after.spurt: qq:to/PROBE/;
    use lib '$lib';
    BEGIN EVAL 'react \{ whenever Supply.from-list(1) \{ \} \}; react \{ \}';
    use VerifyReact;
    say total(1, 2, 3);
    PROBE

my %env = %*ENV;
%env<MUTSU_PRECOMP_VERIFY> = '1';
for $plain, $after -> $cold {
    %env<XDG_CACHE_HOME> = $dir.add("cache-{$cold.basename}").Str;
    for $cold, ($cold === $plain ?? $after !! $plain) -> $script {
        my $proc = run($*EXECUTABLE, $script.Str, :out, :err, :%env);
        my $out = $proc.out.slurp(:close);
        my $err = $proc.err.slurp(:close);
        is $proc.exitcode ~ " $out", "0 12\n", "{$script.basename}, the cache filled by {$cold.basename}"
            or diag $err;
    }
}
