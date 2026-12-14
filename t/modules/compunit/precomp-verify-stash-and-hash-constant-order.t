use Test;

# #21347: two parts of a compiled module were laid out in a hash's iteration
# order, so a warm load under MUTSU_PRECOMP_VERIFY=1 found the cached compile
# different from a fresh one and stopped with status 70: the rows of a `MY::`
# stash spec (a scope's hash map), and the serialized entries of a hash
# constant (a std `HashMap`). Cold and warm runs are separate processes with
# separate hash seeds; several pairs make a regression all but certain to
# show. (The stash is a bare block's: a mainline `MY::` that lists a routine
# trips #22191 on a warm debug load.)
plan 8;

my $dir = $*TMPDIR.add("mutsu-verify-stash-order-{$*PID}");
$dir.mkdir;
my $lib = $dir.add('lib');
$lib.mkdir;
$lib.add('VerifyStashOrder.rakumod').spurt: q:to/MOD/;
    unit module VerifyStashOrder;
    my constant COLORS = %( a => 1, b => 2, c => 3, d => 4, e => 5, f => 6, g => 7 );
    my %pad;
    {
        my $v1 = 1; my $v2 = 2; my $v3 = 3; my $v4 = 4; my $v5 = 5; my $v6 = 6;
        %pad = MY::.grep({ .key.starts-with('$v') });
    }
    sub probe() is export { COLORS.keys.sort.join ~ ' ' ~ %pad.keys.sort.join(',') }
    MOD

my $script = $dir.add('probe.raku');
$script.spurt: qq:to/PROBE/;
    use lib '{$lib}';
    use VerifyStashOrder;
    say probe();
    PROBE

for ^4 -> $i {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = $dir.add("c$i").Str;
    %env<MUTSU_PRECOMP_VERIFY> = '1';
    my @ok;
    for <cold warm> -> $phase {
        my $proc = run($*EXECUTABLE, $script.Str, :out, :err, :%env);
        my $out = $proc.out.slurp(:close);
        my $err = $proc.err.slurp(:close);
        diag "$phase: $err" if $proc.exitcode;
        @ok.push: $proc.exitcode == 0 && $out eq "abcdefg \$v1,\$v2,\$v3,\$v4,\$v5,\$v6\n";
    }
    ok @ok[0], "round $i: cold run";
    ok @ok[1], "round $i: warm run verifies and answers the same";
}

LEAVE { run 'rm', '-rf', $dir.Str }
