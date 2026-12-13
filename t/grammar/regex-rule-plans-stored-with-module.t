use Test;

# A precompiled module stores the plans of the rules it declares
# (ADR-17640 §2.2), and a later load serves a rule's plan from there when the
# questions its parse asked get the same answers in the package the rule is
# parsed in. A subclass grammar that overrides a token the rule folds in
# gives a different answer, so it parses the rule itself. Every run is under
# MUTSU_PRECOMP_VERIFY=1, which also parses each served plan and requires the
# same encoding.
plan 8;

my $dir = $*TMPDIR.add("mutsu-stored-plans-{$*PID}");
$dir.mkdir;
my $lib = $dir.add('lib');
$lib.mkdir;
$lib.add('PlanG.rakumod').spurt: q:to/MOD/;
    unit grammar PlanG;
    token TOP   { <word>+ % <sep> }
    token word  { <+alpha +dash>+ }
    token dash  { '-' }
    token sep   { ',' }
    token alpha { <[a..z]> }
    MOD

my $script = $dir.add('use.raku');
$script.spurt: qq:to/SCRIPT/;
    use lib '{$lib}';
    use PlanG;
    grammar H is PlanG \{
        token dash \{ '_' \}
        token sep  \{ ';' \}
    \}
    say PlanG.parse('ab-c,d').so, ' ', H.parse('ab_c;d').so, ' ',
        PlanG.parse('ab_c').so, ' ', H.parse('ab-c').so;
    SCRIPT

my %env = %*ENV;
%env<XDG_CACHE_HOME> = $dir.add('xdg').Str;
%env<MUTSU_PRECOMP_VERIFY> = '1';
%env<MUTSU_VM_STATS> = '1';
for 1..2 -> $run {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    is $proc.exitcode, 0, "run $run: verify accepts every served plan" or diag $err;
    is $out, "True True False False\n", "run $run: each grammar matches with its own tokens";
    my $served = ($err ~~ / 'stored-served=' (\d+) /) ?? +$0 !! -1;
    if $run == 1 {
        is $served, 0, 'run 1: nothing is stored yet';
        my $found = run('find', $dir.add('xdg').Str, '-name', '*.plans', :out).out.slurp(:close);
        ok $found.chars, 'run 1: the module load stored a plans file';
    }
    else {
        ok $served > 0, 'run 2: rule plans are served from the store';
        ok $served < 6, 'run 2: the subclass whose answers differ parses its own';
    }
}

LEAVE { run 'rm', '-rf', $dir.Str }
