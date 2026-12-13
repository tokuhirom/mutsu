use Test;

# An omitted named parameter of a multi candidate, typed with an imported
# enum's short name (`Level :$level` for `enum MOES::Level is export` inside
# `unit module MOES`), binds the enum's type object `MOES::Level`, also when
# the module loads from the precompilation cache (#21630, LogP6).

plan 6;

my $cache = $*TMPDIR.add("mutsu-multi-omitted-enum-short-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program() {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/MultiOmittedEnumShort', '-e',
        'use MOES; say filter(:name<a>); say filter(:name<a>, :create); say plain()',
        :out, :err, :%env;
    $proc.out.slurp(:close).lines
}

for <cold warm warm-again> -> $load {
    my @lines = run-program();
    is @lines[0], 'MOES::Level', "$load: a multi candidate binds the enum's type object";
    is @lines.skip.join(','), 'MOES::Level,MOES::Level',
        "$load: so do the other candidate and a plain sub";
}
