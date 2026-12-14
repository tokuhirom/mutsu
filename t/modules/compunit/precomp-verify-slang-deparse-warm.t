use Test;

# A slang host that deparses (`$<body>.ast.DEPARSE`) runs the injected
# `RakuAST::Deparse` class at BEGIN time, which fills the compiled chunks of
# that class's parameters before the module's cache entry is written. A fresh
# compile of the same module has none, so a warm load under
# `MUTSU_PRECOMP_VERIFY` stopped with status 70 (#22186). The chunks are
# derived from the parameter expressions, so the comparison leaves them out.
plan 3;

my $cache = $*TMPDIR.add("mutsu-slang-deparse-warm-{$*PID}");
$cache.mkdir;
my $test = $?FILE.IO.parent(3).add('lang/parsing/slang-scoped-declarator.t').Str;
my $lib = $?FILE.IO.parent(3).add('lib').Str;

my %env = %*ENV;
%env<XDG_CACHE_HOME> = $cache.add('xdg').Str;
%env<MUTSU_PRECOMP_VERIFY> = '1';
for <cold warm warm-again> -> $pass {
    my $proc = run($*EXECUTABLE, '-I', $lib, $test, :out, :err, :%env);
    $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    is $proc.exitcode, 0, "$pass load verifies" or diag $err;
}

LEAVE { run 'rm', '-rf', $cache.Str }
