use v6;
use Test;

# An empty import list still loads the module as the parser reaches the use.
# A syntax error later in the unit cannot prevent that compile-time effect.
plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    %(exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

for '()', 'Empty' -> $empty {
    my %r = run-code("use LoadsAtParseTime $empty; my \$x = ;");
    like %r<out>, /'LoadsAtParseTime loaded'/, "$empty loads before a later parse error";
    isnt %r<exitcode>, 0, "$empty still reports the later parse error";
}

is run-code(q[use LoadsAtParseTime (); say 'runtime'])<out>,
    "LoadsAtParseTime loaded\nruntime\n", 'empty import loads exactly once';

my %missing = run-code(q[use LoadsAtParseTime (); loads-at-parse-time()]);
isnt %missing<exitcode>, 0, 'empty import does not import exports';

is run-code(q[use EmptyUseHook (); say 'runtime'])<out>,
    "EmptyUseHook loaded\nruntime\n", 'empty import does not run sub EXPORT';
is run-code(q[use EmptyUseHook Empty; say 'runtime'])<out>,
    "EmptyUseHook loaded\nruntime\n", 'Empty does not run sub EXPORT';
