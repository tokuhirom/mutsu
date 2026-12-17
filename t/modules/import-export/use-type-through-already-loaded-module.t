use Test;

# A module that reaches a class only through another module (`RMT::User`
# uses `RMT::Ctx`, which uses `RMT::Exc`) knows the class at parse time even
# when the class's module was loaded before (`use RMT::Exc; use RMT::User`).
# Its `when X::RMT::Err { ... }` used to fail to parse ("needs parens to avoid
# gobbling block") with a cold cache (#22498). The runs use a fresh cache
# directory so that no earlier compile of the modules hides the bug.

plan 2;

my $lib = $?FILE.IO.parent(3).add('lib/reused-module-types').absolute;

sub run-cold(Str $code) {
    my $cache = $*TMPDIR.add("reused-module-types-{$*PID}-{now.Num}");
    $cache.mkdir;
    LEAVE { run 'rm', '-rf', $cache.absolute }
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = $cache.absolute;
    my $proc = run $*EXECUTABLE, '-I', $lib, '-e', $code, :out, :err, :%env;
    $proc.out.slurp(:close).trim ~ $proc.err.slurp(:close).trim
}

is run-cold('use RMT::Exc; use RMT::User; say rmt-catch()'), 'caught rmt',
    'the class is known when its module was loaded first';
is run-cold('use RMT::User; say rmt-catch()'), 'caught rmt',
    'the class is known when the chain loads its module';
