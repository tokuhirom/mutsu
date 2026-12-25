use Test;

# Loading a module from source while a `BEGIN` runs must not leak what that
# module declares into the parse of the unit: with an empty precompilation
# cache a later `BEGIN` was put off past the syntax error (#23910).

plan 4;

my $cache = $*TMPDIR.add("mutsu-cold-cache-{$*PID}-{(^1_000_000).pick}");
$cache.mkdir;
sub remove($path) {
    if $path.d && !$path.l { remove($_) for $path.dir; $path.rmdir } else { $path.unlink }
}
END { remove($cache) if $cache }

sub output($code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = $cache.absolute;
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :%env;
    $proc.err.slurp(:close);
    $proc.out.slurp(:close)
}

my $code = 'use Test; BEGIN plan 1; BEGIN throws-like q[sub foo;], X::UnitScope::Invalid, "dead"; 1 +;';
my $cold = output($code);
like $cold, /'ok 1 - dead'/, 'the BEGIN before a syntax error runs with a cold cache';
is output($code), $cold, 'and says the same with a warm one';

# One EVAL's declarations are not the next one's.
is EVAL('constant A23910 = 1; BEGIN { A23910 }'), 1, 'a constant read by a BEGIN';
throws-like 'BEGIN { A23910 + 1 }', X::Undeclared::Symbols, 'which the next EVAL does not know';
