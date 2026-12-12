use Test;

# An operator whose name a `sub EXPORT` computes is known to the importing
# parse, as a literal name is (#21118): the parse-time load reads the map the
# hook returned for the `use`, not a scan of the module's source.
plan 6;

my $dir = $*TMPDIR.add("export-hook-computed-op-{$*PID}-{now.Int}");
$dir.mkdir;
$dir.add('ComputedOps.rakumod').spurt(q:to/END/);
sub EXPORT() {
    my $n = 'plusplus';
    Map.new:
        "&infix:<$n>" => sub ($a, $b) { $a + $b + 1 },
        '&prefix:<' ~ 'neg' ~ '>' => sub ($a) { -$a },
        "&term:<{ 'tau' }>" => sub { 6 };
}
END
$dir.add('UsesComputedOps.rakumod').spurt(q:to/END/);
unit module UsesComputedOps;
use ComputedOps;
our sub g is export { 1 plusplus 2 }
END

sub run-code($code) {
    my $proc = run $*EXECUTABLE, "-I$dir", '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    $proc.exitcode == 0 ?? $out !! "exit {$proc.exitcode}: $err"
}

is run-code('use ComputedOps; print 1 plusplus 2'), '4',
    'a computed infix name parses as an operator';
is run-code('use ComputedOps; print 1 plusplus 2 * 3'), '8',
    'it takes the default (additive) precedence';
is run-code('use ComputedOps; print neg 5'), '-5', 'a computed prefix name';
is run-code('use ComputedOps; print tau + 1'), '7', 'a computed term name';
is run-code('{ use ComputedOps; print 1 plusplus 1 }'), '3',
    'a use inside a block sees the computed operator';
is run-code('use UsesComputedOps; print g'), '4',
    'a module that uses the computed operator compiles';

END {
    if $dir.d {
        .unlink for $dir.dir;
        $dir.rmdir;
    }
}
