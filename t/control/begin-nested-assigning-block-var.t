use Test;

# A nested `BEGIN` whose closure assigns a variable of the enclosing block
# compiles (#21117): the parse-time analysis reads the lowered fragment, not
# the parser's tree, so it never hands the compiler an unlowered node.
# What the closure's variable is (the block's BEGIN-time pad, as on rakudo)
# is #20690; this pins only that the program compiles and runs.

plan 4;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    ($proc.exitcode, $proc.out.slurp(:close).trim)
}

is-deeply run-code('{ my $w; BEGIN my $c = { $w = 1 }; }; print "ok"'), (0, 'ok'),
    'in a bare block';
is-deeply run-code('sub f { my $w; BEGIN my $c = { $w = 1 } }; print "ok"'), (0, 'ok'),
    'in a routine';
is-deeply run-code('for 1..3 { my $w; BEGIN my $c = { $w = 1 }; $c() }; print "ok"'), (0, 'ok'),
    'in a loop, calling the closure';
is-deeply run-code('{ my $w; BEGIN my $c = { $w // 0 }; print $c() }'), (0, '0'),
    'a closure that only reads the variable';
