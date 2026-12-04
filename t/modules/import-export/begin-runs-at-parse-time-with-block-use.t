use v6;
use Test;

# ADR-20166: a top-level `BEGIN` of the program whose body `use`s a module
# (one the parse loaded, or Test) and calls what it imports runs at parse
# time: the import goes into the BEGIN's own block. Every expectation is what
# rakudo prints.

plan 4;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
for (
    'BEGIN { use Test; plan 1; ok 1 }; 1 +;', "1..1\nok 1 - \n", 'a use Test in the body',
    'BEGIN { my $x = do { use Test; &plan }; say $x.name }; 1 +;', "plan\n", 'a use in a do block of the body',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

{
    # `use lib` extends the search path for the whole process: such a BEGIN
    # still waits for the prologue, where it runs.
    my %r = run-code 'BEGIN { use lib "t/lib"; say "lib" }; say "run";';
    is %r<out>, "lib\nrun\n", 'a use lib in the body still runs, in the prologue';
}

my $name = BEGIN { use Test; &is.name };
is $name, 'is', 'a value-form BEGIN with a use gives its value';
