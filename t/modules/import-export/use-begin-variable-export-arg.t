use v6;
use Test;

plan 4;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

{
    my %r = run-code(q:to/CODE/);
        my $name;
        BEGIN $name = 'chosen';
        use BeginVarExportArg $name;
        say selected();
        CODE
    is %r<out>, "EXPORT chosen\nchosen\n",
        'a BEGIN value reaches the export hook and its result is imported';
    is %r<exitcode>, 0, 'the imported routine runs successfully';
}

{
    my %r = run-code(q:to/CODE/);
        my $name;
        BEGIN $name = 'before-error';
        use BeginVarExportArg $name;
        my $x = ;
        CODE
    is %r<out>, "EXPORT before-error\n",
        'the hook runs before a later syntax error is found';
    isnt %r<exitcode>, 0, 'the syntax error still fails the program';
}
