use Test;

# A child that fills one of its pipes waits until somebody reads it, so its
# output pipes are read together, and its input is written meanwhile (#24040).

plan 9;

constant BIG = 300_000;
my $code = q:to/END/;
    my $in = @*ARGS[0] ?? $*IN.get !! '';
    $*ERR.print('x' x 300_000);
    say "done$in";
    END

{
    my $p = run $*EXECUTABLE, '-e', $code, '', :out, :err;
    is $p.err.slurp(:close).chars, BIG, 'stderr of a run that captures both';
    is $p.out.slurp(:close), "done\n", 'and its stdout';
}

{
    my $p = run $*EXECUTABLE, '-e', $code, 'in', :in, :out, :err;
    $p.in.say: '!';
    $p.in.close;
    is $p.err.slurp(:close).chars, BIG, 'stderr of a process with an input pipe';
    is $p.out.slurp(:close), "done!\n", 'and its stdout';
}

{
    my $p = run $*EXECUTABLE, '-e', $code, 'in', :in, :out, :err;
    $p.in.say: '!';
    $p.in.close;
    is $p.err.lines.map(*.chars).join(' '), BIG, '.lines of its stderr';
    is $p.out.lines.join(' '), 'done!', 'and of its stdout';
    is $p.exitcode, 0, 'and the exit code';
}

{
    my $first = run $*EXECUTABLE, '-e', q[print 'x' x 300_000], :out;
    my $second = run 'cat', :in($first.out), :out;
    is $second.out.slurp(:close).chars, BIG, 'a large output handed on to another process';
}

{
    my $first = run $*EXECUTABLE, '-e', q[print 'x' x 300_000], :out;
    my $second = run 'true', :in($first.out), :out;
    is $second.out.slurp(:close), '', 'which need not read it';
}
