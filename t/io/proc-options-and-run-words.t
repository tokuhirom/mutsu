use Test;

# #25726: the stream options of `Proc.new`, and the words of `run` and `shell`.

plan 20;

sub refused(&code) { { code(); CATCH { default { return .^name } } }; 'lives' }

is shell(:out, 'echo k').out.slurp, "k\n", 'shell takes a named argument before the command';
is refused({ run() }), 'X::Multi::NoMatch', 'run needs a command';
is refused({ run(()) }), 'X::Multi::NoMatch', 'an empty list is no command';
{
    my $warned = 0;
    CONTROL { when CX::Warn { $warned++; .resume } }
    is run('echo', Any, 'b', :out).out.slurp, " b\n", 'an undefined word is an empty string';
    ok $warned, '... with a warning';
}
is run('echo', <a b>, 'c', :out).out.slurp, "a b c\n", 'run flattens its words';

{
    my $p = Proc.new(:out);
    ok $p.out.defined, 'the pipe is there before the start';
    ok $p.spawn('echo', 'a'), 'spawn answers whether the program started';
    is $p.out.slurp, "a\n", 'Proc.new(:out) with spawn';
}
{
    my $p = Proc.new(:out);
    ok $p.shell('echo b'), 'shell answers whether the program started';
    is $p.out.slurp, "b\n", 'Proc.new(:out) with shell';
}
{
    my $p = Proc.new(:out, :!chomp);
    $p.shell('echo c');
    is-deeply $p.out.lines.List, ("c\n",), ':!chomp';
}
{
    my $p = Proc.new(:out, :bin);
    $p.shell('echo d');
    is-deeply $p.out.slurp.list, (100, 10), ':bin';
}
{
    my $p = Proc.new(:err);
    $p.shell('echo e >&2');
    is $p.err.slurp, "e\n", ':err';
}
{
    my $p = Proc.new(:merge);
    $p.shell('echo f >&2');
    is $p.out.slurp, "f\n", ':merge';
}
{
    my $p = Proc.new;
    ok $p.shell('exit 3'), 'a program that fails did start';
    is $p.exitcode, 3, '... and has its exit code';
    nok $p, '... and is false';
}
{
    my $first = run 'echo', 'g', :out;
    my $p = Proc.new(:in($first.out), :out);
    $p.spawn('cat');
    is $p.out.slurp, "g\n", ':in with the output of another Proc';
}
{
    my $p = Proc.new;
    $p.spawn('sh', '-c', 'kill -9 $$');
    is $p.signal, 9, 'the signal that ended it';
}
