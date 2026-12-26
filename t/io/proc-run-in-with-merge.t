use Test;

# With `:in` the child lives on after `run` returns; `:merge` still puts both
# of its streams in `.out`.

plan 6;

sub child(|c) { run('sh', '-c', 'cat; echo err >&2', :in, |c) }

{
    my $proc = child(:out, :merge);
    $proc.in.say('hi');
    $proc.in.close;
    is $proc.out.slurp(:close), "hi\nerr\n", '.out.slurp holds both streams';
    is $proc.exitcode, 0, 'the exit code is known';
}
{
    my $proc = child(:out, :err, :merge);
    $proc.in.say('hi');
    $proc.in.close;
    is $proc.out.lines.join('|'), 'hi|err', '.out.lines, with :err too';
    nok $proc.err.defined, '.err stays undefined';
}
{
    my $proc = shell('cat; echo err >&2', :in, :out, :merge);
    $proc.in.say('hi');
    $proc.in.close;
    is ($proc.out.get, $proc.out.get).join('|'), 'hi|err', 'shell, read with .get';
}
{
    my $first = run('cat', :in, :out);
    my $proc = run('sh', '-c', 'cat; echo err >&2', :in($first.out), :out, :merge);
    $first.in.say('q');
    $first.in.close;
    is $proc.out.slurp(:close), "q\nerr\n", 'fed by the pipe of another process';
}
