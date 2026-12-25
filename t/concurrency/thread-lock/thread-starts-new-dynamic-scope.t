use Test;

# The code of a `Thread` and what a scheduler is cued with run in a dynamic scope
# of their own (#24166). A `start` block sees the one it was started in.

plan 9;

sub seen(&run) {
    my $*A = 7;
    my $got = Channel.new;
    run({ $got.send: $*A // 'none' });
    $got.receive
}

is seen({ Thread.start($_).finish }), 'none', 'Thread.start';
is seen({ my $t = Thread.new(code => $_); $t.run; $t.finish }), 'none', 'Thread.new and .run';
is seen({ $*SCHEDULER.cue($_) }), 'none', 'cue';
is seen({ $*SCHEDULER.cue($_, :in(0.01)) }), 'none', 'cue with a delay';
is seen({ $*SCHEDULER.cue($_, :every(0.01), :times(1)) }), 'none', 'cue that repeats';
is seen(-> &code { await start { code() } }), 7, 'a start block sees the variable';

{
    my @*A = 1, 2;
    my $got;
    Thread.start({ $got = (try @*A.elems) // 'none' }).finish;
    is $got, 'none', 'an array';
}

{
    my $got;
    Thread.start({ my $*A = 5; $got = do { sub g { $*A }; g } }).finish;
    is $got, 5, 'a thread has dynamic variables of its own';
}

{
    PROCESS::<$THREAD-SCOPE-TEST> = 3;
    my $got;
    Thread.start({ $got = $*THREAD-SCOPE-TEST }).finish;
    is $got, 3, 'and sees those of the process';
}
