use Test;

# ADR-17790 / #17790: a `start` parked in `await` should not hold an OS
# thread. On rakudo the parked task is a heap continuation and 3000 of them
# finish on a handful of threads, even under `ulimit -v 1500000`. mutsu's
# `await` blocked its thread, so the parked tasks needed one thread (and one
# stack reservation) each, and 3000 of them ran out of address space.
#
# Each case runs in a child process, so a limit or a hang stays there.

plan 7;

my $exe = $*EXECUTABLE.absolute;

sub run-child(Str $code, :%env, Str :$ulimit-v) {
    my %e = %*ENV;
    %e{.key} = .value for %env;
    my $p = $ulimit-v
        ?? run 'sh', '-c', "ulimit -v $ulimit-v; exec \"\$0\" -e \"\$1\"", $exe, $code,
            :out, :err, :env(%e)
        !! run $exe, '-e', $code, :out, :err, :env(%e);
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close);
    ($p.exitcode, $out.trim, $err)
}

# The #17790 / Log::Dispatch shape: each task keeps its own promise, then parks
# on one shared promise.
sub parked(Int $n, Str $probe = '') {
    qq:to/CODE/;
        my \$starter = Promise.new;
        my (\@ready, \@worker);
        for ^$n -> \$id \{
            \@ready.push: my \$ready = Promise.new;
            \@worker.push: start \{ \$ready.keep; await \$starter; \$id }
        }
        await \@ready;
        $probe
        \$starter.keep;
        say (await \@worker).sum;
        CODE
}

my $has-proc = '/proc/self/task'.IO.d;

# 1. The parked tasks hold no threads.
if $has-proc {
    my ($rc, $out) = run-child(parked(300,
        q[sleep 0.2; say '/proc/self/task'.IO.dir.elems < 64;]));
    todo 'ADR-17790 stage 1: a parked await still holds its thread';
    is-deeply ($rc, $out), (0, "True\n" ~ [+](^300)),
        '300 parked start blocks hold fewer than 64 OS threads';
}
else {
    skip 'no /proc/self/task', 1;
}

# 2. The #17790 reproducer: 3000 parked tasks under a 1.5 GB address space.
if $*KERNEL.name eq 'linux' {
    my ($rc, $out) = run-child(parked(3000), :ulimit-v<1500000>);
    todo 'ADR-17790 stage 1: each parked await reserves a thread stack';
    is-deeply ($rc, $out), (0, ~[+](^3000)),
        '3000 parked start blocks complete under ulimit -v 1500000';
}
else {
    skip 'ulimit -v is Linux-only here', 1;
}

# 3. Past the thread limit (the ecosystem sandbox's `ulimit -u`), many parked
#    tasks still complete.
{
    my ($rc, $out) = run-child(parked(500), :env(MUTSU_USER_THREAD_LIMIT => 8));
    is-deeply ($rc, $out), (0, ~[+](^500)),
        '500 parked start blocks complete with 8 threads allowed';
}

# 4. A body that awaits more than once, with work between, keeps its lexicals
#    and its output order.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my ($a, $b) = Promise.new xx 2;
        my $t = start {
            my $x = 1;
            print "a";
            my $r = await $a;
            print "b";
            $x += $r;
            $x += await $b;
            print "c";
            $x
        };
        $a.keep(10);
        sleep 0.05;
        $b.keep(100);
        say ' ', await $t;
        CODE
    is-deeply ($rc, $out), (0, 'abc 111'), 'a body awaiting twice keeps its lexicals';
}

# 5. A broken promise rethrows at the `await`, breaking the start's promise.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my $p = Promise.new;
        my $t = start { await $p; 'not reached' };
        $p.break('oops');
        try await $t;
        say $t.status;
        say $!.message.contains('oops');
        CODE
    is-deeply ($rc, $out), (0, "Broken\nTrue"), 'a broken awaited promise breaks the start';
}

# 6. An `await` the body cannot park at (inside a loop, a `try`, a called
#    sub) still works, by blocking.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my @p = Promise.new xx 3;
        sub get($p) { await $p }
        my $t = start {
            my $s = 0;
            for ^2 -> $i { $s += await @p[$i] }
            $s += try { get(@p[2]) };
            $s
        };
        .keep($++ + 1) for @p;
        say await $t;
        CODE
    is-deeply ($rc, $out), (0, '6'), 'await in a loop, a try and a sub inside a start';
}

# 7. An `await` while holding a `Lock` resumes on the thread that holds it.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my $l = Lock.new;
        my $p = Promise.new;
        my $t = start { $l.lock; my $v = await $p; $l.unlock; $v };
        $p.keep(7);
        say await $t;
        say $l.protect({ 'free' });
        CODE
    is-deeply ($rc, $out), (0, "7\nfree"), 'an await under a held Lock';
}
