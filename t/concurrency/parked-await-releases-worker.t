use Test;

# ADR-17790 / #17790: a `start` parked in `await` should not hold an OS
# thread. On rakudo the parked task is a heap continuation and 3000 of them
# finish on a handful of threads, even under `ulimit -v 1500000`. mutsu's
# `await` blocked its thread, so the parked tasks needed one thread (and one
# stack reservation) each, and 3000 of them ran out of address space. Now an
# `await` in the `start` body's own frame parks the frame and frees the
# worker; an `await` anywhere else still blocks.
#
# Each case runs in a child process, so a limit or a hang stays there.

plan 9;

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
    is-deeply ($rc, $out), (0, "True\n" ~ [+](^300)),
        '300 parked start blocks hold fewer than 64 OS threads';
}
else {
    skip 'no /proc/self/task', 1;
}

# 2. The #17790 reproducer: 3000 parked tasks under a 1.5 GB address space.
if $*KERNEL.name eq 'linux' {
    my ($rc, $out) = run-child(parked(3000), :ulimit-v<1500000>);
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

# 8. What a parked frame keeps: `$/`, dynamics, state, a phaser, `temp`,
#    several promises, a nested start, timers and combinators.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my $p = Promise.new;
        my $*DYN = 'dyn';
        my @t;
        @t.push: start { "abc" ~~ /b/; my $m = ~$/; await $p; $m ~ ~$/ };
        @t.push: start { my $d = $*DYN; await $p; $d ~ $*DYN };
        @t.push: start { state $n = 0; $n++; await $p; $n };
        @t.push: start { my @log; LEAVE { @log.push('leave') }; await $p; 'phaser' };
        our $g = 'g0';
        @t.push: start { temp $g = 'g1'; await $p; $g };
        my ($a, $b) = Promise.new xx 2;
        @t.push: start { [+] await $a, $b };
        @t.push: start { await start { await $p; 42 } };
        @t.push: start { await Promise.in(0.05); 'timer' };
        @t.push: start { await Promise.allof($a, $b); 'allof' };
        @t.push: start { my %h = a => 1; await $p; %h<a> + (await $a) };
        sleep 0.1;
        $a.keep(1);
        $p.keep(5);
        $b.keep(2);
        say (await @t).raku;
        CODE
    is-deeply ($rc, $out),
        (0, '("bb", "dyndyn", 1, "phaser", "g0", 3, 42, "timer", "allof", 2)'),
        'a parked frame keeps its match, dynamics, state and lexicals';
}

# 9. A chain of 200 tasks, each awaiting the one before, and a task that
#    dies after it resumed.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my $first = Promise.new;
        my $prev = $first;
        for ^200 { my $q = $prev; $prev = start { (await $q) + 1 } }
        $first.keep(0);
        say await $prev;
        my $p = Promise.new;
        my $t = start { await $p; die "late" };
        $p.keep(1);
        try await $t;
        say $!.message;
        CODE
    is-deeply ($rc, $out), (0, "200\nlate"), 'a 200-task await chain, and a die after resuming';
}
