use Test;

# ADR-0123 / #9377: the worker pool grows only while a full-size stack fits the
# address-space budget, queues work for a running worker past it, grows
# regardless when every worker is blocked, and turns a thread the OS refuses
# into a catchable X::AdHoc instead of a panic.

plan 9;

my $exe = $*EXECUTABLE.absolute;

sub run-child(Str $code, :%env, Str :$ulimit) {
    my %e = %*ENV;
    %e{.key} = .value for %env;
    my @cmd = $ulimit
        ?? ('bash', '-c', "ulimit -v $ulimit; exec \"\$@\"", '_', $exe, '-e', $code)
        !! ($exe, '-e', $code);
    my $p = run |@cmd, :out, :err, :env(%e);
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close);
    ($p.exitcode, $out, $err)
}

my $burst = q:to/CODE/;
    my @p;
    for ^64 { @p.push: start { my $s = 0; $s += $_ for ^2000; $s } }
    say (await @p).elems;
    CODE

# A budget of 0 allows no optional growth at all: the first task gets the one
# worker it needs, and the other 63 queue for it instead of each reserving a
# 256 MiB stack.
{
    my ($code, $out, $err) = run-child($burst, :env(MUTSU_STACK_BUDGET_MB => 0));
    is $out.trim, '64', 'a CPU-bound burst queues for a running worker under a zero budget';
    is $code, 0, '... and exits cleanly';
}

# Every worker blocked on work that is still queued: the pool must grow past
# the budget, or this deadlocks.
{
    my $code = q:to/CODE/;
        my $gate = Promise.new;
        my @waiters = (^6).map: { start { await $gate; 1 } };
        my $opener = start { $gate.keep(True); 1 };
        say (await @waiters, $opener).elems;
        sub nest($n) { $n == 0 ?? 0 !! await start { 1 + nest($n - 1) } }
        say nest(10);
        CODE
    my ($exit, $out, $err) = run-child($code, :env(MUTSU_STACK_BUDGET_MB => 0));
    is $out.lines.join(','), '7,10', 'blocked workers still get their queued work run under a zero budget';
}

if $*KERNEL.name ne 'linux' || !"/bin/bash".IO.e {
    skip 'ulimit -v needs Linux and bash', 6;
}
else {
    # The #9377 shape: under a 3 GB address-space limit, 64 x 256 MiB stacks
    # cannot all exist. This panicked with EAGAIN in `thread_compat` before.
    my ($code, $out, $err) = run-child($burst, :ulimit<3000000>);
    is $out.trim, '64', 'a start burst completes under ulimit -v';
    unlike $err, /panicked/, '... without a panic';

    # A burst of workers that all BLOCK on one promise forces the pool to grow
    # past the budget (every worker is blocked). Those required threads must
    # stay small (ADR-17392's initial stack): taking a full 256 MiB stack each past the
    # budget spent the heap's half of the limit, so a later spawn broke its
    # promise with EAGAIN or the next malloc aborted the process (the JobQueue
    # distribution's t/01-queue under the ecosystem sandbox's 6 GB limit).
    my $blocked = q:to/CODE/;
        my $gate = Promise.new;
        my atomicint $parked = 0;
        my @p = (^48).map: { start { $parked⚛++; await $gate; 1 } };
        my $t0 = now;
        sleep 0.01 until ⚛$parked == 48 || now - $t0 > 20;
        $gate.keep;
        await Promise.anyof(Promise.allof(@p), Promise.in(30));
        say @p.grep({ .status ~~ Kept }).elems;
        CODE
    my ($bcode, $bout, $berr) = run-child($blocked, :ulimit<6000000>);
    is $bout.trim, '48', 'a burst of blocked start workers completes under ulimit -v'
        or diag "stderr: $berr";
    is $bcode, 0, '... and exits cleanly';

    # Leave the process almost no address space beyond what it already uses,
    # so no thread stack fits: every refusal must be a catchable X::AdHoc.
    # The child lowers its own `RLIMIT_AS` to its current size plus a slack
    # below the smallest stack (2 MiB in a release build, ADR-17392).
    # Measuring in-process makes the slack exact: a separate calibration run
    # varied by a whole 64 MiB malloc arena under load, enough for a 4 MiB
    # stack to fit and the refusal to go missing. The slack must stay below
    # the 2 MiB stack itself: at 3000 KiB a release build's stack mapping
    # (2 MiB plus a guard page) fit whenever nothing else had used the slack
    # up, as when `use NativeCall` was compiled in-process (a cold precomp
    # cache, or `MUTSU_PRECOMP_VERIFY`). The thread was then created, and its
    # first allocation found no room for a malloc arena and aborted the
    # child (#19698).
    my $refuse = q:to/CODE/;
        use NativeCall;
        sub setrlimit(int32, CArray[uint64] --> int32) is native {*}
        my constant RLIMIT_AS = 9;
        my $vmsize-kib = "/proc/self/status".IO.lines.grep(/^VmSize/).head.words[1].Int;
        my $limit = CArray[uint64].new(($vmsize-kib + 1_500) * 1024 xx 2);
        die "setrlimit failed" if setrlimit(RLIMIT_AS, $limit);
        my $p = start { 42 };
        try await $p;
        say "start: ", $!.^name, ": ", $!.message if $!;
        try Thread.start({ 1 });
        say "thread: ", $!.^name, ": ", $!.message if $!;
        say "survived";
    CODE
    my ($rc, $rout, $rerr) = run-child($refuse);
    ok $rout.contains('survived'), 'a refused thread does not take the process down';
    my @refusals = $rout.lines.grep(/^ ['start'|'thread'] ': '/);
    # An awaited refusal arrives `but X::Await::Died`, as in rakudo.
    ok @refusals && @refusals.all ~~ /'X::AdHoc' '+{X::Await::Died}'? ': Could not create a new Thread'/,
        '... and surfaces as X::AdHoc'
        or diag "stdout: $rout\nstderr: $rerr";
}
