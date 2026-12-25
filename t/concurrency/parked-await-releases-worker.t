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

plan 19;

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
#    Their simultaneous resume must leave heap headroom while the worker pool
#    grows; debug workers each reserve a 16 MiB stack (#20383).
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

# 6. An `await` in a loop, a `try` or a called sub works, whether it parks
#    (a `for`, a `try`: ADR-19820 §2) or blocks (a called sub).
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

# 10. ADR-19820 stage 2: an `await` inside a `for` loop (over a list or an
#     integer range, nested, mid-expression, with next/last) and inside a
#     `try` region parks; one inside `while` or `given` blocks. A CATCH never
#     sees the park itself, only a broken promise.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my @p = Promise.new xx 6;
        my @t;
        @t.push: start { my @r; for @p[0..2] -> $q { my $v = await $q; @r.push($v) }; @r.join(',') };
        @t.push: start { my $s = 0; for ^3 -> $i { $s += 10 * await @p[$i] }; $s };
        @t.push: start { my @r; for ^2 -> $i { for ^2 -> $j { @r.push("$i$j:" ~ await @p[$i + $j]) } }; @r.join(' ') };
        @t.push: start { my $x = try { (await @p[3]) + 1 }; $x };
        @t.push: start { my $r = try { await @p[5]; 'no' } // 'caught'; $r };
        @t.push: start { try { CATCH { default { print "inner caught {.message};" } }; await @p[5] }; 'after' };
        @t.push: start { my @r; for ^4 -> $i { next if $i == 1; last if $i == 3; @r.push(await @p[$i]) }; @r.join(',') };
        @t.push: start { my $n = 0; my $s = 0; while $n < 2 { $s += await @p[$n]; $n++ }; given 1 { $s += await @p[$_] }; $s };
        sleep 0.1;
        .keep($++ + 1) for @p[0..4];
        @p[5].break('bad');
        say (await @t).raku;
        CODE
    is-deeply ($rc, $out),
        (0, 'inner caught bad;("1,2,3", 60, "00:1 01:2 10:2 11:3", 5, "caught", "after", "1,3", 5)'),
        'awaits inside for loops and try regions';
}

# 11. 300 tasks parked inside a `for` loop's `try` hold no threads.
if $has-proc {
    my ($rc, $out) = run-child(q:to/CODE/);
        my $starter = Promise.new;
        my (@ready, @worker);
        for ^300 -> $id {
            @ready.push: my $ready = Promise.new;
            @worker.push: start {
                my $s = 0;
                for ^2 -> $k { $ready.keep if $k == 0; try { $s += await $starter } }
                $s + $id
            }
        }
        await @ready;
        sleep 0.2;
        say '/proc/self/task'.IO.dir.elems < 64;
        $starter.keep(1);
        say (await @worker).sum;
        CODE
    is-deeply ($rc, $out), (0, "True\n45450"), '300 tasks parked in a loop hold no threads';
}
else {
    skip 'no /proc/self/task', 1;
}

# 12. ADR-19820 stage 3: an `await` inside a closure the body calls parks by
#     replaying the chain of frames: through nested closures, from inside a
#     loop, through recursion, with defaults, `where` clauses, state and
#     captured variables. A closure whose parameter default calls a routine
#     is not replay-safe: its `await` blocks, and the default runs once.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my @p = Promise.new xx 4;
        my $count = 0;
        sub side { $count++; 7 }
        my @t;
        @t.push: start { my &f = -> $x { (await @p[0]) + $x }; f(10) };
        @t.push: start { my &inner = -> { await @p[2] }; my &outer = -> $k { $k ~ inner() }; outer("x") };
        @t.push: start { my &f = -> $i { await @p[$i] }; my @r; for ^3 -> $i { @r.push(f($i)) }; @r.join(',') };
        @t.push: start { my &f = -> $x = 5 { (await @p[3]) + $x }; f() };
        @t.push: start { my &f = -> $x where * > 0 { (await @p[3]) + $x }; f(1) };
        @t.push: start { my &f = -> $x = side() { (await @p[0]) + $x }; f() };
        @t.push: start { my &r = -> $n { $n == 0 ?? (await @p[0]) !! r($n - 1) + 1 }; r(50) };
        @t.push: start { my $x = 0; my &f = { $x++; await @p[0]; $x }; f(); f(); $x };
        @t.push: start { my @log; my &f = -> $v { @log.push("pre$v"); my $r = await @p[1]; @log.push("post$v"); $r }; f(1); f(2); @log.join(',') };
        sleep 0.1;
        .keep($++ + 1) for @p;
        say (await @t).raku;
        say $count;
        CODE
    is-deeply ($rc, $out),
        (0, qq[(11, "x3", "1,2,3", 9, 5, 8, 51, 2, "pre1,post1,pre2,post2")\n1]),
        'awaits inside called closures';
}

# 13. 300 tasks parked two closures deep, inside a loop, hold no threads.
if $has-proc {
    my ($rc, $out) = run-child(q:to/CODE/);
        my $starter = Promise.new;
        my (@ready, @worker);
        my &waiter = -> $id { await $starter; $id };
        for ^300 -> $id {
            @ready.push: my $ready = Promise.new;
            @worker.push: start {
                $ready.keep;
                my &w = -> $i { waiter($i) + 0 };
                my $s = 0;
                for ^1 { $s += w($id) }
                $s
            }
        }
        await @ready;
        sleep 0.2;
        say '/proc/self/task'.IO.dir.elems < 64;
        $starter.keep(1);
        say (await @worker).sum;
        CODE
    is-deeply ($rc, $out), (0, "True\n44850"), '300 tasks parked inside called closures hold no threads';
}
else {
    skip 'no /proc/self/task', 1;
}

# 14. ADR-19820 stage 3b: an `await` inside a named sub the body calls parks
#     the same way: through nested subs, from inside a loop, through
#     recursion, `state`, multi dispatch, `return`, named and defaulted
#     parameters, a `try`, and a sub calling a closure. A sub whose `where`
#     clause or default calls a routine is a barrier: its `await` blocks, and
#     the default runs once. `map`'s block is entered by a builtin, not by the
#     call site, and is a barrier too.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my @p = Promise.new xx 4;
        my $count = 0;
        sub side { $count++; 7 }
        sub plain($x) { (await @p[0]) + $x }
        sub inner { await @p[2] }
        sub outer($k) { $k ~ inner() }
        sub byidx($i) { await @p[$i] }
        sub dflt($x = 5) { (await @p[3]) + $x }
        sub wh($x where * > 0) { (await @p[3]) + $x }
        sub sidedflt($x = side()) { (await @p[0]) + $x }
        sub rec($n) { $n == 0 ?? (await @p[0]) !! rec($n - 1) + 1 }
        sub st { state $n = 0; $n++; await @p[0]; $n }
        my @log;
        sub logged($v) { @log.push("pre$v"); my $r = await @p[1]; @log.push("post$v"); $r }
        multi mm(Int $x) { (await @p[1]) + $x }
        multi mm(Str $x) { "s" ~ await @p[1] }
        sub ret($x) { return (await @p[2]) * $x if $x > 1; 0 }
        sub viamap { map({ await @p[$_] }, ^3).join(',') }
        sub named(:$a = 2) { (await @p[1]) + $a }
        sub viaclosure { my &c = -> $y { await @p[$y] }; c(3) }
        my @t;
        @t.push: start { plain(10) };
        @t.push: start { outer("x") };
        @t.push: start { my @r; for ^3 -> $i { @r.push(byidx($i)) }; @r.join(',') };
        @t.push: start { dflt() };
        @t.push: start { wh(1) };
        @t.push: start { sidedflt() };
        @t.push: start { rec(50) };
        @t.push: start { st() + st() };
        @t.push: start { logged(1); logged(2); @log.join(',') };
        @t.push: start { mm(1) ~ mm("a") };
        @t.push: start { ret(3) + ret(1) };
        @t.push: start { viamap() };
        @t.push: start { named() + named(:a(10)) };
        @t.push: start { viaclosure() };
        @t.push: start { my $s = 0; try { $s = plain(1) }; $s };
        sleep 0.1;
        .keep($++ + 1) for @p;
        say (await @t).raku;
        say $count;
        CODE
    is-deeply ($rc, $out),
        (0, qq[(11, "x3", "1,2,3", 9, 5, 8, 51, 3, "pre1,post1,pre2,post2", "3s2", 9, "1,2,3", 16, 4, 2)\n1]),
        'awaits inside called named subs';
}

# 15. 300 tasks parked two named subs deep, inside a loop, hold no threads.
if $has-proc {
    my ($rc, $out) = run-child(q:to/CODE/);
        my $starter = Promise.new;
        my (@ready, @worker);
        sub waiter($id) { await $starter; $id }
        sub w($i) { my $s = 0; for ^1 { $s += waiter($i) }; $s }
        for ^300 -> $id {
            @ready.push: my $ready = Promise.new;
            @worker.push: start { $ready.keep; w($id) + 0 }
        }
        await @ready;
        sleep 0.2;
        say '/proc/self/task'.IO.dir.elems < 64;
        $starter.keep(1);
        say (await @worker).sum;
        CODE
    is-deeply ($rc, $out), (0, "True\n44850"), '300 tasks parked inside called named subs hold no threads';
}
else {
    skip 'no /proc/self/task', 1;
}

# 16. #19922: whether a routine joins the chain follows the routines it calls.
#     An `await` three subs down, or reached only through mutual recursion,
#     still parks; a routine whose own callees never await (`inc`) does not
#     join, and the routine around it does only for the call that awaits.
if $has-proc {
    my ($rc, $out) = run-child(q:to/CODE/);
        my $starter = Promise.new;
        my (@ready, @worker);
        sub c($i) { await $starter; $i }
        sub b($i) { c($i) + 0 }
        sub a($i) { b($i) }
        sub ping($n, $i) { $n == 0 ?? c($i) !! pong($n - 1, $i) }
        sub pong($n, $i) { ping($n, $i) }
        sub inc($x) { $x + 1 }
        sub work($i) { my $s = 0; for ^10 { $s = inc($s) }; $s + a($i) - 10 }
        for ^300 -> $id {
            @ready.push: my $ready = Promise.new;
            @worker.push: start { $ready.keep; $id %% 2 ?? work($id) !! ping(5, $id) }
        }
        await @ready;
        sleep 0.2;
        say '/proc/self/task'.IO.dir.elems < 64;
        $starter.keep(1);
        say (await @worker).sum;
        CODE
    is-deeply ($rc, $out), (0, "True\n44850"), 'an await reached through a call chain or a cycle still parks';
}
else {
    skip 'no /proc/self/task', 1;
}

# 17. ADR-19820 stage 3c: an `await` inside a method the body calls parks
#     too: `self` calls, a subclass override, defaults, `where`, recursion,
#     attribute writes, multi methods, `return`, named parameters, a method
#     calling a sub, `state`, `try` around the call and a loop of calls. A
#     method whose default or `where` clause would run code is a barrier.
{
    my ($rc, $out) = run-child(q:to/CODE/);
        my @p = Promise.new xx 4;
        my $count = 0;
        sub side { $count++; 7 }
        class Box {
            has $.v;
            has @.log;
            method plain($x) { (await @p[0]) + $x + $!v }
            method inner { await @p[2] }
            method outer($k) { $k ~ self.inner }
            method dflt($x = 5) { (await @p[3]) + $x }
            method wh($x where * > 0) { (await @p[3]) + $x }
            method sidedflt($x = side()) { (await @p[0]) + $x }
            method rec($n) { $n == 0 ?? (await @p[0]) !! self.rec($n - 1) + 1 }
            method logged($w) { @!log.push("pre$w"); my $r = await @p[1]; @!log.push("post$w"); $r }
            multi method mm(Int $x) { (await @p[1]) + $x }
            multi method mm(Str $x) { "s" ~ await @p[1] }
            method ret($x) { return (await @p[2]) * $x if $x > 1; 0 }
            method named(:$a = 2) { (await @p[1]) + $a }
            method viasub { helper(self) }
            method count { state $n = 0; $n++; await @p[0]; $n }
        }
        sub helper($b) { $b.inner + 1 }
        class Sub is Box { method inner { (await @p[2]) * 10 } }
        my $b = Box.new(:v(100));
        my @t;
        @t.push: start { $b.plain(10) };
        @t.push: start { $b.outer("x") };
        @t.push: start { Sub.new(:v(1)).outer("y") };
        @t.push: start { $b.dflt() };
        @t.push: start { $b.wh(1) };
        @t.push: start { $b.sidedflt() };
        @t.push: start { $b.rec(50) };
        @t.push: start { my $l = Box.new(:v(0)); $l.logged(1); $l.logged(2); $l.log.join(',') };
        @t.push: start { $b.mm(1) ~ $b.mm("a") };
        @t.push: start { $b.ret(3) + $b.ret(1) };
        @t.push: start { $b.named() + $b.named(:a(10)) };
        @t.push: start { $b.viasub };
        @t.push: start { $b.count + $b.count };
        @t.push: start { my $s = 0; try { $s = $b.plain(1) }; $s };
        @t.push: start { my @r; for ^3 { @r.push: $b.inner }; @r.join(',') };
        sleep 0.1;
        .keep($++ + 1) for @p;
        say (await @t).raku;
        say $count;
        CODE
    is-deeply ($rc, $out),
        (0, qq[(111, "x3", "y30", 9, 5, 8, 51, "pre1,post1,pre2,post2", "3s2", 9, 16, 4, 3, 102, "3,3,3")\n1]),
        'awaits inside called methods';
}

# 18. 300 tasks parked two methods deep, inside a loop, hold no threads.
if $has-proc {
    my ($rc, $out) = run-child(q:to/CODE/);
        my $starter = Promise.new;
        my (@ready, @worker);
        class Waiter {
            method wait($id) { await $starter; $id }
            method work($i) { my $s = 0; for ^1 { $s += self.wait($i) }; $s }
        }
        my $w = Waiter.new;
        for ^300 -> $id {
            @ready.push: my $ready = Promise.new;
            @worker.push: start { $ready.keep; $w.work($id) + 0 }
        }
        await @ready;
        sleep 0.2;
        say '/proc/self/task'.IO.dir.elems < 64;
        $starter.keep(1);
        say (await @worker).sum;
        CODE
    is-deeply ($rc, $out), (0, "True\n44850"), '300 tasks parked inside called methods hold no threads';
}
else {
    skip 'no /proc/self/task', 1;
}

# 19. A `start` block that is one call, which a call of a closure held in a
# variable could run without a frame of its own, parks as well.
if $has-proc {
    my ($rc, $out) = run-child(q:to/CODE/);
        my $starter = Promise.new;
        my @worker;
        sub waiter($id) { await $starter; $id }
        for ^300 -> $id { @worker.push: start { waiter($id) + 0 } }
        sleep 1;
        say '/proc/self/task'.IO.dir.elems < 64;
        $starter.keep(1);
        say (await @worker).sum;
        CODE
    is-deeply ($rc, $out), (0, "True\n44850"), '300 tasks that are one call hold no threads';
}
else {
    skip 'no /proc/self/task', 1;
}
