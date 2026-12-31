use Test;

# rakudo's Lock::Async.protect is `$*AWAITER.await(self.lock)` and then the
# block; protect-or-queue-on-recursion awaits only a lock that is held.

plan 23;

class Asked does Awaiter {
    has &.how;
    has @.log;
    method await(Awaitable:D $a)     { @!log.push("{$a.^name} {$a.status}"); &!how($a) }
    method await-all(Iterable:D $i) { $i.map({ self.await($_) }).List }
}
my &waits   = { my $*AWAITER := Awaiter::Blocking; await $_ };
my &refuses = { die 'no waiting here' };

# --- an awaiter that waits ---------------------------------------------------

{
    my $asked = Asked.new(:how(&waits));
    my $*AWAITER := $asked;
    my $lock = Lock::Async.new;

    is $lock.protect({ 42 }), 42, 'protect answers what the block does';
    is-deeply $asked.log, ['Promise Kept'], 'the awaiter was asked, the lock being free';

    my $x;
    $lock.protect: { $x = 5 };
    is $x, 5, 'protect: { } runs its block';
    is $asked.log.elems, 2, 'and asks as well';

    try $lock.protect({ die 'inside' });
    is $!.message, 'inside', 'what the block dies of arrives';
    sub leaves() { $lock.protect({ return 7 }); 1 }
    is leaves(), 7, 'a return leaves the routine';

    my $free = $lock.lock;
    is $free.status, Kept, 'the lock was given back each time';
    Promise.in(0.05).then({ $lock.unlock });
    is $lock.protect({ 'after' }), 'after', 'a held lock is waited for';
    is $asked.log.tail, 'Promise Planned', 'through a promise not kept yet';
}

{
    my $asked = Asked.new(:how(&waits));
    my $*AWAITER := $asked;
    my $lock = Lock::Async.new;
    my $inside = Promise.new;
    my $go = Promise.new;
    my $other = start { $lock.protect({ $inside.keep; await $go; 'other' }) };
    $inside.result;
    Promise.in(0.05).then({ $go.keep });
    is $lock.protect({ 'mine' }), 'mine', 'a block of the pool hands the lock on';
    is-deeply $asked.log, ['Promise Planned'], 'to the promise that waits for it';
    is $other.result, 'other', 'and has ended itself';
}

# --- an awaiter that refuses -------------------------------------------------

{
    my $asked = Asked.new(:how(&refuses));
    my $*AWAITER := $asked;
    my $ran = False;

    my $lock = Lock::Async.new;
    throws-like { $lock.protect({ $ran = True }) }, X::AdHoc, message => 'no waiting here',
        'what the awaiter dies of arrives';
    nok $ran, 'the block did not run';
    is $lock.lock.status, Planned, 'the lock was taken by then, and stays so';

    is Lock.new.protect({ 1 }), 1, 'a Lock asks nobody';
}

# --- protect-or-queue-on-recursion -------------------------------------------

{
    my $asked = Asked.new(:how(&waits));
    my $*AWAITER := $asked;
    my $lock = Lock::Async.new;
    my @order;
    my $queued;
    $lock.protect-or-queue-on-recursion: {
        @order.push(1);
        $queued = $lock.protect-or-queue-on-recursion({ @order.push(2) });
        @order.push(3);
    }
    is-deeply @order, [1, 3, 2], 'a recursive use is queued';
    is $queued.status, Kept, 'and has run';
    is-deeply $asked.log, [], 'a free lock is not waited for';

    $lock.lock;
    Promise.in(0.05).then({ $lock.unlock });
    my $x;
    $lock.protect-or-queue-on-recursion({ $x = 3 });
    is $x, 3, 'a held one is';
    is-deeply $asked.log, ['Promise Planned'], 'through the awaiter';
}

# --- the built-in awaiter ----------------------------------------------------

{
    my $lock = Lock::Async.new;
    my $next;
    $lock.protect({ $next = $lock.lock; is $next.status, Planned, 'a lock in a protect block waits' });
    is $next.status, Kept, 'and has the lock when the block ends';
}
