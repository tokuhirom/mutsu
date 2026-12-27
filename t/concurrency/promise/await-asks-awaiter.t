use Test;

# `await` hands its awaitables to `$*AWAITER`: one defined Awaitable to
# `.await`, anything else to `.await-all`. Expected values are rakudo's.

plan 45;

# --- the built-in awaiters ---------------------------------------------------

is $*AWAITER.^name, 'Awaiter::Blocking', 'the process awaiter is Awaiter::Blocking';
nok $*AWAITER.defined, 'and it is the type object';
ok Awaiter::Blocking ~~ Awaiter, 'Awaiter::Blocking does Awaiter';
is $*AWAITER.await(Promise.kept(7)), 7, 'its .await waits for a promise';
is-deeply $*AWAITER.await-all((Promise.kept(1), Promise.kept(2))), (1, 2),
    'its .await-all waits for each of a list';
is Awaiter::Blocking.await(start { 3 }), 3, '.await waits for a start block';
is (await start { $*AWAITER.^name }), 'ThreadPoolScheduler::ThreadPoolAwaiter',
    'a start block has the awaiter of the pool';
ok (await start { $*AWAITER.defined }), 'which is an instance';
throws-like { Awaiter::Blocking.await(5) }, X::TypeCheck::Binding::Parameter,
    '.await takes an Awaitable';
throws-like { Awaiter::Blocking.await-all((5,)) }, Exception,
    message => /'Can only specify Awaitable objects to await (got a Int)'/,
    '.await-all refuses what is no Awaitable';

# --- an awaiter of the program's own -----------------------------------------

class Canned {
    has @.asked;
    method await(Mu \a)   { @!asked.push('one ' ~ a.^name); 'canned' }
    method await-all(\i) { @!asked.push('all ' ~ i.elems); ('a', 'b') }
}

{
    my $canned = Canned.new;
    my $*AWAITER := $canned;
    is (await Promise.kept(1)), 'canned', 'await of one promise asks .await';
    is-deeply (await Promise.kept(1), Promise.kept(2)), ('a', 'b'),
        'await of two asks .await-all';
    is-deeply (await [Promise.kept(1), Promise.kept(2)]), ('a', 'b'),
        'await of an array asks .await-all';
    is-deeply (await (Promise.kept(1),)), ('a', 'b'),
        'await of a list of one asks .await-all';
    is-deeply (await 5), ('a', 'b'), 'what is no Awaitable goes to .await-all';
    is-deeply (await ()), ('a', 'b'), 'and so does an empty list';
    throws-like { await Any }, Exception,
        message => /'Must specify a defined Awaitable to await (got an undefined Any)'/,
        'an undefined argument is refused before the awaiter is asked';
    await Promise.kept(1);
    is-deeply $canned.asked,
        ['one Promise', 'all 2', 'all 2', 'all 1', 'all 1', 'all 0', 'one Promise'],
        'the awaiter was asked each time, in sink context too';

    sub in-a-callee() { await Promise.kept(1) }
    is in-a-callee(), 'canned', 'the awaiter is dynamic: a callee asks it too';

    my $in-start = start { $*AWAITER.^name ~ ' ' ~ await Promise.kept(9) };
    is Awaiter::Blocking.await($in-start), 'ThreadPoolScheduler::ThreadPoolAwaiter 9',
        'a start block does not inherit the awaiter of the code that made it';
    my $own = start { my $*AWAITER := Canned.new; await Promise.kept(9) };
    is Awaiter::Blocking.await($own), 'canned', 'but uses one it binds itself';
}
is (await Promise.kept(1)), 1, 'outside the scope the built-in awaiter waits again';

# --- an awaiter that delegates -----------------------------------------------

class Logging does Awaiter {
    has $.inner;
    has @.log;
    method await(Awaitable:D $a)    { @!log.push('await ' ~ $a.^name); $!inner.await($a) }
    method await-all(Iterable:D \i) { @!log.push('all ' ~ i.elems); $!inner.await-all(i) }
}

{
    my $log = Logging.new(inner => Awaiter::Blocking);
    my $*AWAITER := $log;
    is (await start { 1 }), 1, 'a delegating awaiter: one start block';
    is-deeply (await start { 1 }, start { 2 }), (1, 2), 'two start blocks';
    is-deeply (await start { 1 }, [start { 2 }, start { 3 }]), (1, 2, 3),
        'a nested list is flattened';
    is-deeply (await (^3).map: { start { $_ * 2 } }), (0, 2, 4), 'a lazy map of start blocks';
    my $channel = Channel.new;
    $channel.send(7);
    is (await $channel), 7, 'a Channel is one Awaitable';
    is (await Supply.from-list(4, 5, 6)), 6, 'a Supply is one Awaitable';
    is-deeply (await start { (1, 2).Slip }, start { 3 }), (1, 2, 3), 'a Slip result flattens';
    is-deeply $log.log,
        ['await Promise', 'all 2', 'all 3', 'all 3', 'await Channel', 'await Supply', 'all 2'],
        'each went to the method rakudo sends it to';

    my class Mine is Exception { method message() { 'mine' } }
    for (
        'a broken promise',     { await Promise.broken('gone') },              'X::AdHoc+{X::Await::Died}', 'gone',
        'a start block dying',  { await start { die 'in start' } },            'X::AdHoc+{X::Await::Died}', 'in start',
        'one broken of two',    { await Promise.kept(1), Promise.broken('x') }, 'X::AdHoc+{X::Await::Died}', 'x',
        'a typed exception',    { await start { Mine.new.throw } },            'Mine+{X::Await::Died}',     'mine',
    ) -> $what, &code, $name, $message {
        try code();
        is "$!.^name() | $!.message()", "$name | $message", "$what dies once with X::Await::Died";
    }
}

# --- what the awaiter throws -------------------------------------------------

{
    my class Typed is Exception { method message() { 'typed' } }
    my class Dies {
        method await(Mu \a)   { die 'no waiting here' }
        method await-all(\i) { Typed.new.throw }
    }
    my $*AWAITER := Dies.new;
    try await Promise.kept(1);
    is "$!.^name() | $!.message()", 'X::AdHoc+{X::Await::Died} | no waiting here',
        'what .await dies with gains X::Await::Died';
    try await Promise.kept(1), Promise.kept(2);
    is $!.^name, 'Typed+{X::Await::Died}', 'a typed exception of .await-all keeps its type';
    ok $! ~~ Typed, 'and still matches it';
}

# --- the process binding -----------------------------------------------------

{
    my $canned = Canned.new;
    PROCESS::<$AWAITER> := $canned;
    is (await Promise.kept(1)), 'canned', 'await asks PROCESS::<$AWAITER>';
    is Awaiter::Blocking.await(start { $*AWAITER.^name ~ ' ' ~ await Promise.kept(4) }),
        'ThreadPoolScheduler::ThreadPoolAwaiter 4',
        'a start block has the awaiter of the pool, not the process one';
    my $in-thread = Promise.new;
    Thread.start({ $in-thread.keep($*AWAITER.^name ~ ' ' ~ await Promise.kept(1)) }).finish;
    is Awaiter::Blocking.await($in-thread), 'Canned canned',
        'a thread of its own has the process awaiter';
    PROCESS::<$AWAITER> := Awaiter::Blocking;
    is (await Promise.kept(1)), 1, 'the built-in awaiter bound back waits natively';
}

# --- the role ----------------------------------------------------------------

class Counting is Awaiter::Blocking {
    has $.count = 0;
    method await(Awaitable:D $a) { $!count++; callsame }
}
{
    my $counting = Counting.new;
    my $*AWAITER := $counting;
    is (await start { 'via a subclass' }), 'via a subclass', 'a subclass of Awaiter::Blocking waits';
    is $counting.count, 1, 'and its own method ran';
}
throws-like 'class Half does Awaiter { method await($a) { } }', Exception,
    message => /"Method 'await-all' must be implemented by Half"/,
    'a class that does Awaiter needs both methods';
ok Supply.from-list(1) ~~ Awaitable, 'a Supply does Awaitable';
