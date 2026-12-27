# `await` asks `$*AWAITER`

Rakudo's `await` does no waiting itself. It hands what it was given to the
awaiter in the dynamic variable `$*AWAITER`: one defined `Awaitable` to
`.await`, anything else to `.await-all`. A program that binds its own awaiter
decides how its `await`s wait. A program that runs every task on one thread,
with a scheduler of its own that queues the work, needs exactly that: its
awaiter runs the queued work until the promise is kept, where a blocking
`await` would wait for ever.

mutsu's `await` never looked at `$*AWAITER`, and the variable did not exist:

```raku
class Canned {
    method await(Mu \a)   { 'asked' }
    method await-all(\i) { ('asked',) }
}
my $*AWAITER := Canned.new;
say await Promise.kept(1);   # rakudo: asked    mutsu before: 1
say $*AWAITER.^name;         # mutsu before: Dynamic variable $*AWAITER not found
```

Now:

- `$*AWAITER` is the type object `Awaiter::Blocking`, and inside a task on a
  pool worker (a `start` block, a `cue`, a timer) an instance of
  `ThreadPoolScheduler::ThreadPoolAwaiter`, as on rakudo.
- The `Awaiter` role exists, with its two required methods. The two built-in
  awaiters have `.await` and `.await-all`, so an awaiter can delegate to the
  one it replaced.
- `await` asks an awaiter the program bound, with `my $*AWAITER` or
  `PROCESS::<$AWAITER>`. What the awaiter's method throws reaches the caller
  `but X::Await::Died`. For the built-in awaiters `await` waits natively, as
  before: a program that binds none pays one probe of the dynamic scope.
- A `start` block does not inherit the awaiter of the code that made it, and
  no pool task sees `PROCESS::<$AWAITER>`: the pool's own awaiter is nearer. A
  thread started with `Thread.start` has the process awaiter.
- `Supply ~~ Awaitable` is true. It answered `False`, though `await $supply`
  worked.

Not done: `react` asks `$*AWAITER` on rakudo too, and `Lock::Async` and
`Lock::Soft` wait through it. On mutsu those still wait the built-in way under
a user awaiter.

Test: `t/concurrency/promise/await-asks-awaiter.t`.
