# `await` inside a called closure parks the whole `start` frame chain

A `start` block already released its worker thread while it waited on an
`await` written directly in its body, in a loop or in a `try` (ADR-19820 stages
1 and 2). An `await` inside a closure the body *called* still blocked the
thread:

```raku
my $p = Promise.new;
my &get = -> { await $p };
my @t = (^300).map: { start { get() + 1 } };   # 300 OS threads before
$p.keep(1);
say [+] await @t;
```

This is stage 3a of ADR-19820 (§5, frame-chain replay). A closure call site
inside a parkable frame arms itself with its operand-stack snapshot. A callee
one frame deeper claims it when its body can park and its signature can be
replayed: no `where` clauses, no sub-signatures, and only literal defaults.
The callee then joins a stack of parkable frames. On an `await`, every frame
on that stack saves its own `ParkedFrame` (ip, locals, verdicts, operand
stack, environment and loop records), innermost first. When the promise
resolves, the task calls the `start` block again, and each frame in the chain
restores its saved state as it is entered, down to the `await`, which runs
again.

A callee whose signature cannot be replayed keeps the old behaviour and blocks
its thread. Named subs and methods are the next stages.
