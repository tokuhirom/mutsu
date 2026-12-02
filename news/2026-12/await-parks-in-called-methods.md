# `await` inside a called method parks the whole `start` frame chain

Stage 3c of ADR-19820 (§5, frame-chain replay) does for methods what stages
3a and 3b did for closures and named subs. An `await` inside a method that a
`start` body calls, directly or through other methods, subs and closures, now
releases the worker thread:

```raku
class Fetcher { method get($i) { await $ready; $i } }
my $f = Fetcher.new;
my @t = (^300).map: -> $i { start { $f.get($i) } };   # 300 OS threads before
```

- **Arming.** A `CallMethod` / `CallMethodMut` op in a parkable frame arms as a
  method call.
- **Joining.** The general method frame and the body run shared by the fast,
  lean and slot frames join the chain when the arm is theirs and the method is
  replay-safe: literal defaults only, and no `where` clause.
- **Slot frames.** A slot frame runs a copy of the method body, so the frame
  is keyed by the method's own code.
- **Reachability.** A method call reaches an `await` when some user method of
  that name, on any class, does. The receiver is only known when the call
  runs. A builtin method name has no user methods, so a call like `.push` or
  `.elems` never pulls a frame into the chain.

`self` calls, subclass overrides, multi methods, attribute writes, `state`,
`return` and `try` around the call all park and resume. Dynamic method calls
(`."$name"()`) stay barriers.
