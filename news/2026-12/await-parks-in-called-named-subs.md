# `await` inside a called named sub parks the whole `start` frame chain

Stage 3b of ADR-19820 (§5, frame-chain replay) extends what stage 3a did for
closures to named subs. An `await` inside a sub a `start` body calls, directly
or through other subs and closures, now releases the worker thread:

```raku
sub fetch($i) { await $ready; $i }
my @t = (^300).map: -> $i { start { fetch($i) } };   # 300 OS threads before
```

- **Arming.** A `CallFunc` / `CallFuncNamed` op in a parkable frame arms
  itself as a routine call, unless the builtin table knows the name.
- **Joining.** Each of the four compiled-routine body loops (the named path,
  the positional and typed light paths, the zero-parameter fast path) joins
  the chain when that arm is its own and the routine is replay-safe. The
  light paths push no call frame of their own, so a routine that does not
  join while a chain is active goes on the chain as a barrier. Without it, a
  light recursive call could look like the frame that joined.
- **Claiming.** The arm says which kind of callee may claim it. A block that
  a routine call enters through a builtin (`map`'s block, a multi
  candidate's `where` block) therefore takes the arm without joining.
- **TRIR.** A routine whose call site is armed declines TRIR and runs as
  bytecode, where its body loop can park.

Multi dispatch, `return`, `state`, recursion and `try` around the call all
park and resume. A sub whose default or `where` clause would run code on a
replay keeps blocking. Methods are the next stage.
