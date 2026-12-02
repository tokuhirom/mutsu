# Routines a `start` body calls keep the JIT unless an `await` is reachable

ADR-19820 stage 3 parks an `await` inside a routine a `start` body calls. It
does so by making every frame between the body and the `await` a parkable
frame, and a parkable frame runs interpreted. Stage 3b decided "might reach an
`await`" from a frame's own ops: any call of a non-builtin routine counted. So
in

```raku
sub inc($x) { $x + 1 }
sub work { my $s = 0; for ^200_000 { $s = inc($s) }; $s }
await start { work() };
```

`work` ran its hot loop interpreted, at +35% instructions over stage 3a
(#19922).

Now the routine calls are followed: each callee name is resolved (all
candidates of a multi) and its body checked in turn, memoized per code
object. `inc` never awaits, so neither `work` nor the `start` body joins,
and `work` keeps the JIT. An `await` three calls down, or reachable only
through mutual recursion, is still found.

The check only ever trades speed. A frame that joins needlessly runs
interpreted. An `await` under a frame that should have joined but did not
blocks its thread, as every `await` did before ADR-17790. Unknown callees
(closures, frame-lexical routines, names with no compiled body yet) count as
reaching.
