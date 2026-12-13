# A caller frame keeps one env handle, not two

Every caller-frame entry recorded the calling frame's env twice: once on
`caller_env_stack`, the chain `$CALLER::` and `$DYNAMIC::` walk, and once in
the `callframe_stack` entry that `callframe(N)`, `EVAL` contexts and the
`CALLER::` stash read. The two stacks were pushed, popped and truncated in
lockstep, so the first was a mirror of the second that cost one extra `Env`
clone on push and one drop on pop for every call that records a caller frame.
In a program that loads `Test` that is every light call too (#7565).

`caller_env_stack` is gone. Its readers walk the entries' own envs
(`Interpreter::caller_envs`), and a `$CALLER::` write now lands in the env
`callframe(1).my` reads instead of only in the mirror.

On #7565's loop (callgrind slope over 200→1000 iterations, JIT and GC off,
profiling build, both sides warm) the `use Test` tax went from 1,739 to 1,372
instructions per iteration, 3.95% → 3.12% of the import-free floor; the floor
itself dropped from 44,080 to 43,962. Pinned by
`t/vm/frames/caller-env-on-callframe-entry.t`.
