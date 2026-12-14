# A closure call no longer runs a no-op clean-up of its locals

After every closure call, the caller's env was scrubbed of the closure's
own locals. A local was removed only when no tier of the caller's env held
it: a visible name is the caller's own binding, and removing it would
delete that binding (#8540). But a name no tier holds has nothing to
remove, so the removal never changed anything. Its probes still cost about
2k instructions per local on every call, around 20k for NativeCall's
`$!do` wrapper.

Release builds now skip the loop. Debug builds keep it and assert that the
removal changes nothing. The whole `t/` suite ran clean under that
assertion.

One NativeCall call of Trie-creation-native, `call_compiled_closure_in_unit`,
drops from 140,815 to 125,718 instructions (−10.7%), about −2.1% of one
`native-trie-insert`, measured with callgrind on a warm precomp cache.
Part of #21074.
