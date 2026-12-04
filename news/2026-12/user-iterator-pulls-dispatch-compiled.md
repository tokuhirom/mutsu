# A user Iterator's pulls take the compiled method dispatch

Six of the slow-path ratchet's `src/vm` sites (#20195) now go through the VM's
compiled method dispatch (`try_compiled_method_or_interpret`) instead of
calling the by-name dispatcher directly:

- the `pull-one` pulls that drive a `Seq` over a user `Iterator`;
- that iterator's `is-lazy`;
- the cat handle's `get`, `path` and `next-handle` pulls;
- the `.list` that a destructuring bind takes of its source.

A user method there runs as its compiled bytecode through the method cache, and
a built-in answers from its native row. Only what neither covers still reaches
the by-name dispatcher, through the one shared tail.

A `[+] Seq.new($iterator)` over 5,000 values, run 20 times, went from 0.39 s to
0.17 s in a release build. The `vm_helpers_lazy.rs` site, reached 27,904 times
by 69 files in the first survey, is no longer reached by them. The ratchet's
count falls from 88 to 82.
