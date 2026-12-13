# A multi candidate's alias-spelled hoisted twin is retired

A compiled mainline registers each `multi` declaration twice, once in its
hoist prologue and once in source order. The hoist pass runs before a
`constant` alias in the signature is assigned, so it installed upstream
NativeCall's `multi sub postcircumfix:<[ ]>(CArray:D \array, $pos)` under
the written spelling `CArray:D`. The in-sequence pass resolved the alias to
`NativeCall::Types::CArray:D` and installed the candidate again under that
key. Both stayed registered:

- `&probe.candidates` listed every such candidate twice (NativeCall's
  `postcircumfix:<[ ]>` family had 12 candidates instead of 6);
- dispatch kept choosing the alias-spelled twin, and every bind resolved
  `CArray` again through the term and env walk (~14k instructions).

The in-sequence registration now removes the hoisted twin and its export
aliases once the resolved candidate is installed. A `CArray` element store
through NativeCall's `postcircumfix:<[ ]>` drops from ~120k to ~101k
instructions; argument binding alone drops from 33.7k to 15.3k.
Find-clusters' `copy-to-carray` pays this per element (#21074).
