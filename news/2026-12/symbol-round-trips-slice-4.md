# The interner's per-thread memo answers fresh copies of a name too

The fourth slice of #22593 works on `Symbol::intern` and `Symbol::lookup`
themselves, and on a few callers that asked them for nothing:

- The small per-thread memo in front of the interner now picks its slot
  from the text (its length and at most 16 of its bytes) instead of from
  the text's address. A name built afresh on each call, such as a named
  argument's key or a qualified probe in a scratch buffer, now hits the
  memo too. Before, it hashed the whole string and probed the table.
  A hit is still confirmed by comparing bytes with the symbol's own text.
- A memo hit is a small leaf function: everything past a miss moved out
  of line. A name of up to 16 bytes is compared as two machine words
  instead of through `memcmp`.
- The candidate-key probe for a multi family looks for a plain sub of the
  name in each package only once some key actually matches.
- Calling a `Method` object reads its marker attributes by symbol.
- A captured multi dispatcher that is called as a code value resolves
  its name again only when the captured set is not already the live
  family.

The `Symbol::*` share of all instructions, measured with callgrind on a
profiling build:

| run | before | after |
|---|---|---|
| 1D-integrals (full) | 1.74% | 1.14% |
| Grid-graph shortest path (full) | | 0.29% |
| Grid-graph shortest path, 70x70 | 0.60% | 0.38% |
| Find-clusters (`srand(1)`) | 2.02% | 1.41% |

All three full runs are now at or under the 1.5% #22593 asked for. The
largest remaining cost found on Find-clusters is not a symbol cost: once any
routine is rewrapped, every by-name call resolves its callee again to look
for wrappers. That is 2.7% of the run, tracked in #22667.
