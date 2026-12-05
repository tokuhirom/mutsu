# `samewith` in a block inside a routine re-dispatches that routine

`samewith` is lexical: it re-dispatches the routine it is written in. Written
in a block inside a routine, such as a `.map` or `.hyper.map` callback or a
`start` block, it died with "samewith called outside of a dispatch context".
Two things lost the routine:

- Only a chunk that calls `samewith` itself made its routine take a call path
  that records the dispatch context. A block nested in the routine now marks
  the routine too.
- A worker thread started with no dispatch context. A thread forked for a
  block now carries the innermost one.

Sway::Config's `match_to_strs` uses this idiom (#20311).
