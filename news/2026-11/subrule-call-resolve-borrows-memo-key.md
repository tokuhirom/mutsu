# A grammar's subrule call resolves with less per-call overhead

Every `<rule>` call a grammar makes goes through `rx_call_resolve`, about
5,000 times per YAMLish `load-yaml` of a 60-row document. Two per-call costs
went away:

- A call with arguments (`<block-node($indent)>`) looked its parsed
  candidates up under a key of three freshly-copied `String`s -- the package,
  the rule name and the rendered arguments -- on every probe, hit or miss. The
  memo is now keyed by the package and rule symbols, then the rendered
  arguments, so a lookup borrows its key; an integer argument renders straight
  into the key without an intermediate `String`.
- The "is any method wrap installed" question, a registry read lock, was
  asked twice per call (the wrapped-token check and the rule frame's routine
  slot); it is asked once.

A warm YAMLish `load-yaml` of the 60-row bench document (callgrind,
profiling build): 102.05M -> 101.51M instructions (-0.5%). Refs #12917.
