# The nightly precomp-verify job passes again

The nightly `precomp-verify` stress job (every precompilation cache hit is
compiled afresh and must encode byte-identically) had been red since
2026-12-12 on JSON::Fast, Cro::Iri and the files that load them.

- The frame-lexical routine passes (ADR-0113's routine pass and the block
  pass) built their list of surviving routines from a hash set, so a TRIR
  body's sibling-call table and the block's call-site constants came out in a
  different order in each process. The list is now sorted by name, package and
  body fingerprint.
- A stored grammar rule plan was verified against the full parser, while the
  miss it replaces (and the plan itself) goes through the tree lowerer first.
  The two spell an empty `''` token differently with the same meaning, so
  `token ipath-empty { '' }` failed verification. The check now takes the
  miss's own path.

`MUTSU_PRECOMP_VERIFY` mismatches inside a routine's TRIR body are now named
("routine X TRIR body differs") instead of falling back to a raw byte offset.
