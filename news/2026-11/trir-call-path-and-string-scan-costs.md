# Cheaper TRIR calls and string scans on JSON::Fast decode

Several costs that JSON::Fast's decoder paid on every value or every
character are gone:

- **Free variables.** `trir_seed_outers` and `trir_reseed_outers` run on
  every TRIR call, and reseed runs after every call a body makes. Most chunks
  have no free variable, yet each call paid the out-of-line body's prologue
  and epilogue. The empty test is now inlined into the caller. A cached free
  variable is also told apart from a container cell by its tag, without a
  `view()` decode.
- **Linked `CallGen` binds.** `unjsonify-string`'s `Uni:D \codes` parameter
  was type-checked twice per call: once by `uni_accepts_by_own_type`, and
  again by the binder's general `type_matches_value`. The binder now skips
  the second check when the first one already accepted. A scalar or `Uni`
  argument also skips the junction/aggregate `view()` decode.
- **`nqp::ordat` in TRIR.** The memo's identity hit is inlined into the op
  arms, so a per-character read no longer pays a function call.
- **`nqp::eqat` / `nqp::index`.** `eq_at` decided whether an ASCII needle was
  one grapheme per byte with `str::contains("\r\n")`, which builds a substring
  searcher on every call. It is now a byte scan for `\r`. `find_graphemes`
  searches a one-byte needle as a `char`, which is a `memchr`. The needle
  itself is read with a `Str` tag test instead of a `view()` decode.

On `bench-json-fast-decode` (callgrind, `BENCH_DET=1`) the run went from
940.4M to 902.3M instructions (**-4.1%**). Refs #8673.
