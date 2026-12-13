# A `dir` entry is `eqv` to the same path made with `.IO`

`dir("x/")[0] eqv "x/a.pod6".IO` was False. A `dir` entry leaves its
`SPEC` and `CWD` unset when they are the defaults, while `.IO` records
them, and `eqv` compared the stored attributes (#21738). Rakudo's
`Any:D eqv Any:D` compares what `.raku` renders, which fills both in.

`eqv` on two IO::Path objects now compares their `.raku`. Perl6::Documentable's
`recursive-dir` test (`is-deeply` against a list of `.IO` paths) passes.
