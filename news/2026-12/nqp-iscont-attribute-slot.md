# `nqp::iscont($!attr)` answers from the attribute's slot

`nqp::iscont`, `nqp::isrwcont` and `nqp::iscont_i` / `_n` / `_s` on an
attribute (`$!val`) built the attribute's `.VAR` descriptor object through
the general mutating method dispatch on every call, only to classify it. A
plain value in the slot is now answered from the slot itself, with the same
rules the `.VAR` form applies; a slot that holds a container, a Proxy or an
aggregate, or that was `:=`-bound, still takes the `.VAR` form. In the #18832
repro (AttrX::Mooish's `store-value` shape) the container test drops from
about 35k to 6.5k instructions per call over a body that returns a lexical,
and 100,000 calls take 0.30 s instead of 0.65 s (raku 2026.11: 0.03 s).
