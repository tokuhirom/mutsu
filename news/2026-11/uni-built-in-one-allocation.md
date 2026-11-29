# A Uni is built with one allocation fewer

Every `Uni` (`nqp::create(NFD)`, `.NFC`, ...) used to go through the boxed
value representation: its `UniData` was boxed, and the NaN-box encoder then
moved it out of the box into the `Arc` that holds it. That was one heap
allocation and one free too many per `Uni`. JSON::Fast's string decoder creates
one per escaped string slice, about 670,000 per 3000 decodes.

`Value::uni_from_codepoints` now packs the `UniData` straight into its `Arc`
(`NanBox::from_uni`). `bench-json-fast-decode@net+jit` drops from 965.6M to
953.8M instructions (−1.2%), and from 513,684 to 446,436 allocations.
