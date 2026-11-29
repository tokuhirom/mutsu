# `.NFD` on a Str skips the general native lookup in TRIR

JSON::Fast's `str-escape` starts every key and string value it encodes with
`text.NFD`. Inside TRIR that method call went through the pure-scalar native
lane, whose general lookup (`try_native_method`: the receiver walk, the
method-table probe, the bookkeeping around it) cost about 2,400 instructions
before the handler ran, on a call whose own work is a few hundred for a short
ASCII string.

TRIR now calls the `Str` row's handler for `.NFC` / `.NFD` / `.NFKC` / `.NFKD`
directly, after the same guards: an augmented `Str` method or a user
`^find_method` still takes the general dispatch. The handler also stopped
allocating the form's name for every result, and sizes the codepoint store once
(one codepoint per byte for ASCII text) instead of growing it while collecting.

`bench-json-fast-encode@net+jit` drops from 530.9M to 504.5M instructions
(−5.0%), and `bench-json-fast@net+jit` by 1.0%. Pinned by
`t/oo/method/adr0112-trir-normalize-method.t`.
