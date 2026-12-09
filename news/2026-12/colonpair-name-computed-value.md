# A `:sym(...)` name can use a value computed in a module

A declaration name may end in a colon pair with a parenthesized value, as in
`token d:sym(NAWS)`. rakudo evaluates the value at compile time. When the
parser can't know the value yet, for example an enum value a module computes
(`'NAWS' => 0x1F.chr`), mutsu now names the declaration when it registers.
The parser keeps the term in the name behind a marker. When the token, or a
class or role method, registers, it looks the term up in its declaring scope
and uses the term's `Str`, so `d:sym(NAWS)` is `d:sym<\x[1F]>`. A term that
isn't declared raises X::Undeclared.

This lets Net::Telnet's `Net::Telnet::Chunk` load, along with the
`::Connection`, `::Client` and `::Server` modules that depend on it (#20670).
