# `utf16.Str` decodes instead of dying

`utf16` is an encoded string like `utf8`, and rakudo's `.Str` decodes both.
mutsu decoded only `utf8`, so `utf16.new(0x263A).Str`, `~`, interpolation and
`.join` died with `X::Buf::AsStr`. They now give `☺`. Other buffers still
refuse.

Xmav::JSON builds `\uXXXX` escapes as `utf16` buffers and joins them, so
every string with an escape failed; it now passes (#21629).
