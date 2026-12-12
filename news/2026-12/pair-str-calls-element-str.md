# `Pair.Str` calls its key's and value's own `Str`

`(E.new => 1).Str` printed `E<19>	1` for a class `E` with its own `method Str`: mutsu answered
`Pair.Str` with the pure renderer, which cannot call a user method (#21221). Rakudo's `Pair.Str`
is `$!key.Str ~ "\t" ~ $!value.Str`.

The list-element stringifier (`list_element_stringify.rs`), which already resolves a list's
object elements through their own `Str`, now handles a `Pair` the same way. That covers `.Str`,
prefix `~`, interpolation and `eq`, and a Pair nested in a list. A quant hash whose element is
such a Pair also renders it through the element's own `Str` (`Setty.Str`) or `gist`.
