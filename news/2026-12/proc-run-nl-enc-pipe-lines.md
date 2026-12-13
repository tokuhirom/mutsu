# `run(..., :nl, :enc)` sets how the output pipe reads lines

`run 'printf', 'a#b#c#', :out, :nl('#')` gave `.out.lines` as one line
`a#b#c#`: `run` ignored `:nl` and `:enc`, and the pipe always split on
`"\n"` (#21681).

`run` and `shell` now record `:nl` and `:enc` on the Proc and its captured
pipes. `lines` and `get` split on that separator, and a single-byte `:enc`
(`ISO-8859-1`, `ascii`) decodes the bytes one per character. Shell::Capture's
`capture(..., :nl('#'))`, `:nl("\0")` and `:enc('ISO-8859-1')` tests pass.
