# A user's one-character infix no longer breaks `&&`, `||`, `^^`, `%%` or `^..`

When a module declares an operator such as `multi sub infix:<&>`, the
built-in `&&` must still work. Before this fix, mutsu matched the user's `&`
against the first half of `&&`, so every later `&&` in the file was a parse
error (#19921). The same happened to `||` after a user `|`, `^^` and `^..`
after a user `^`, and `%%` after a user `%`. Longest-token matching now gives
the built-in operator the win, as it already did for `+&`, `**`, `//` and
`~~`.

Duckula declares an `infix:<&>` for its expression DSL. Most of its modules
failed to compile because of this, and they now load.
