# `RAKUDO_POD_DECL_BLOCK_USER_FORMAT` keeps `#|` formatting

With the environment variable `RAKUDO_POD_DECL_BLOCK_USER_FORMAT` set, rakudo
keeps a declaration's leading `#|` comments as written -- chomped, the empty
ones dropped, joined by newlines -- instead of normalizing them into one line.
mutsu ignored the variable. `.WHY.leading`, the declarator's `contents` and
`--doc` output now honour it. Exposed by the roast refresh that dropped the
rakudo TODO on `S26-documentation/block-leading-user-format.t`.
