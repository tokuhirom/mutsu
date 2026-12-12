# Spaced capture aliases in regex separators

A separator after `%` or `%%` can use a capture alias with whitespace around
`=`. The separator parser consumes the complete alias and its atom, and the
match records the separator under the alias name.
