# Mistakes in interpolated text are reported as such

`"$x<y"`, a `<` right after an interpolated variable that no `>` closes, is
refused with "Unable to parse quote-words subscript; couldn't find '>'". It was
reported as a generic "Confused", and `qq{$x<y}`, a heredoc and an `s///`
replacement printed the text as it stood.

A syntax error in the text of a heredoc or of a replacement no longer shows the
internal message "this compilation unit does not round-trip through RakuAST".
