# A statement-leading hash can be the left operand of an operator

A statement that begins with a hash composer, such as
`{ invalid_args => 2, ... }{$!type} // 1`, now parses as one expression
(#19939). The hash's subscripts and method calls were already handled, and
so were a comma and a word infix (`or`, `x`). A symbolic infix (`//`, `+`,
`~`, ...) ended the statement after the hash, which left a stray operator
and a parse error.

Netease::MusicBox has a routine like this in `MusicBox::Error`, which most of
its modules load. The nine modules that failed to compile because of it now
load.
