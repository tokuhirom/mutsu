# CORE's element read outranks a user subscript candidate with a capture

Without a user `proto`, CORE's `postcircumfix:<[ ]>` read candidates
(`(\SELF, Int:D \pos)`, `(\SELF, Any:D \pos)`, ...) take part in the dispatch
of an element read. A user candidate with a capture or a slurpy positional,
such as `multi sub postcircumfix:<[ ]>(B:D \c, $pos, |cap)`, is the less
specific of a tied pair, so rakudo gives `B.new[1]` to CORE's `AT-POS` and
calls the user candidate only for a subscript where it is narrower
(`B.new['a']`). mutsu called the user candidate for both; the read path now
applies the same rule as the assignment path (#21815). A user `proto` still
starts a family of its own (#21928).
