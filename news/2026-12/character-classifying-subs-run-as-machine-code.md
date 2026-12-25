# Subs that classify a character run as machine code

A small sub such as `sub is-letter(Str:D $c) { $c ge 'a' && $c le 'z' }` now
compiles its string comparisons to machine code, and a compiled body answers a
built-in method of a string or number (`$c.ord`, `$n.abs`) itself instead of
handing the call back. One call of the sub above costs about 1,900
instructions less. The tokenizer of `MCP::Server::Tool::Web` classifies a
character in 1.8 times rakudo's time, where it took 2.7 (#17971).
