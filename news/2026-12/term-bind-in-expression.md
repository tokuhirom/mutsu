# A bind to a sigilless term is refused inside an expression

`my \t = 5; say((t := 2))` was read as an assignment and died at run time, and
`say(t := 2)` did not parse. Both are now the compile-time error rakudo gives,
"Cannot bind to 't' because it is a term and terms cannot be rebound".
