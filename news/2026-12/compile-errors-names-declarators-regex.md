# Compile-time errors name the right thing at the right place

- An undeclared capitalised name that is called (`FOO(1)`, `print STDERR "a"`), a stray `__FILE__`, `&FOO` and an assignment to an undeclared `&f` are refused before the program runs. An undeclared variable is reported before an undeclared routine.
- `say 1 if;`, `class 3 { }`, `sub 3 { }`, `token 3 { }` and `enum A;` get the message rakudo gives them. `class A;` says that `unit class` was probably meant.
- An error in a regex points at the spot, as in `/a |<HERE>/`, and no longer at the start of the regex. "Two terms in a row" points before the white space.
- `/a || | b/` is accepted.
- Under `:s`, the blank before a top-level `|`, `||` or `&` is significant: `"a b" ~~ /:s a | c/` matches `"a "`.
