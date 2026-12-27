# Declarations after `try`, method traits that list the methods so far, `EVAL` in a class's `BEGIN`

- A declaration after `try` stands in the enclosing scope for the undeclared-name check too: `try my \x = 5; say x`, `try my class A { }; A.new` and `try my (::T, $x) := (Int, 5); T` no longer say "Undeclared routine".
- A composed function is a `&` argument of a role: `role R[&c] { method m { c(3) } }; class A does R[*.succ o *.succ] { }`. The parameter was empty before.
- A method enters its class once its traits have run, so a `trait_mod:<is>` that lists `$*PACKAGE.^methods` sees the methods declared before its own. In a role body `.^methods`, `.^method_table`, `.^lookup` and `.^declares_method` answer for the methods read so far. One candidate of a role has a `.^method_table` and answers `.^declares_method`.
- A string `EVAL` in a `BEGIN` block of a class compiles in that class: `$?PACKAGE` is the class, and an `our sub` it declares is the class's.
- `EVAL ..., context => $ctx` compiles in the package of the context: `CORE::` and `SETTING::` are outside every package, `CALLER::` taken in a routine called from the body of a class names that class, and `CALLER::CALLER::` the caller's caller.
- `package P { }, 5` in a block or an `EVAL` is a list of two; the package was dropped.
