# `.raku` and `.signature` of methods, regexes and placeholder routines

- A method object renders as Rakudo's does: `C.^lookup('m').raku` is
  ``method m (C $:: Int $x, *%_) { #`(Method|1) ... }`` instead of `Method.new`.
  A submethod, an accessor, an anonymous or lexical method and a multi candidate
  follow the same form; a dispatcher and a built-in method are spelled as their
  proto, a grammar's or a lexical `token` / `rule` / `regex` as its declaration.
- The `.signature`, `.arity` and `.count` of a multi method's dispatcher are its
  proto's, `(::T  $:: |)` when none is declared.
- `my method f($x)` takes any named argument, as every method does.
- `sub f { $^a; @_ }` lists `*@_` (and `*%_`) in its signature, and a routine's
  placeholder is a `Mu`. `.assuming` removes a placeholder it fills.
- `&?ROUTINE` in a method is the method object.
