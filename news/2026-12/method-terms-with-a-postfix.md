# Declared methods and rules as the start of an expression

- `method m { 5 }.name`, `method m { 5 }(4)`, `method m { 5 }».name`, and the same of
  `submethod`, `only method`, `my method`, `method !p`, `token t { a }.name` and
  `multi token`, work as statements of a class, a grammar or a role. They were
  a declaration followed by a call on the topic.
- A role body may use a method it declares as a value (`my $m = method m { 5 }`). It
  died with "Method initializer has no registered declaration prototype".
- `%h.BIND-KEY("a", my $x) = 5` and `@a.BIND-POS(0, my $x) = 5` assign the bound variable.
- An element bound with `BIND-KEY` or `BIND-POS` to a typed variable has the variable's type:
  `%h.BIND-KEY("a", my Int $x); %h<a> = "s"` is refused.
