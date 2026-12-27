# Heredocs needed before their body

The body of a heredoc starts on the line after its marker. Code that runs while
the program is compiled and that is followed by more code on the marker's line
needs the text before it is read. mutsu took the text anyway, or failed with an
unrelated syntax error; it now refuses such a program as rakudo does.

- `BEGIN say q:to/END/; my $x;`, constants, `use` arguments, enum values,
  `is default(...)`, literal parameters and type arguments
  (`my R[q:to/END/] $x`) report "Premature heredoc consumption".
- `sub f is DEPRECATED(q:to/END/) { }`, `sub f(--> q:to/END/) { }` and
  `class C does R[{ q:to/END/ }] { }` parse when the line ends behind the
  declaration. They were syntax errors.
- An operator, a method or a token whose name needs such a text, and one named by
  an interpolating string (`sub infix:["a$x"]`, `&infix:["a$x"]`), throw
  `X::Syntax::Extension::TooComplex`.
- A quote with an adverb is a literal parameter: `multi f(q:c/b/) { }`.
- `RakuAST::Heredoc` nodes with the `heredoc` processor can be evaluated.
- "Useless use" warnings about the last term on a marker's line no longer quote
  the heredoc's body.
