# More constructs rakudo parses (#22962, part 7)

More of the constructs in #22962 now parse, and run as they do in Rakudo
2026.11:

- Symbol operators you declare:
  - `-♥` with a declared `term:<♥>`;
  - `√4 + 1` with a symbol prefix declared `is looser(&infix:<+>)`;
  - `√« @a`, a hyper over a declared prefix.
- Declarations:
  - `my token enum { }` declares a token named `enum`;
  - `my $r = my token a { }` stores the Regex;
  - `my $v but True` is `(my $v) but True`;
  - `my (Int $?) = 1` declares an anonymous optional element.
- Calls and operators:
  - `say @a».=abs` (a hyper `.=` as an argument);
  - `say 1 ==> say()` (a feed after a `say` call);
  - a declared `infix:<is>`.
- Signatures:
  - `--> “a”`, a curly-quoted return value;
  - `sub f(q{a})`, a quoted literal parameter.
- Regexes:
  - `<::alpha>`, a name with an empty leading part;
  - `<?~~>`;
  - `:i(True)`.
