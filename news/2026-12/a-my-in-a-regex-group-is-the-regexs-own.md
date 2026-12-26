# A `:my` in a regex group belongs to the whole regex

A `:my` written inside a group, a capture group, a lookahead or a branch was
known only up to the end of that group, so `/ a [ :my $x = 6; ] $x /` took the
`$x` of the code around the regex, or none. It now declares for the rest of the
regex, as in Rakudo.

Its variable is also a variable, not a capture: what a `:my` or a code block
assigned stays assigned when the match goes back over it, or when the lookahead
that holds it fails. `/ :my $n = 1; [ { $n = 5 } b || c ] { say $n } /` prints 5
for "c", not 1. A `:my $x;` without a value holds the type object, not `Nil`.

Also fixed:

- `<@$a>`, `<?@$a>`, `<!@$a>`, `<y=@$a>` and `<$$a>` compile and match.
- `<y=@x>` keeps the captures of the regex in `@x` that matched under `y`.
- `:i` holds in the strings that `<@x>` reads.
- `$OUR::x` in a regex matches the value of the package's variable. It matched
  the empty string.
- A variable whose `:my` has not run matches nothing.
