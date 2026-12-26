# More of what a string interpolates

- A closure in a double-quoted string ends where its code ends: a `}` in a comment, a quote construct or a regex (`"{ q[}] }"`, `"{ $x ~~ /\}/ }"`) was taken for the closer, and the string did not compile.
- `"%$h<a>"`, `"%$h.keys()"` and `"@$x.join(',')"` interpolate the contextualizer; the sigil used to stay as text. They also work over attributes (`"@$.list[]"`), dynamic variables, placeholders, `$_` and `$/`.
- Placeholder arrays and hashes interpolate: `"%^a<k>"`, `"@^b[]"`, `"%:h<k>"`.
- `q:h` and `q:a` read dynamic variables and attributes: `q:h/%*ENV<HOME>/`.
- `\qq[…]`, `\q[…]` and `\qw[…]` work in `q/ /`, `Q:q/ /` and `‘ ’`, with whitespace before the delimiter too. As in rakudo, `\qq(…)` with nothing in between is no quote.
- `‘ ’` strings know the escapes of `q`: `\\` and `\’`.
- More method calls interpolate: `"$x.&{ … }()"`, `"$x.&(&f)()"`, `"$x.Str::uc()"`, `"$x.*uc()"` and the private `"$self!name()"`.

A compile error inside the condition of an `if`, `unless`, `elsif` or `when` (`if "\d" { }`, `if $x ~~ /a{2}/ { }`) is reported as itself; it used to come out as "Confused" at the keyword.
