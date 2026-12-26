# Code of a regex sees every kind of `:my` declaration

`"ab" ~~ / :my sub f { 5 }; a { say f() } /` was refused with "Undeclared
routine", and `:my &x = {5}`, `:my \y = 5`, `:my constant Y = 5` and
`:my multi f(Int) {5}` were unknown to the code of the regex in the same way.
All of them are in scope in the code after them now, and after the match.

An initializer or a routine of a regex may change a variable around the regex:
`/ a :my $y = $n++; b /` left `$n` as it was. A closure or a routine declared
there (`:my $x = sub { $^n };`) may take placeholders.
