# Perl 5's variables are refused where rakudo refuses them

mutsu knew Perl 5's punctuation variables mostly in front of an `=`. `if $@ { }`, `my @- = 1`,
`$-[1]` or `$\;` ran as something else or ended in an unrelated error, and `$|++` was refused though
rakudo reads an anonymous `$` there. The check now has one arm for each rule of rakudo's grammar,
the replacement for `$^O` and its like included.

In a regex, `/a @{b}/` ended in an internal error and `/$#a/` in "Regex not terminated", because the
`#` was read as a comment. Both now name the Perl construct and point behind it.

An anonymous `$` in front of `~`, `^` or `:` is read as a variable with an operator behind it
(`$~~1`), as with the other operators.
