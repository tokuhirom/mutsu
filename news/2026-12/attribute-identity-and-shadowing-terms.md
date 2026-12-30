# Identity of a bound attribute, and terms that shadow a parameter

- `$z =:= $!v` is `True` right after `my $z := $!v`, in the same call too. The same holds for an element bound to an attribute.
- A term that a loop, a branch, `try` or `do` declares (`my \e = 7`) no longer makes a parameter `\e` around it read-only.
