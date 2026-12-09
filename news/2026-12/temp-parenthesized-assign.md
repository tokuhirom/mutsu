# Assigning to a parenthesized `temp` or `let`

`(temp $indent) += 2` died with "Cannot modify an immutable value", and
`(temp $i) = 5` failed to compile. A parenthesized `temp`/`let` answers the
container it saved, so an assignment writes through it. mutsu now lowers both
forms as it lowers the statement form `temp $x += 2`: save the variable or
element, then assign to it. Scope exit restores it as before.

Found in Typesafe::XHTML::Writer (REA sweep #20342), whose generated tag
subs all start with `(temp $indent)+=2;`.
