# Everyday operators no longer push a method out of its compiled body

A method that used `%`, `"$a-$b"`, `min` / `max`, `$s ~= ...`, `$x .= name`,
`$!n++`, `$!n += ...`, `[+] @!list` or a `for` with `$_` left its compiled body
at that operator on every call, and ran interpreted after eight of them. The
compiled body now has all of these.

So does a closure that ends in one of its own variables
(`-> $x { my $z = ...; $z > 3 ?? $z !! $x + 1 }`), which hands out the variable
itself.
