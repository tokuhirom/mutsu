# A range keeps its allomorph ends when it is stored

`my $r = <1>..<3>; $r.min` answers the allomorph `<1>`, as `(<1>..<3>).min`
does. Storing the range in a variable, an array or a hash turned its ends into
plain numbers.

A declaration with two nameless `$` of different types binds again:
`my (Line $ (:from($) (:$x))) := \($line)`.
