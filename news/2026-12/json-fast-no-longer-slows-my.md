# Loading JSON::Fast no longer slows down every `my`

After a program loaded some modules, such as JSON::Fast or SBOM::CycloneDX,
every `my $x = ...` declaration in the program took a slow path, about four
times the usual cost. Two things caused it. A variable a sub reads before its
declaration had run left a note behind that never got cleared. And a module
that looks names up with a computed `::($name)` turned on a program-wide
switch. Both now affect only the code concerned. With JSON::Fast loaded, a
`my` in a loop costs the same as without it.
