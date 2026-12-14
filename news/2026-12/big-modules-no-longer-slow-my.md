# Large modules no longer slow down every `my`

Loading a large module such as SBOM::CycloneDX made each `my $x = ...` in a
loop about twice as costly as without it. Once any module declared a
`constant`, an `is default(...)` variable or a dynamic variable, every later
declaration did extra name lookups to clean up after them, whatever its own
name was. Those checks are now much cheaper, and a `my` costs about the same
with the module loaded as without it.
