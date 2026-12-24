# A regex passed to a routine keeps its own `$_`

`for a => 'b' { matches('xb', /"x{.value}"/) }` reads `$_` where the regex is
written. It read the string being matched when another routine, `grep` or
`first` did the matching (#23607).
