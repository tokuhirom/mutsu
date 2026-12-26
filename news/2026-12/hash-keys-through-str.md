# A slice and an initializer name their hash keys by `.Str`

`%h{$obj} = 1` named the entry by the object's own `Str` method, but
`%h{$obj, "a"} = 1, 2`, `my %h = $obj => 1`, `{$obj => 1}`, `Hash.new`,
`Map.new`, `.push` and others used the default rendering. All of them use `.Str`
now, and warn for a type object or code as Rakudo does (#24604).
