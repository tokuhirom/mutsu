# A hash attribute's one-pair default holds a value

With `has %.h = k => $x`, writing `$obj.h<k>` also changed `$x`, and changing
`$x` changed the attribute. The attribute now holds the value, as
`my %h = k => $x` does.
