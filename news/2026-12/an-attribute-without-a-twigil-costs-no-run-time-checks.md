# Method calls no longer check for attributes without a twigil

The parser spells the `$a` of `has $a` as `$!a`, so nothing aliases a plain
variable to an attribute at run time any more. The checks for such an alias are
gone from the method call paths, object construction and variable reads
(#23966).
