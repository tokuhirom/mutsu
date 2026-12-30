# Reading an enum member's value or key is faster

`$member.value`, `.key`, `.Int`, `.Numeric` and `.Str` are read straight from
the member. Before, each call went through the whole method dispatch.
