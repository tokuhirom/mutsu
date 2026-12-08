# `my T $x .= "$meth"(...)` parses

A declaration's method-call assignment read only a bare identifier, a
`$variable` or a `&routine` as the method, so a quoted name
(`my MMIOT $mmiot .= "$meth"($arg, $flags)`, from Text::Markdown::Discount)
failed to parse. It now takes a quoted name as the postfix `."name"(...)`
does: a plain one names the method, an interpolating one is a dynamic method
name, and either needs parenthesized arguments (#20461). The declaration's
source record keeps the quoted spelling, so the lowered call treats the name as
a string, not a callable.
