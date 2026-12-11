# `subst-mutate` on a scalar attribute writes the attribute

`$!s.subst-mutate("b", "x")` left the attribute unchanged. A Str is immutable,
so the method replaces the value its receiver holds, and for a receiver spelled
as an attribute (`$!s`, `$.s`) that write went to an env entry under the
attribute's name instead of to `self`'s attribute cell, which every read of the
attribute goes to. The receiver-mutating method table now writes a scalar
attribute receiver through `self`'s cell (#20951).
