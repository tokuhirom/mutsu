# `has S[Int] $.x .= new` inside a package reaches `S`'s `^parameterize`

An attribute default written as `.= new` calls `new` on the attribute's type.
The parser builds that call from the type's spelling (`S[Int]`). The type pass
qualifies the attribute's type to the package's own `S` (`Outer::S[Int]`), but
it left the call's spelling bare. The default runs when an object is built,
outside the package, so the bare `S` no longer named the class. The call then
fell back to a plain parameterized name, and the class's
`method ^parameterize` never ran. A role it mixes in was missing, and calling
one of its methods died with "No such method".

The type pass now qualifies that spelling the same way. Net::Telnet's
`Pending::Storage[Negotiation]` attribute now gets its `request` method.
Separately, its `is Hash` parent is still lost (#20753).
