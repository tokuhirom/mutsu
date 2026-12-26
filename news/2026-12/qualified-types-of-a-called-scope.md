# `P::I` in a sub is the type of the scope the sub is written in

A qualified type name in a sub, a closure or a signature was looked up through a
`my package P` of the block that called the sub (#24689):

```raku
class P::I { method z { 4 } }
sub f { P::I.z }
{ my package P { our class I { method z { 9 } } }; say f() }   # 4
```
