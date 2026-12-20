# A class can inherit from `CArray[int32]`

`class Plain is CArray[int32] { }` inherited from a bare `CArray[int32]`
package that lacked the role NativeCall's `^parameterize` mixes in
(`IntTypedCArray[int32]`), so the subclass had none of its positional
methods: `$p[1] = 7` reached the untyped base and the value was lost
(`$p.elems` stayed 0). An `is C[T]` parent of a class whose `^parameterize`
returns a mixin type object is now the class that type object constructs,
as in rakudo (`Plain.^parents[0] === CArray[int32]`, #22932).

Such a subclass is P6opaque, so its positional ops die as rakudo's do. A
positional nqp op (`nqp::bindpos_i`, `nqp::atposref_i`, `nqp::elems`) on any
object with no element storage now dies with rakudo's message, `This type
(Plain) does not support positional operations` (or `... elems`), instead of
answering 0 or naming the op.
