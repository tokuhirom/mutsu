# Subclasses of containers in set operators, and `[*-1]` on objects

`(elem)`, `(cont)`, `(<=)` and the other set relations read an instance of a
subclass of `Set`, `Bag`, `Mix`, `Hash`, `Map`, `Array` or `List` as the
container it holds. Before, such an object was one element, so
`1 (elem) A.new(1, 2)` was `False` for `class A is Set {}`. A subclass of `Set`,
`Bag` or `Mix` is now a value type as they are: two instances with equal
elements are `===`, and one works as an object-hash key. Its `.raku` names the
subclass (`A.new(1)`) (#23761).

`$obj[*-1]` counts from the object's own `elems` whenever its class has an
`AT-POS`, also in a list of indices, a range, an assignment and `:delete`.
Before, a class that does not do `Positional` answered `Nil`. An open range
(`$obj[1..*]`) reads while `EXISTS-POS` is true, and `:k`, `:kv` and `:p` on a
class without `EXISTS-KEY` are empty, as in Rakudo (#23762).
