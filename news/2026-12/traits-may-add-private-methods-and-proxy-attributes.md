# Traits may add private methods, and a `Proxy` attribute keeps its `STORE`

The compile-time check of private method calls refused `self!has-foo` when the
trait of an attribute adds that method, as `is mooish` of AttrX::Mooish does. A
class with a user-defined trait on a member is now left to the run-time lookup.

After `$obj.attr = 1` as the last statement of a block or routine, an `is rw`
attribute bound to a `Proxy` no longer ran `STORE` for later assignments. It does
again (#24209).
