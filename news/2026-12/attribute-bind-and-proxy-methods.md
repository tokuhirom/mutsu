# Binding an attribute and calling a method of a Proxy subclass are faster

`$!x := $value` and `$!x := %h<key>` in a method no longer look at every
visible name, `self.VAR` on a `Proxy` is answered at once, and the private
methods of a `Proxy` subclass keep their call plan from one call to the next.
Building such an object and `$type.HOW.archetypes.nominalizable` take fewer steps.
A read-only accessor whose value is not used (`$obj.attr;`) now also runs the
`FETCH` of the `Proxy` the attribute is bound to, every time.
