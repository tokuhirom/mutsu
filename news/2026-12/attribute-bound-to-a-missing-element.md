# Stores through an attribute bound to a missing element

`$!x := %h<new>` in one method and a store in another now makes the element
however the store is written: `$!x++` in a method with other parameters, a
store in a closure, and an Array or a Hash as the value. An Array stored into
an attribute that is bound to a variable also reaches the variable, after a
check of the variable's type; before, the attribute lost the binding.
