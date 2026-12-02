# An explicit `.AT-KEY` / `.EXISTS-KEY` on an instance reaches `Any`'s

`class C { }; C.new.AT-KEY("x")` died with "No such method 'AT-KEY'". Rakudo
answers with `Any.AT-KEY`, a failure saying `Type C does not support
associative indexing.`, and `.EXISTS-KEY` answers `False`. The subscript forms
`C.new<x>` and `C.new<x>:exists` already did this. Only the method-call form
was missing.

The method table now asks an instance's MRO for these two methods, as it does
for `AT-POS`. A subclass of a built-in `Associative` such as `is Hash` keeps its
storage's protocol. A class declared `is Mu` has none. Any other instance gets
`Any`'s answer.

`Array` declares no key protocol. So an `is Array` subclass now answers with
`Any`'s method on itself, and the message names the subclass instead of
`Array`. #19942.
