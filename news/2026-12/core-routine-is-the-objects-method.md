# `defined($obj)`, `chars($obj)`, `sum($obj)` … call the object's own method

These routines are `$obj.defined`, `$obj.chars` and so on, but answered for the
object themselves when its class or a mixed-in role had such a method. The text
routines (`uc`, `flip`, `substr` …) read a `Cool` object through its `Str`, and
refuse an object that has no such method.
