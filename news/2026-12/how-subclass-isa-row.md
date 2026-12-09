# A metaclass subclass's `isa` is answered by the ClassHOW row

`$type.^isa($other)` on a type whose metaclass is a user subclass of
`Metamodel::ClassHOW` (as Red's models are) went through a dedicated arm of
the instance method cascade. `Metamodel::ClassHOW.isa` already is a method-table
row that the inherited meta-method fallback reaches, so the arm is deleted and
the row answers; the results are unchanged (ADR-11276 §9.238).
