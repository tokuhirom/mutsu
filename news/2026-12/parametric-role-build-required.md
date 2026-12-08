# A parametric role's BUILD may set a required attribute

`class K does R[Int]` (or the pun `R[Int].new`), where the parametric role `R`
declares `has $.t is required` and a `submethod BUILD` that binds it, died with
"The attribute '$!t' is required, but you did not provide a value for it"
before BUILD ran. The pre-BUILD `is required` check asked whether the class
has a `BUILD` method. A submethod that a parametric role composes in is not
one, so the check did not wait for BUILD. It now also counts the BUILD
phases the class's constructor plan records, and the check after BUILD still
catches an attribute that BUILD left unset (#20484).

Trait::Traced's `Tracer::Memory[Tracee::Standard:U ::T]` is this shape, and
every test file that traces through it died before its first test.
