# A Junction's `$!eigenstates` takes the positional `nqp::` ops

`nqp::getattr($junction, Junction, '$!eigenstates')` now answers an
`IterationBuffer`, as in Rakudo, so `nqp::elems` and `nqp::atpos` read it.
Before, it was a `List` and `nqp::elems` died with "This type (List) does not
support elems". BDD::Behave's junction diff works again.
