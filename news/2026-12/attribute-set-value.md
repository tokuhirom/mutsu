# `Attribute.set_value` and attributes with roles mixed in

`$attr.set_value($obj, $value)` takes the short way the reading methods of an
`Attribute` already took, and so do the methods of an attribute a role was mixed
into. Two wrong answers are fixed: a call such as `T.^attributes.map(*.name)`
ignored a `name` method that a role mixed into one of the attributes declares,
and `set_value` bound only the value of a sigilless parameter, not its container.
