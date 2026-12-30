# Faster introspection for code that copies objects

`.^attributes` rebuilt every `Attribute` object of the class on each call; it
now remembers those that do not depend on the calling scope. Binding
`$attribute.get_value($object)`, `nqp::iscont($variable)`, `nqp::create(Hash)`
and `Hash.new` / `$value.WHAT.new` without arguments take short paths too.
Modules that copy or serialize objects attribute by attribute gain the most.
