# A nested BEGIN can assign a block scalar named like a type

`{ my $Int; BEGIN $Int = 6; say $Int }` died at parse time with "Cannot modify
an immutable 'Int' type object". The parse-time `BEGIN` loader bound a block
scalar's parse-time copy as the bare value `Any`, and the by-name store read
an `Any` under a TitleCase name as an unbound type slot. The copy is now a
Scalar cell, as the variable itself is, and the cell comes off again when the
run hands the value back to the block (#20731, ADR-20414).
