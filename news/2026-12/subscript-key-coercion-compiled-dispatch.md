# Subscript key coercions run through the compiled resolver

Two coercions run on a subscript's key without the user asking for them. A user object
keying a Str-keyed hash (`%h{$obj}`) goes through its class's own `.Str`, and a
parameterized QuantHash (`SetHash[Int()]`) applies its coercion type to the key. Both used
to call the method by name through the runtime dispatcher. They now dispatch through the
compiled method resolver, so an inherited, multi or role-supplied `Str` runs as compiled
bytecode through the method caches. The slow-path ratchet drops by two call sites. Part of
#20195.
