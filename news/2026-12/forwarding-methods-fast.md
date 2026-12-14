# Methods that return an attribute are cheaper to call

A method whose body only returns an attribute, a parameter or an accessor,
such as `method Str { $!text }`, now costs about 2,400 instructions per call
instead of 6,200. It is evaluated directly, as the small predicate methods
already are. A value that is not a plain number, string, Bool or unset
built-in attribute runs the method the ordinary way. Text::CSV's `getline`
costs about 1.5% fewer instructions per row.
