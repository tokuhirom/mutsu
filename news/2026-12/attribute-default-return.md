# `return` in the default of an attribute gives the value

`has $.x = do { return 4 }` died with "Attempt to return outside of any
Routine". The default is a method in Rakudo, so `return` leaves it with the
value. In the default or the constraint of a parameter `return` is still
refused, now with Rakudo's message.
