# Under 6.c a `whenever` outside a lexical supply is found dynamically

Rakudo made a `whenever` that is not lexically inside a `supply` or `react`
block a compile-time error only in 6.d. Under `use v6.c` a sub or method doing
`whenever` taps into whichever supply or react block it is called from, and
dies only when it runs outside one. mutsu applied the 6.d check to every unit,
so the 6.c dists Bailador (`Bailador::Command::watch`) and HTTP::Server::Ogre
failed to load (#21777). The compile-time check now applies from 6.d on.
