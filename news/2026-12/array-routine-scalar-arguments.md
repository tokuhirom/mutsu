# pop, shift and splice check scalar arguments

Calling `pop($o)` with an integer now reports that no routine candidate
accepts it. The compiler used to turn the call into `$o.pop`, bypassing
the Positional constraint. Arrays held in scalars still mutate in place
(#25263).
