# A block's `my class K` is no longer the unit's `class K` in type checks

A lexical class is stored under a mangled name (`K\0<decl-id>`), and the type
checker matched its instances against a constraint through the demangled
spelling too. That bridge also reached a different registered type spelled
the same way, so an instance of a block's `my class K` passed `~~ K`, a `K`
parameter and a `K` variable of the unit, whose `K` is another class. The
demangled spelling now matches only when it does not name another registered
type, as in rakudo (#21834).
