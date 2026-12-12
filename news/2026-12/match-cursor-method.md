# `.CURSOR` answers the receiver

Rakudo's `Match` declares `method CURSOR() { self }`, left over from when cursors and matches were separate types. Older grammars still use it: JSON::Pointer's `method panic` reads `self.CURSOR.pos` and `self.CURSOR.orig` to report where a pointer stopped parsing. mutsu had no such method, so the error the grammar meant to raise turned into `X::Method::NotFound`.

`CURSOR` is now one of `Match`'s late rows. It returns the receiver for a match, a grammar cursor, the grammar instance a `method` rule runs on, and the type object. JSON::Pointer's `t/01-basic.t` passes 10/10, as on rakudo (#21242).
