# Object::Delayed t/02-basic's accepted race gains its second failure shape

`Object::Delayed` `t/02-basic.rakutest` is an accepted divergence (#16898). Its test 7 races a
sibling thread that resolves the same trampoline at the same one-second mark. The 2026-11-28 sweep
failed it one step later, at `did we get the right bar again` (11 of 15). That is the same race:
Object::Trampoline's `my constant` proto shares one `$name` closure, which `bar3`'s thread
reassigns. rakudo's thread pool starts its workers about 10 ms apart, which hides it; mutsu starts
all promises at once.

The entry now accepts both first failures, and no longer pins the assertion counts (#19484). The
race is the distribution's own, so mutsu does not stagger worker start to hide it.
