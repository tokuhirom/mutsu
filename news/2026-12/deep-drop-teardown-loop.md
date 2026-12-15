# No crash when a deep value is freed at thread exit

Freeing a deeply nested value parks the inner releases on a per-thread work
list. At thread exit that list may already be gone; the parked value was then
dropped in place, which parked it again, forever, until the stack overflowed
(DAWG's t/04-edge-cases.rakutest crashed after its last test). It is now
released directly.
