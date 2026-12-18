# Small methods that declare `my` variables run in the light method frame

A method whose body only does arithmetic, comparisons and calls on its parameters runs in
mutsu's slot frame, which skips most of the per-call bookkeeping. A plain `my $x = ...` in such
a body used to keep the method in the heavier frame. These declarations now run in the slot
frame too, with just the record their bookkeeping needs, which makes such a call about 15%
cheaper (about 11,400 to 9,800 instructions for `method m($a) { my $t = $a + 1; $t * 2 }`).
Part of #18267 (ADR-22636).
