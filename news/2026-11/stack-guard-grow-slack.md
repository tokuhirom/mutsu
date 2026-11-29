# A worker no longer stops at its initial stack when two guard checks disagree

Under an address-space budget, a `start` block begins on a 2 MiB stack and continues a deep
recursion on fresh 64 MiB segments (ADR-17392). On some builds, after the mainline had recursed
until it hit "Too deep recursion", a `start` block raised the same error after only 295 levels.
It never took a segment (#19214).

The VM's call-boundary guard measured the stack twice. Its grow check asked whether the thread was
below its floor, from inside the guarding frame. When the answer was no, `check_now` asked again
from its own frame, about a kilobyte deeper. If the 32-call check interval put the stack pointer
inside that kilobyte, the first measurement saw headroom and the second saw none. The thread then
raised without ever trying to grow. Whether a build hit that window depended only on its frame
layout, which is why the failure came and went with unrelated changes.

Every `grow_and_reenter!` site has the same shape. A growable thread now moves to a fresh segment
a small slack (a quarter of the minimum reserve) before its floor. A later check that finds the
floor crossed is therefore always one the grow check already saw. The segment count includes the
slack, so a worker still recurses as deep as the mainline.
