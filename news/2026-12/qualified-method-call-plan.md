# Qualified method calls replay the method's call plan

A repeated qualified call such as `self.A::m($x)` already skipped the qualified
dispatch through a recorded resolution, but it still ran the method body through
the general compiled-method entry, which rebuilt the method's frame plan on every
call. It now runs through the same call plan a plain `self.m($x)` replays (the
lean or slot frame), keyed by the argument types, inside the qualifier's dispatch
frame so `callsame` and friends still follow the qualifier's chain.

A qualified call to a one-line method went from about 26.4k to 11.3k instructions
per call; a plain call to the same method costs about 8.5k (#22813).
