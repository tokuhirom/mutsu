# `:ex` and `:ov` answer matches in the order of backtracking (#23499)

`m:ex/.../` answers every way of matching in the order the regex tries them,
not longest first, and `m:ov/.../` takes the first way at each position, not
the longest: `"abc" ~~ m:ov/.+?/` is `(｢a｣ ｢b｣ ｢c｣)`. `:x` and `:nth` count
those matches: `m:x(2):ov/./` answers two, and `m:x(4):ex/.+/` counts over all
positions.
