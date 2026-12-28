# A gathered scalar keeps a read-only copy

Assigning to `(gather { take $x })[0]` now raises the read-only variable
error. A literal still reports an immutable value, and `take-rw` still
hands back the original container (#23183).

Calling `.skip(1)` on a Slip now raises `X::Multi::Ambiguous` before a
loop can write through the result. A string count such as `"1"` still
works because it needs coercion to match the integer candidate.
