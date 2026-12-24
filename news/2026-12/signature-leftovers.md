# Signatures, junctions and parameter defaults follow rakudo in more cases

Found by running RakuLaws (#23522, #23535):

- `+@s` counts as no required positional and makes `.count` `Inf`.
- `sub f(Inf)`, `sub f(π)` and `sub f(K)` with `constant K = 5` take the
  value, so `f(-Inf)` is refused.
- `multi qs([])` / `multi qs([$p, *@r])` unpack an unread `.grep` or `.map`,
  and `[]` refuses a list with elements.
- A named placeholder (`$:b`) is a required parameter.
- A block is no `Sub` or `Routine` to `.isa`.
- `[|]`, `[&]` and `[^]` of one value give a junction, and `-` and `+^` thread
  over a junction (`-any(4)` was `0`).
- A parameter's default or `where` clause may call a `my sub` of its block on
  every entry of the block (the second one died with "Unknown function"), and a
  write to an outer variable (`$w = $n++`) is kept.
- `our &name` in an expression gives the routine, and `(1..Inf).Capture` keeps
  the infinite end.
