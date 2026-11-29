# A block made inside a called block reads its routine's `$/`, not the program's

A closure's capture holds the creating frame's tiers down to its frame root, then the program-scope
tail, then the frame root's own capture. The volatile names (`$/`, `$!`, the topic) went into the
capture from the first tier that bound them. So a block created inside a block that a routine
called took the program scope's `$/` (or a Nil one) instead of the routine's, which the inner
block's frame holds only through its capture:

```raku
class C { has $.v = 'A';
  method m() { $/ = self; { -> { $/.v } }() } }
"mainline" ~~ /main/;
say C.new.m()();   # A (was: No such method 'v' for invocant of type 'Match')
```

Both capture builders (`Env::layered_capture` and `Env::filtered_flat_capture`) now settle `$/` and
`$!` to what the creating frame sees (`get_routine_owned_sym`), as flattenings already did. EEL 0.3's
`[ ... ]` pattern groups are such blocks, and its `alternatives` example is green again (#19536).
