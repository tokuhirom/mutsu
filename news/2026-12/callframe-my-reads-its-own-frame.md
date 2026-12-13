### `callframe(N).my` reads frame N's own lexicals

`callframe(N).my` answered with the wrong frame's lexicals. An inner frame
showed its outer scope's variables, and the frame that declared a variable
showed none. Two causes:

- Routines that ran on the TRIR tier recorded no caller-frame entry, so a
  walk skipped them. A program that calls `callframe` and names `.my` or
  `.line` now runs its routines as bytecode, and every call records its frame,
  light calls included.
- `.my` listed the env the frame ran in, which a routine shares with its
  outer scope. It now lists only the lexicals that the frame's own code
  declares, as rakudo's lexpad does.

`callframe(2).line` now names the line in frame 2 as well (#21699).
