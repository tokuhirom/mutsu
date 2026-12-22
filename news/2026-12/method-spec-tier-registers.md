# Machine code of hot methods keeps its operands in registers

The machine code of a compiled method body kept every intermediate value on
an operand stack in memory. It now holds them in registers between branches
and calls, and answers `~~ Numeric:D`, typed `my` checks and `~~ Inf | -Inf`
of a number itself. A body is turned into machine code once it has run some
1500 times (its loops' iterations count), so a method that runs a few hundred
times no longer pays for a compilation it cannot win back.
