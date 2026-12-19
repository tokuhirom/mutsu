# Compiled method bodies run integer `for` loops

The method specializing tier (ADR-22739) now compiles `for ^$n -> $i { ... }`
loops in a method body. A loop runs inside the compiled body without building a
frame. When a guard fails in the middle of the loop, the body hands the loop
state (current index, end, body stack) to the frame, and the frame continues the
loop from that iteration. `next` and `last` inside the loop work in the compiled
body.
