# `callframe` sees method frames

A `callframe(N)` walk now counts a method call as a frame of its own. A
method's frame is named after the method (`.code.name`). The frame of the
routine that called the method keeps its own line instead of taking the
method's line. Before this change, a method reached through a light call path
had no frame in the walk, and the frame above it was named after the outer
routine. LogP6 finds its log call site by walking `callframe` up out of its
logger methods. With the methods missing it landed on `Test.rakumod`, and its
`t/00-logger.t` now passes (#21640).
