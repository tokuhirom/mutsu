# `.map(*.method)` and `.grep(*.method)` on short lists are faster

A block that only calls built-in methods on its element, such as `*.chars` or
`{ .uc }`, is now called without a frame of its own when a `.map` or a `.grep`
runs it. Before, that happened only once the block had also been called directly.
