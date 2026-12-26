# The taps of a `share`d supply block hear its exceptions again

When a `whenever` body of `supply { ... }.share` died, no tap of the shared
supply was told: the quit waited for the running handler of the block, and was
dropped when the block had ended. This was a regression since v2.0.0. It made the
tests of `Stomp` hang (#24548).
