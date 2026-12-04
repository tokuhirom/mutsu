# `done` in a sub called from a `supply` block completes that supply

A bare `done` written directly in a `supply` block worked, but one in a sub the
block calls died with `done without supply or react`. The parser rewrites only the
block's own `done`. A sub's `done` raises the react-level signal, which is legal
only while a consumer is dynamically active, and running the supply body did not
count as one. The body runner now holds that handler scope. When the signal comes
out of the body, the runner completes the body's emitter, as the `whenever`
callback path already did. So `sub finish { done }; supply { emit 1; finish() }`
emits 1 and then signals done, as in rakudo.
