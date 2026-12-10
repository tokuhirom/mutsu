# A die in a supply block's inner whenever quits the supply

A `die` in the body of a `whenever` inside a `supply { }` block now quits that
supply, so the consuming `whenever`'s `QUIT` phaser handles it, as on rakudo.
mutsu replays a finite inner source (`Supply.from-list`) inline, and a die in
that replay escaped raw and killed the whole `react`. A nested stage that
leaves such a die unhandled now quits the stage that subscribed to it, so the
die travels up a pipeline of `supply` blocks to the first `QUIT` that takes it.

HTTP::Request::Supply's `parse-http` reports malformed input by dying inside
its `whenever $conn`, and its test helper catches that in `QUIT`; its
trailing-garbage tests now see the expected `X::HTTP::Request::Supply::BadRequest`.
