An `is` trait on a constant now dispatches to `trait_mod:<is>` with the
initializer value and the written name in `:SYMBOL`. The handler runs
once at declaration time. If no candidate accepts the call, the exception
is `X::Multi::NoMatch` (#23411).
