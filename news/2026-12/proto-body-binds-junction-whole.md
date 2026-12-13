# A proto with a body binds a Junction whole before autothreading

A call with a Junction argument autothreaded before it reached a `proto`, so the proto's body
never saw the Junction. A proto with a body of its own now decides by its own signature, as in
rakudo: a `|capture` takes the Junction whole, the body runs, and `{*}` threads it by calling the
routine again per eigenstate. LibTmux's `proto method command(|operation)` uses this to refuse a
Junction before typed dispatch.
