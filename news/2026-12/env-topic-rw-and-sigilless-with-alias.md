# A literal topic refuses `is rw`, and `with` over a sigilless binding aliases it

Two `given`/`with` topic shapes differed from rakudo when the body keeps the
topic in the env (the path a body with a `try` or a closure takes):

- `given 42 { try { rw($_) } }` bound the literal to an `is rw` parameter. The
  compiler now knows the topic is a literal value, and passes a bare `$_`
  argument as a value, as it does a read-only parameter. Closures inside the
  body see the same. `is rw` refuses it with `X::Parameter::RW`, as in rakudo.
- `sub g(\obj) { with obj { ... } }` topicalized a copy of `obj`, so
  `$_.VAR.^name` was `Int` and a write through `$_` never reached the caller.
  The `with` temp now records the sigilless binding it was initialized from,
  and the topicalizing `given` tags that binding as its source. The topic
  aliases its container when it is bound to one, and stays a read-only value
  when it is bound to a value (#20155).
