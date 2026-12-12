# `.map` refuses a junction of Callables on a non-junction receiver

`(1, 2).map(any(* + 1, * + 2))` autothreaded the call and answered
`any((2 3), (3 4))`. In rakudo a junction of Callables does not bind `map`'s
`&code` and only a junction receiver threads it, so any other receiver dies
with `X::Cannot::Map`: "Cannot map a List using 'any(* + 1, * + 2)'". The
method call no longer autothreads a junction argument of `.map` on a
non-junction receiver (the sub form `map(any(...), ...)` still does, as in
rakudo). `X::Cannot::Map` now also carries rakudo's suggestion "Did a *
(Whatever) get absorbed by a list?" in its message and `.suggestion` (#21223).
