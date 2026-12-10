# A slice assignment through a user `AT-KEY` stores every element

`$obj< a b c > = 1, 2, 3`, on a class whose `is rw` `AT-KEY` hands back an
element container or a `Proxy`, passed the whole key list to one `AT-KEY`
call. No element stored anything. The slice now calls the accessor once per
key and distributes the right-hand list across the elements, as rakudo's
`postcircumfix:<{ }>` slice does. A `Proxy`'s `STORE` then runs once per key.

Cache::LRU's `t/00base.t`, which assigns a slice into its LRU cache, now
passes (#20945).
