# `%h »+« 3` is refused unless the hash has one key

A scalar is one element to a hyper operator, and only a dwim arrow repeats it:
`{:a(1), :b(2)} »+« 3` dies with `X::HyperOp::NonDWIM`, as in Rakudo, for a
Hash, a Set, a Bag and a Mix. The message names the operator.
