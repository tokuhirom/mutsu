`Nil.take` now reaches the inherited `Mu.take` method instead of being
absorbed by `Nil.FALLBACK`. A gather receives the Nil item, including when
`take` is applied through a hyper method call.
