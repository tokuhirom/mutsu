# An argument-less method call that Nil absorbs skips the receiver probe chain

`Nil.ast` -- what `$<properties><tag>.ast` is when there is no `properties`
capture -- yields `Nil`, but the scalar `MethodCall` dispatch reached that
verdict only after its whole receiver probe chain (shaped and lazy receivers,
the Array/Hash/QuantHash storage delegates, sequence and iterator lanes, the
proto and failure checks), none of which can apply to a `Nil`. YAMLish's
actions pay it for every optional capture they read.

An early lane (`vm_nil_absorb_lane.rs`) now asks exactly the questions that
decide the verdict -- `Nil` declares no row of the name, no Cool coercion
verdict applies, the name is not one `Nil` answers through normal dispatch,
and no declaration shadows the built-in answer -- and answers the absorbing
outcome directly; anything else takes the full path. The list of names `Nil`
answers through normal dispatch moved into `nil_dispatch_absorbs`, which the
dispatch's own `Nil` block and the lane share.

`$<properties><tag>.ast` with no capture (callgrind, profiling build, per
call): 16,656 -> 11,067 instructions. A warm YAMLish `load-yaml` of the
60-row bench document: 102.81M -> 101.46M (-1.3%). Refs #12917.
