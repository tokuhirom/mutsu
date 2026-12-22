# Chained reads of a hash's values are cheaper

`%h.values.flat(:hammer).any ~~ Callable:D`, which Math::NIntegrate asks for
every sample point, sent each of its three calls down the general method-call
path. `.values`, `.kv` and `.pairs` on a plain hash or array variable now
reach their element producer directly, and `.flat`, `.flat(:hammer)`, `.any`,
`.all`, `.one` and `.none` on a `Seq` go straight to consuming it and to the
native method. The results are unchanged.
