# A hyper `».invert` on an Array is a List

`@pairs».invert` answered an `Array`, so its `Seq` elements were itemized and
`flat @pairs».invert` kept them whole; Hash::MultiValue's `.all-antipairs`
broke on it (#21272). Rakudo marks `invert` `is nodal`, which makes a hyper
call map the nodes into a `List`. mutsu's nodal-method list was missing
`invert`, `serial` and `slice`, the methods nodal on every list type in rakudo
2026.11 that it did not have; `eager` stays out, as rakudo treats it as nodal
only on `Seq`, `Hash` and `Range`.
