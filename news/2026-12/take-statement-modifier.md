# `take for LIST` parses

`take` followed directly by a statement modifier (`take for ' ', $attr;`,
`take while $x`) failed with "Two terms in a row"; rakudo compiles it as an
argument-less `take` under the modifier, which dies at run time with "take
without parameters doesn't make sense". mutsu now parses it the same way
(#20457), so Hinges::Output and the modules that use it load as on rakudo.
