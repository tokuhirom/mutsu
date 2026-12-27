# `temp` and `let` refuse what has no container and restore what they changed

- `temp @a[0, 1]` and `temp %h<a b>` throw `X::Localizer::NoContainer`. The first
  did not parse, and the second added a key named `a b`. A native variable, a
  List, a Map, a QuantHash and a Buf bound to a variable are refused too.
- `temp $o.l = 5, 6` puts an `@.l` or `%.l` attribute back when the scope ends.
- `temp` of a variable bound to a `Proxy` stores the old value back through it.
- `temp @$r`, `temp %$r = b => 2` and `temp @($r)[0] = 9` work.
