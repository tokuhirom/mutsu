# A positional bind on an undefined scalar dies, as in rakudo

`my $a; $a[1] := $e` vivified an Array holding a copy of `$e`. Rakudo refuses
it: `Any.BIND-POS` has no candidate for an undefined invocant, so the bind
dies with `Cannot resolve caller BIND-POS(Any:U: Int:D, Int:D)`
(`X::Multi::NoMatch`). mutsu now raises the same error, through the helper the
multi-level path (`$h<a>[0] := $e`) already used. A type object's own
`BIND-POS` still runs, and element assignment (`$a[0] = 5`) still vivifies
(#20576).
