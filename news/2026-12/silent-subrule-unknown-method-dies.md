# A silent subrule call of an unknown name dies

`<.name>` now dies with `X::Method::NotFound` when nothing answers `name`,
as the capturing `<name>` already did and as rakudo does. Before, the
silent form quietly failed to match (#21750):

```raku
say "a" ~~ /<.nope>/;   # dies: No such method 'nope' for invocant of type 'Match'
```

This also covers a composite class item that names a grammar token, which
is matched as a silent call: `/^ <+alpha +dash>+ $/` written in a method of
a grammar matches against a plain `Match`, so it dies there, where it used
to return False. A `<.&name>` call of a code value still reports its own
error (such as a parameter type check).
