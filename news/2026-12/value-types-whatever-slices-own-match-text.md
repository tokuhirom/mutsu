# Six small differences from Rakudo in declarations, slices and `Match.gist`

- `constant K = 5; my K $x` and `has K $.x` say that the variable or attribute
  needs an initializer, as Rakudo does. The variable was refused as `Type 'K'
  is not declared`, the attribute was accepted. A number of the setting can be
  the type of a parameter: `sub f(pi $x)`.
- `$object[*]` lists what the object iterates: a `Supply`, an `Iterable` class,
  a class with its own `list`, a `Match`. It was a list of the object itself.
- `@a[*] := 5` and `%h{*} := 5` die with `X::Bind::Slice`.
- `my %s is SetHash; %s[0] = 5` assigns the variable, as index 0 of any value
  that is no list does. It added the element `0`.
- `Match.gist` shows the `Str` of a grammar or `Match` subclass that declares
  one, also for its captures.
- The errors about a multi method that several roles have, or that a role
  requires, spell a nameless parameter as `Int $`.

(#23190)
