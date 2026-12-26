# `.say` goes through an object's own `print`

`.say`, `.put` and `.note` of an object whose class has a `print` of its own now call that `print`
and end the line on `$*OUT`, as in Rakudo (#24687). `Match` is the built-in class with one, so
`$/.say` writes the matched text; the `say` routine still writes the gist.

```raku
"abc" ~~ /b(.)/;
$/.say;        # bc                  (before: ｢bc｣ and its captures)
say $/;        # ｢bc｣ 0 => ｢c｣      (unchanged)

class P { method print() { $*OUT.print("P") } }
P.new.say;     # P                   (before: P.new)
```

`.say` of the type object of a `Match` class or a grammar (`G.say`) dies, as in Rakudo, because it
has no text; `say G` writes `(G)`.
