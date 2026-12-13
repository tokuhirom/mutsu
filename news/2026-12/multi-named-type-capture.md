# A named parameter's `::T` capture works in multi dispatch

A multi candidate whose later named parameter is typed by a capture an
earlier named parameter made now matches, as rakudo has it (#21757):

```raku
multi sub wv(::T :$type!, T :$init = $type) { "typed {$init.raku}" }
multi sub wv(:$init!) { "init" }
say wv(:type(Int));   # typed Int (was "Cannot resolve caller")
```

The "none of these signatures matches" list now also shows a `::T`
capture, as `(::T  :$type!, T :$init)`.
