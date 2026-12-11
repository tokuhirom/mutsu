# A wrap of one `multi sub` candidate runs when the name is called

`&g.candidates[0].wrap(...)` put the wrapper on the candidate's declaration
cell (ADR-20889 W1), but a call of `g(...)` never looked there. The by-name
dispatch reads only the family dispatcher's chain, and the dispatcher's own
candidate code objects did not carry the declaration's cell:

```raku
multi sub g(Int) { "i" }
multi sub g(Str) { "s" }
&g.candidates[0].wrap(-> |c { "C(" ~ callsame() ~ ")" });
say g(1), g("x");   # C(i)s (mutsu said "is")
```

The dispatcher a family's `&name` builds now gives each candidate its
declaration's `RoutineCell`. A wrap of a candidate notes the family as
wrapped. A call of the name, or of the dispatcher value, then takes the
captured-candidate dispatch whenever one of the candidates has a chain. That
path calls the winner as a code value, and so runs its wrappers. A dispatcher
wrap still runs around a candidate wrap (`D(C(i))`), and `.restore` removes
only its own wrapper. Closes #21058.
