# A nested BEGIN reaches its scope's operator variable at parse time

A `BEGIN` nested in a routine or block that declares an operator code variable
(`my &infix:<op>`, `my &prefix:<op>`, `my &postfix:<op>`) now runs when the
parser reaches it, as one next to a plain `my &f` already did (#20166). It
reads the variable unassigned (`Callable`) unless an earlier `BEGIN` of the
scope assigned it, and calls the operator through its operator form, a
reduction or a meta-operator:

```raku
sub s {
    my &infix:<op>;
    BEGIN &infix:<op> = { $^a ~ '|' ~ $^b };
    BEGIN say [op] 1, 2, 3;   # 1|2|3, at parse time
}
```

Before this, the declaration's colonpairs made the scope table count it as
not plain, and the `BEGIN` stayed in the BEGIN-time prologue. Under
ADR-20786 that also held every later `BEGIN` of the unit there:
`t/control/begin-prologue-inner-pragmas.t` went from 6 kept BEGINs to none.

The scan of a `BEGIN` body now also lists the operator a reduction or a
meta-operator applies (`[op]`, `Zop`, `Rop`). A `BEGIN` that reduced over a
routine operator of the unit (`sub infix:<op>`) used to die with
"Unknown function"; it now installs the routine first, as it does for a
direct `1 op 2`.
