# A block's `my subset` no longer reaches a unit-level routine

A unit-level routine called from a block that declared its own `my subset`
of the same name checked against the block's subset, in its body and in its
parameter types, and kept doing so after the block (#21848):

```raku
subset Neg of Int where * < 0;
sub g(Neg $x) { "neg $x" }
{
    my subset Neg of Int where * > 0;
    say g(-2);   # neg -2 (it died with a constraint type check failure)
}
```
