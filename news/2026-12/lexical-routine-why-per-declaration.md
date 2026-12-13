# Same-named lexical routines each keep their own `.WHY`

A named routine's declarator comment was found by its name alone, so two
lexical routines of the same name in sibling blocks (and their multi
candidates) shared one comment. Each comment now records the line its
declaration starts on, and `.WHY` picks the routine's own (#21908):

```raku
{
    #| first
    sub ss() { 1 }
    say &ss.WHY;   # first
}
{
    #| second
    sub ss() { 2 }
    say &ss.WHY;   # second (both said "second")
}
```

An undocumented routine with documented same-named siblings now answers
`Nil` instead of a sibling's comment. CommandLine::Usage's `t/10-parse.t`
passes.
