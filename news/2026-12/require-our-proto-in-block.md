# A module `require`d inside a block keeps its `our proto sub`s

Leaving a block puts the routine registry back as it was on entry. A module
first `require`d inside the block kept its routines but lost its
`our proto sub`s, while it stayed loaded: a later `require` of it installed
nothing, so `::('M::&f')` was Nil in the next `EVAL`, and a proto value taken
earlier died with "Code object has no compiled body". BDD::Behave, which
requires its DSL lazily and EVALs each spec file, failed from the second spec
on (#22935). The block restore now puts the module's protos back, as the scope
restore of a routine body already did (#13877).
