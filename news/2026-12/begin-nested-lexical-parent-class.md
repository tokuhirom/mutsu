# A lexical class with a lexical parent composes at parse time

`sub f { my class B { ... }; my class K is B { }; BEGIN K.x }` left its
`BEGIN` in the BEGIN-time prologue: the parse did not compose `K`, because
its parent was a name the routine's scope binds. Every later `BEGIN` of the
unit then stayed in the prologue too. When the parent is a lexical class of a
scope around it that the parse composed, the compose now binds the parent's
name to that class's declaration-site key, so `K` composes, and the `BEGIN`
runs at parse time (ADR-20414, #20166).
