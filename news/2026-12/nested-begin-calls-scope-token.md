# A nested BEGIN calls a token of its scope at parse time

A `BEGIN` nested in a routine or block whose regex calls a `token`, `rule` or
`regex` of a scope around it as a subrule now runs when the parser reaches it,
as on rakudo (#20166, ADR-20414). Before this, such a `BEGIN` stayed in the
BEGIN-time prologue, and under ADR-20786 every later nested `BEGIN` of the unit
stayed there with it.

```raku
my $m;
sub f { my token t { x+ }; BEGIN $m = ~('axxb' ~~ /<t>/) }
say $m;   # xx
```

The loader declares each token of the open scopes again at the head of the
`BEGIN`'s body, outermost first, so the innermost declaration of a name wins.
After the run it puts the rule table's entries for those names back as they
were, so the tokens stay lexical to their scopes. A `BEGIN` may also declare a
token of its own now; that token is taken out after the run as well.

A token whose pattern runs code or interpolates a variable of its scope still
keeps the `BEGIN` in the prologue. Its free variables will need binding the
way a scope `sub`'s are. In `t/control/begin-prologue-inner-calls.t`, three
fewer BEGINs are kept, and the first one kept is now `with-code-token`.
