# A `my @x` declaration's env mirror is one plain insert

The `my @x = <list>` declaration lane writes the env mirror of a slot that is
read by name (any `@x.method` call site). It used to write that mirror with
`set_env_with_main_alias`, the alias-maintaining writer for arbitrary names,
at about 2.9k instructions per declaration, five name interns among them.

None of that writer's alias branches applies to a fresh `my @x`:

- the compunit and `our` redirects serve writes to an existing variable;
- the dynamic, twigil, operator and package-qualified forms need spellings a
  plain `@name` does not have.

The lane now writes the mirror with `set_env_plain_lexical` under the symbol it
already holds.

The compunit redirect was also wrong for a declaration. A routine's own
`my @parts` wrote into its module's unit-level `my @parts`, and the module's
other routines then read the routine's array. The untyped declaration no longer
does that. A declaration still taken by the general store (`my Int @parts`,
for example) still does, which #19887 tracks.

The bench-string split loop drops by about 2.6k instructions per iteration
(#19865).
