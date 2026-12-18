# Sibling grammar mixins share their longest-token matchers

`G but RoleA` and `G but RoleB` are separate packages, and each one used to
build its own longest-token matcher (NFA) for every alternation it parsed, even
when both resolve every rule the matcher reaches to the same body. A program
that composes many mixins of one grammar, such as Lingua::NumericWordForms with
one mixin per language, paid that build once per mixin.

A matcher now refers to "the package it runs in" instead of baking in the
package it was built for, and it records the rules it reached relative to that
package. A sibling mixin reuses the matcher when those rules still resolve the
same way under it; a mixin that overrides one of them builds its own. Debug
builds rebuild each reused matcher and compare it with the shared one, and
`MUTSU_LTM_SHARE=off` turns the sharing off (ADR-22704).
