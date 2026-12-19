# Grammar mixins reuse their base grammar's rule resolution

Resolving a rule name in a grammar used to walk the package's whole MRO and
rebuild each definition's pattern text, and the result was memoized by the
global token generation, which every newly composed mixin moves. A program
that composes many mixins of one grammar (`WordFormParser but` one language
role per language, in Lingua::NumericWordForms) paid the full walk for every
rule of every mixin.

A package now resolves a rule as its own scopes (the package and the roles
mixed into it) followed by the rest of its MRO, and that rest is memoized per
scope list and rule name. The memo stays valid until a rule is registered under
one of those scopes, so sibling mixins share it and composing a new mixin does
not drop it (ADR-22723). On the Armenian benchmark's deterministic proxy the
change saves 3.9% of instructions. Debug builds compare every reused
resolution with a full walk, and `MUTSU_MIXIN_DELEGATE=off` turns the reuse
off.
