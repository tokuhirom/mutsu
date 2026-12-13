# A grammar's rule plans are precompiled with the module that declares them

ADR-17640 §2.2-2.3. A precompiled module now also stores the regex plans of the
rules it declares, each with the questions its parse asked about the token
table (`PlanInputs`). The file (`{hash}.plans`) is written after the module's
mainline has run, when every grammar it declares is registered, and is bound to
the interpreter version and the module source. A later load installs the plans,
still encoded. The first time a rule body is parsed in that process, a stored
plan with the same text is used instead, but only if every recorded question
gets the same answer in the package being parsed. For an inherited rule called
through a subclass grammar, that is the subclass, so a subclass that overrides a
token the rule folds in parses the rule itself. `MUTSU_PRECOMP_VERIFY=1` also
parses each served plan and requires the same encoding.

On CSS::Module's CSS3 grammar (a four-rule stylesheet, `MUTSU_JIT=off`,
callgrind collecting only inside `grammar_parse`, warm precompilation cache),
362 of the 375 rule bodies a first parse needs come from the store. The first
parse's one-time overhead fell from 220.7M to 157.5M instructions, or from 141%
to 101% of a steady parse. The steady parse is unchanged at about 156M. The
whole run fell from 1,317M to 1,272M instructions. Compiling the module costs
one parse of every rule it declares, once per source change.
