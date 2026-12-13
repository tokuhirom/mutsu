# A grammar's first parse no longer builds rule trees it throws away

The first time a grammar rule's body is compiled for matching, mutsu tried to
lower it from a source tree before falling back to the established regex
parser. That lowering declines every bare `<name>` / `<.name>` subrule call,
which nearly every grammar rule contains, so the tree was built and then
discarded. Building it was not cheap: the tree parser runs each subrule's
argument text (`<val(/<prop-val-font-family> /, &?ROUTINE.WHY)>`) through the
full Raku expression parser.

A linear textual scan now sends a pattern that spells a bare subrule call
straight to the established parser. On CSS::Module's CSS3 grammar (a four-rule
stylesheet, `MUTSU_JIT=off`, callgrind collecting only inside `grammar_parse`)
the first parse's one-time overhead fell from 268.5M to 220.6M instructions; a
steady-state parse is unchanged at about 155M. This is one slice of #17640,
whose goal (one-time overhead under 25% of a steady parse) is not met yet.
