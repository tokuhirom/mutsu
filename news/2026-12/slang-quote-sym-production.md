# A slang can add a `quote:sym<...>` production

A slang that mixes a `token quote:sym<...>` into the main grammar, with an
action that makes a RakuAST node, now works: the production is tried where a
term starts, like the `term`, `value` and `number` productions, and the action's
node stands for it. Before, `use` of such a slang failed with "Slang activation
NYI: grammar rule override 'quote:sym<...>' is not supported". BioInfo's
backtick sequence literal is one (#21794); BioInfo now loads, and its suite
matches rakudo's RakuAST frontend, which also rejects the QAST node that literal's
action builds.
