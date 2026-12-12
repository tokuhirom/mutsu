# A rule calling a nested `my grammar` keeps finding it

A `my grammar In` declared inside another grammar body has a
declaration-specific storage name, and only the body's lexical binding maps
the written `In` to it. A rule of the body that calls `<.In::t>` therefore
lost it as soon as the body's scope was gone: `NG.parse("a", :rule<T>)`
failed, and so did every US-ASCII `:ABNF` token (`my token HTAB is
export(:ABNF) { <.Core-Only::HTAB> }`) once imported.

Registering such a rule now records the lexical types its pattern names as
qualified subrule heads under the declaring package (`NG::In`), and the
qualified subrule resolution consults that record when it tries the name
under the declaring package — including the static analyses (prefilter, LTM)
that run outside any match window (#21471).
