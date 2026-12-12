# `^(*-1)` and `1..(*-1)` are WhateverCodes

A range operator whose endpoint was a parenthesized WhateverCode built a
`Range` instead of composing the endpoint into a larger WhateverCode.
`^(*-1)` evaluated to `^0`, so `@chars[^(*-1)]` was empty. rakudo gives a
WhateverCode for `^(*-1)`, `0..^(*-1)`, `1..(*-1)` and `(*-2)..(*-1)`, and
mutsu does now too. A bare `*` endpoint (`1..*`) still builds a Range.

`ML::TriesWithFrequencies`' `make` slices a word with `@chars[^(*- 1)]`, so
every trie mutsu built kept only the last character of each word. A
1,000-word trie had 26 nodes instead of 6,228 (#21074).
