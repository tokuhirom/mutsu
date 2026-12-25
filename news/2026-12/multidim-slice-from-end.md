# `@a[0, *-1; 0]` reads the last row

An element of a multi-dimensional subscript's list that counts from the end
(`*-1`) read as `Nil`; only a lone `*-1` worked. It now counts from the end of
the level it selects from, also with an adverb such as `:exists`.
