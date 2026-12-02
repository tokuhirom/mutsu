# A `[:!m …]` level inside `:m` compares marks again

Under `:m` (ignoremark) a group that switches the mode back off, such as
`/:m x [:!m á] y/`, has to compare marks inside it while the rest of the pattern
still ignores them. The same holds for a codepoint escape: `\x[E1]` names exactly
`á`, and `\x[61]` names exactly `a`. mutsu ran every whole-`:m` pattern over the
subject with its marks removed, so nothing inside could see a mark.
`"á" ~~ /:m [:!m a]/` matched, and `"aáa".comb(/:m [:!m a]/)` found all three
letters. Rakudo finds two.

The parser now flags such a level when it builds it: a group opened by `:!m`
(every `|` branch of the group included), and a codepoint escape under `:m`. A
`:m` pattern that holds a flagged level runs as its markless program over the
subject itself. That program already compares each atom's mark-stripped base
against the stripped base of the subject's grapheme. A flagged level's atoms
compare the grapheme exactly, marks included, and a `|` inside one is ranked on
the subject too. Positions are the subject's own, so
`.from`, `.to` and the captures around the level need no remapping. A `:m`
pattern without a flagged level keeps the stripped run it always had.
