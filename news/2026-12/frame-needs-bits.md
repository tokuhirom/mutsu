# What a call needs from its frame is one set of bits

Each fast call path asked a routine's fields one by one whether it could run
it, and three caches held the answers. A body and a routine now carry one set
of bits (`FrameNeeds`) naming the frame features they use (`state`, `once`,
`callframe`, a `where` clause and so on), and a path tests it against one mask
of what it does not provide. Which routine takes which path is unchanged
(ADR-23784, step 1).
