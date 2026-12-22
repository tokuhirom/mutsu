# Dead GC candidates now leave the buffer at once

A node offered to the cycle collector as a suspect used to stay in the
candidate buffer after it died, as a weak entry that kept its memory
allocated until the next collect or capacity prune. The node header now
records where its entry sits, so the release path removes the entry in
O(1) before the node is freed. The same holds for the old-generation pool.

Dead nodes free their memory immediately, the collect trigger counts only
live suspects, and a buffered instance can be recycled by the allocator
fast path again. On the Trie-creation benchmark peak RSS drops by about 3%.
