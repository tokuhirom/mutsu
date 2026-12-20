# Multi methods called on a type object get call plans

A `multi` method called on a type object (`Class.m(...)`, or `self.m(...)`
inside a method that was itself called on the type object) now gets a
method-call plan, as a call on an instance already did, and so does a
`multi` call whose arguments are hash or array element containers: the
call keys each container by what it holds, on every call. Specialized method
bodies (ADR-22739) call such methods directly. ML::TriesWithFrequencies'
`Trie.create` merges its halves this way, and its whole merge recursion used
to run on method frames. Trie-creation with 3000 words drops from 4.416G to
3.650G instructions (-17.3%), and its creation time is now 1.2x rakudo's.
