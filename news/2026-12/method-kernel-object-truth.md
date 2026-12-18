# Method kernels test the truth of plain objects

A method whose body tests an object argument or attribute, such as
`method rank-of(Node $n) { $n ?? $n.rank !! 0 }` or `method has($x) { $x.defined }`, used to
leave its method kernel on the first call, because a kernel answered the truth and `.defined` of
built-in values only. After a few bails the method ran on its frame on every call, at about
10,800 instructions instead of about 2,000.

A kernel now answers both for a plain object whose class declares no `Bool` (or `defined`)
anywhere in its MRO or its roles, through the same memoized probe the ordinary truth test uses
to skip its method resolution. A class that declares one still answers through its own method.
That ternary method now costs about 2,900 instructions per call. Part of #18267.
