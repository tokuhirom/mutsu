# The method object of a built-in method has Rakudo's signature

```raku
say Str.^lookup("chars").signature;   # (Cool $:: *%)              was: (Str $:: |)
say Str.^lookup("chars").package;     # (Cool)                     was: (Str)
say Int.^lookup("abs").signature;     # (Int:D $:: *%_ --> Int:D)  was: (Int $:: |)
say "a".can("uc")[0].signature;       # (Cool $:: *%)              was: ($arg0)
```

`.package`, `.signature`, `.returns`, `.arity` and `.count` of a built-in method were made up
from the type it was looked up on (#23934). They are read from Rakudo now:
`scripts/builtin-method-sigs.raku` records the method object of every method of the core types
beside the candidates it already listed. `.raku` shows a method that is no multi as `method`,
not as `proto method`.

`.can` answers the same objects as `.^lookup`, and `.candidates` and `.cando` of them read the
candidate table.

`.signature` of a method of a role that is not composed names the invocant `$?CLASS`, and such a
method can be called with any invocant.
