# Building `$*CU` no longer runs a slang a second time

To answer `$*CU`, the compile-time `RakuAST::CompUnit` a `BEGIN` can read,
mutsu parses the unit's source again. That second parse had no compile-time
loader. When it reached a slang `use`, it started the separate slang activation
interpreter and ran the slang's productions again, minting a second copy of
what the first parse had minted.

The unit's own parse now records each slang activation it performs and each
answer a slang production gave it. The `$*CU` re-parse of the same source
replays those records: it starts nothing and runs no production (#17558).
