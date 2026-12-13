# A Str index on a class with its own `AT-POS` is numified

`B.new["a"]` on a class with its own `AT-POS` died with "Type B does not
support associative indexing.", because the Str index was taken as a key
(#21966). As rakudo's CORE `postcircumfix:<[ ]>` calls `AT-POS(pos.Int)`, a
numeric string now reaches `AT-POS` as its Int and any other string as the
coercion's `X::Str::Numeric` Failure.
