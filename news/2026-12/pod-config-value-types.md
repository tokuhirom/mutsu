# Pod config values: `:key<a b>` is a list of allomorphs, decimals are Rats

A Pod block's config read `:feist<1 2 3 4>` as the single Str `"1 2 3 4"`
and every decimal (`:k(2.3)`) as a Num. They now follow the same rules as
the colonpair in code: angle brackets are quote-words (one word is that word,
several are a List, numeric words are allomorphs such as `IntStr`), and a
decimal without an exponent is a `Rat`. Exposed by the roast refresh that
dropped the rakudo TODOs on `S26-documentation/09-configuration.t`.
