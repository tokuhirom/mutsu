EVAL with `:context(CALLER::)` now resolves and writes lexicals from the
selected caller frame when they shadow names in the enclosing compilation
unit, including uppercase scalar, array, hash and code names. Calling `EVAL`
through a code reference uses the invoking frame's lexicals as well.
