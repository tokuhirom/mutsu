The compilation unit now retains the parser's original tree before frontend
lowering. When `$*CU` is read after that parse, it first converts the retained
result; CHECK-time resolution refresh does the same. Units whose parse-time
effects replaced source syntax with executable values, and units without a
retained parser result, continue to use the source conversion and slang replay.
A pending `$*CU` obtained by a parse-time `BEGIN` is still filled in place.
