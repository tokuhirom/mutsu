# EVAL of a string with no names skips name lookups

An `EVAL` string made only of numbers and operators, such as `"3!+45e0/6"`, contains no name. So
`EVAL` no longer collects the calling scope's routine, term and type names for its parse. When its
only calls are operators, it also skips the undeclared-name checks, and only checks argument types
(#22586).
