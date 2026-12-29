# A type argument can contain a single parenthesized statement

In a declaration, `my P[(1; 2)] $v` now fails at compile time. Only
the comma list `(1, 2)` supplies one list argument. A trailing semicolon
in `(1;)` or `(Int;)` still leaves a single value (#25235).
