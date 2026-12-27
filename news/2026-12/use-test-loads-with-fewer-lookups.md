# `use Test` loads with fewer lookups

Loading a module no longer searches its source byte by byte for a keyword, no longer
builds the table of every built-in method's signature to answer one question, no longer
stores each routine's parameter list twice in the precompiled file, and no longer walks
the built-in exception classes when the module's code declares `X::Comp`.
