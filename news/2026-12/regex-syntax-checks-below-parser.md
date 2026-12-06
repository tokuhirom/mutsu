# Regex syntax checks below the parser

The three flat regex source checks for bare `<sym>`, spaces in bare quantifier ranges, and obsolete `${name}` references now live in `regex_syntax`, a leaf module. Parse-time validation and runtime modifier parsing use the same checks and exception builders. This separates syntax diagnostics from the matcher without changing the shared structural parser's behavior.

The remaining #20250 parser dependency is the structural `RegexParser` itself. Its `RegexPattern` representation still owns runtime matcher caches, so moving it below the parser needs a separate representation and runtime cache boundary.
