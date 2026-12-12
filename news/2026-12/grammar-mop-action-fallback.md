Grammar actions can now use methods supplied by `.^add_fallback`, including
fallbacks inherited from a base class. The fallback receives the current match
and can attach a value with `make`. This also applies to silent subrules, which
remain hidden from the parse result's captures.
