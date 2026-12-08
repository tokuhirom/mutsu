# Calls the routines of `QualifiedEnumShortPrefix::Decl` from a unit that
# binds the short name `Level` only through its own `use` (#20504).
unit module QualifiedEnumShortPrefix::Caller;
use QualifiedEnumShortPrefix::Decl;

class Probe is export {
    method high() { Level::high() }
    method mid-int() { Level::mid-int() }
}
