# A CHECK phaser sees the members of packages

`module M { our $v = 3; class K { } }; CHECK say M::K.^name` named an unknown symbol when the
unit had nothing else that ran at compile time. The types and `our` names of a unit's packages are
declared before its CHECK phasers run (#23893).
