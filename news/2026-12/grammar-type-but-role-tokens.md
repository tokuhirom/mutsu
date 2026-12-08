# Grammar type mixins register role tokens

Mixing a role into a grammar type with `but` now creates the composed grammar
class when the mixin is formed. Its token methods are available to `.parse`,
matching the existing `.^mixin` behavior. This
unblocks the language parsers in Lingua::NumericWordForms.

Code assertions in proto token candidates also run with the candidate's
declaring compilation unit, so a role token can call private helpers from its
module after being composed into a grammar.
