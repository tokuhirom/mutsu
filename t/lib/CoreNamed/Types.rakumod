# Package-scoped types named like core ones (t/oo/class/core-named-class.t).
class Range { method who { 'mine' } }
role Stringy { method who { 'my role' } }
sub make-range is export { Range.new }
sub is-range($x) is export { $x ~~ Range }
