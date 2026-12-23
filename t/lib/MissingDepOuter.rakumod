# Its dependency is found, but that one's own dependency does not exist: the
# load fails after `ff` was declared (#23205).
unit module MissingDepOuter;
use MissingDepBroken;
proto sub ff($x, |) is export {*}
multi sub ff($x) { $x }
multi sub ff($x, $y) { $y }
