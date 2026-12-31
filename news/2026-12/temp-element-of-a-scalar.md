# `temp $r[$i + 1] += 7` works on an array in a scalar

A compound assignment, `.=`, `++` or list assignment to a `temp` or `let` of an element, where a scalar, parameter or attribute holds the array and the subscript is computed, died with "Type Array does not support associative indexing.". It now changes the element and gives it back at the end of the scope.
