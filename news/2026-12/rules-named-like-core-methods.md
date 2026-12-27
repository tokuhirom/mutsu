# A rule named like a core method can be called as a method

`grammar G { token one { b }; method TOP { self.one } }` called `Any.one`
instead of the rule. A rule is a method of its grammar, so it now comes before
the method the grammar inherits (`one`, `first`, `elems`, `join`, `words`, ...).
