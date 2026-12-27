# The default of a rule's parameter runs once per call

`token t($x = $n++) { … }` evaluated its default two or three times for one call, and dropped what the default wrote. Now a call that leaves the argument out evaluates the default once, where the rule is called, and the write stays (#24896).

Also in a rule: a default can be an object or an array and can call `self`, a Pair can be passed as an argument and given to `make`, and code can write to an `is copy` parameter.
