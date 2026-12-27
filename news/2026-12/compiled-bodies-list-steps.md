# Compiled bodies read and build lists faster

In a compiled closure or routine, reading several elements of a list
(`$A[0] + $A[1]`), passing a part of it on (`|$A[1..3]`) and returning a new
list no longer pay for each step separately. Calling a closure held in a
variable also makes fewer lookups before it starts.
