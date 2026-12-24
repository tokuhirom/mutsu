# `(state %seen){$x}++` counts across calls

A modifying store into an element of a container declared in place, such as
`(state @t)[0] //= 1` or `(state %seen){$x}++`, ran the declaration a second
time and started over on every call. The declaration now runs once, and so does
its initializer: `(my @t = f())[0] += 5` calls `f` one time.
