### Route expression receiver metamethods through the built-in HOW lane

Metamethod calls on expression receivers now use the guarded built-in
metaclass dispatcher when it can answer them. This is the same route already
used for named variable receivers. A user caret method, a method supplied by
a role mixed into the HOW, or a custom metaclass method still takes precedence.
