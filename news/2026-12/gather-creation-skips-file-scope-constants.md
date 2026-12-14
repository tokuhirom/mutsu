# Creating a `gather` no longer costs time per file-scope constant

Each evaluation of a `gather` copied every file-scope `our` variable into the
body's environment, constants included, so a `gather` in a loop got slower
with every `constant` the program had declared. Constants are no longer
copied, because a routine reads them through the constant tables. With 1000
constants in scope, a `gather { take 1 }` loop runs about 3.8 times faster,
and its cost no longer depends on the number of constants.
