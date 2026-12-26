# Copying an array that another thread shortens no longer dies

`my @c = @x` in a hot routine could end the program with "range start index 50
out of range for slice of length 0" when another thread shifted or spliced
`@x` at the same moment. The copy is now taken while other threads stay out of
the array (#24331).
