# Methods that refill arrays run compiled to the end

A hot method or sub that empties or refills one of its own arrays (`@chunks = ()`,
`$done and @chunks = @!ahead`), copies one (`$[ @fields ]`), or calls a method
of its objects with `@!fields».Str` no longer leaves its compiled body at that
line. Storing a list into a typed array attribute (`has Str @!ahead`) takes the
short path untyped attributes already had, with the same type check. Text::CSV
does all of these for every row it reads.
