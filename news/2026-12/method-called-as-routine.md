# A method called as a routine is refused at compile time

`class C { method area { 5 }; method twice { area() * 2 } }` no longer compiles:
`area()` is an undeclared routine, as in Rakudo. A method, submethod, token or
rule declares nothing outside its class, so only `self.area` reaches it.
mutsu used to run such a program until the call, and died there with "Unknown
function". A `my method` or `our method` can still be called as a routine.
