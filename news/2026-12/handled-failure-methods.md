# A handled Failure throws for a method it does not have

`$failure.so; $failure.foo` threw "No such method 'foo' for invocant of type
'Failure'". Rakudo's `Failure` has a `FALLBACK` that throws the exception the
Failure holds, whether the Failure is handled or not, and so do the methods that
read it as a list (`.elems`, `.map`, `.join`, `.min` and so on), which answered
as if it were a list of one element. Both now throw the original exception, so
the message names the real reason. `.Rat`, `.abs`, `.trim`, `.ord` and a few
more, which had no answer, read a handled Failure as `NaN` or as its text.
