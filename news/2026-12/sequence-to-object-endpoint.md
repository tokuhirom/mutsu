# `$date ... $later` ends at the later date

A sequence whose endpoint is an object never found it: `$date ... $later`,
`($date, *.succ ... $later)` and the same with `DateTime`, `Instant` or a class
of your own ran for ever. The end is now the element the endpoint accepts
(`~~`). Without a written step, objects of one class step with `.succ` towards a
greater endpoint and with `.pred` towards a smaller one.

The string of a range of dates uses the formatter of its dates, as the string
of a list does. Methods that need a date, such as `Date.first-date-in-month`
and `DateTime.utc`, say so on the type object
(`X::Parameter::InvalidConcreteness`) instead of `No such method`.
