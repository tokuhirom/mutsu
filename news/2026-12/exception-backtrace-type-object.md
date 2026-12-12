# `Exception.backtrace` refuses a type object

`Exception.backtrace` (and the same call on a built-in `X::` class or a user
`class E is Exception`) answered `X::Method::NotFound`, suggesting
`reset-backtrace`. Rakudo declares `method backtrace(Exception:D:)`, so the
call is refused with the `:D` invocant error, "Invocant of method 'backtrace'
must be an object instance of type 'Exception', not a type object of type
'E'". The `Exception.backtrace` row now carries the `:D` flag and an exception
type object receives that row's refusal (#20627).
