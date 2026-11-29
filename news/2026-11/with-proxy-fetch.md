# `with`, `without` and `andthen` FETCH a Proxy before testing it

#19533 made the definedness probe of `with`/`without` use the `CallDefined`
opcode instead of a `.defined` method call. That opcode asked whether the
`Proxy` itself was defined, which it always is, without FETCHing it. The
`with` temp keeps a Proxy raw on purpose, so that `with lv() { $_ = 'a' }`
reaches STORE.

An element of a `CArray[Str]` is such a Proxy. Code that walks a NULL-terminated
`char**` with `with $list[$_] -> $s { ... } else { last }` no longer stopped at
the NULL slot. It read past the end, and `strlen` on the garbage address killed
the process with SIGSEGV. Net::protoent, Net::servent and User::grent crashed
this way. ValueClass broke too, failing at "Cannot use 'does' operator on a
type object Any".

`CallDefined` now FETCHes a Proxy operand before it answers, as rakudo
decontainerizes the invocant of `.defined`. All four distributions match rakudo
again (#19610). `//` on a Proxy has the same gap, which needs a fallible JIT
condition. It is tracked in #19611.
