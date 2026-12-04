# `DEFINITE(x)`, `WHICH(x)`, `REPR(x)`, `WHERE(x)` and `WHO(x)` are method calls

Rakudo's setting declares the MOP macros' call forms as
`sub NAME(Mu \x) { x.NAME }`. mutsu answered `WHAT(x)` and `HOW(x)` through a
by-name fallback that called the method at run time. The other five were
`Unknown function` (#20164).

```raku
say DEFINITE(1), DEFINITE(Int);    # TrueFalse
say WHICH(C.new);                  # a class's own WHICH
say (1, Int).map({ DEFINITE $_ }); # (True False)
WHAT();   # Calling WHAT() will never work with declared signature (Mu \x)
```

The compiler now compiles a one-argument call of any of the seven names as the
method call on its argument, so the call takes the method-call opcode and its
lanes. A routine of the name keeps the call a call: one the program declares
(before or after it), binds as `my &NAME` or imports. A call with any other
number of arguments raises rakudo's `X::TypeCheck::Argument`. The run-time
method-call fallback stays only behind `&WHAT` and `&HOW` as code references.
