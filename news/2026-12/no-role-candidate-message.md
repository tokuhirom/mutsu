# The error for a role without a matching candidate lists the candidates

`class A does Q[1.5] { }` with `role Q[Int $x]` and `role Q[Str $x]` said only
that no variant of `Q` is available. As in Rakudo, the message now shows the
call and the signatures it was compared with:

```
No appropriate parametric role variant available for 'Q':
    Cannot resolve caller (A, Rat:D); none of these signatures matches:
        (::$?CLASS ::::?CLASS Mu, Int $x)
        (::$?CLASS ::::?CLASS Mu, Str $x)
```
