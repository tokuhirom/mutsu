# Metaoperators of declared operators work at compile time, and `?? !!` names what is too loose

- `BEGIN` and `constant` now find a declared operator behind a metaoperator:
  `&infix:<Rxy>(1, 2)`, `&prefix:<[xy]>(1, 2)`, `(1, 2) >>xy<< (3, 4)`,
  `neg« @a` and `@a»pp` died there although they work at run time (#24961).
- The routine of a metaoperator of a metaoperator works over a declared
  operator: `&infix:<RZxy>`, `&infix:<RRxy>`, `&infix:<R[xy]>`, `&infix:<Sxy>`.
- `&infix:<R+>`, `&infix:<Z+>`, `&infix:<!eq>` and `&prefix:<[+]>` have the
  signature `(|args)`, with an `.arity` of 0 and a `.count` of `Inf`.
- An operator looser than `?? !!` in its second part is reported as such:
  `1 ?? 3 or 4 !! 5` is "Precedence of or is too loose to use inside ?? !!".
  `say 1 ?? 3 ... 4 !! 5` and `say(1 ?? 3 or 4 !! 5)` ran before.
- `is looser(&say)` is refused, using an operator declared `is equiv(&say)` is
  "Missing infixish operator precedence", and the error of a trait that names
  an unknown routine points at the declared name.
