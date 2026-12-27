# Bracketed infixes keep their precedence, and native divisions by zero die

- An infix in brackets keeps the precedence and the associativity of the infix
  itself: `2 [**] 3 [**] 2` is 512, `1 [~] 2 == 12` compares, and
  `1 [∈] (1, 2) [∪] (3,)` makes the union first. `[∘]`, `[≅]`, `[∉]`, `[⚛=]` and
  the other Unicode infixes work in brackets, and so does an infix the program
  declares, with its own associativity.
- `R||`, `R&&`, `R//` and `R^^` call an `infix:<||>` the program declares.
- `div`, `%`, `%%` and `!%%` of two signed native integers die at once when the
  divisor is zero (`Division by zero`, `Modulation by zero`). A division with an
  `Int` variable still answers a `Failure`.
- `$i gcd 2`, `$i lcm 2`, `$i +^ 1`, `$i +> 1` and `-$i + 1` of a `my int $i` pass
  a native value to a `multi`, and `$f($i, 1)` through a code variable takes the
  `(int, int)` candidate as `f($i, 1)` does.
- A call `p(3)` that every candidate of a `multi` refuses because its parameter is
  `is rw` is an error at compile time. At run time the message names the
  candidates that "match the type but require mutable arguments".
