# Core methods refuse the arguments rakudo refuses

About 600 calls of core methods with an unusual argument (a regex, a block, an
object, a type object) were compared with rakudo.

- `/x/("a")`, `(1, 2).min(/x/)`, `(1, 2, 3).toggle(/x/)` and the like say that a
  regex cannot be called directly. Several of them used to ignore the regex.
- `.sort(5)`, `.roll($obj)`, `.fmt($obj)`, `"a" xx $obj`, `10.log(/x/)` die
  instead of using a made-up value.
- The block of `.tail` is called with 0, not with the number of elements, and
  a block given to `.pick` on an enum decides how many values are picked.
- `(1, 2, 3).toggle(Nil)` is empty instead of an error.
