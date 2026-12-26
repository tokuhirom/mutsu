# `::<Int>:exists` and the other adverbs on `::`

`::` and `LEXICAL::` answer an adverbed subscript for every name they can
read. `::<Int>:exists` was `False`, and `::<Int>:kv`, `:p`, `:k`, `:v` and
`::.EXISTS-KEY("Int")` found nothing. Also:

- `::<$x>` in a routine reads a variable declared around the routine.
- `::<$_>`, `LEXICAL::<$_>` and `MY::<$_>` read the topic of a `for`, `given`
  or `map` block, where they gave `(Any)`.
- A name that is missing from a slice of such a stash is `Nil`, as it is alone.
- `::<A::B>` is `Nil`: the class `B` is an entry of `A::`, not of the scope.
- Under `use v6.e.PREVIEW`, `::<$x>` and `LEXICAL::<$x>` find a variable that
  only `OUR::` holds. In 6.c and 6.d they do not, as in rakudo.
