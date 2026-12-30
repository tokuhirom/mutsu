# `.hyper` of lazy sources without an end

- `(lazy Seq.new($iterator).map(* + 1)).hyper.head(3)` did not end since `.hyper` drops the lazy mark of a source that ends. The mark now goes only when the source is known to end; an iterator, a `.map` callback and an unknown source keep it.
