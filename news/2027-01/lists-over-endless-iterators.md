# A List over an iterator hands out a Seq that reads late

`.Seq`, `.iterator`, `.map`, `.grep` and the like of a `List.from-iterator($i)` or a `Seq.new($i).List` pull only what their reader takes again. After #26258 they read the iterator to its end first, so an iterator without an end never answered.
