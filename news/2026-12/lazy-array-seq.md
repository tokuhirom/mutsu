# `.Seq` of an unread lazy array has its elements

`my @l = 1..*; @l.Seq.head(2)` answered `()`: `.Seq` took only the elements the array had already pulled. It now answers a lazy `Seq` over the whole array, as Rakudo does, for a variable, an `@` parameter and an attribute alike. `.Seq` on a plain array also skips the general method dispatch and takes about half the time.
