# `.Capture` shares the containers of its receiver

`%h.Capture`, `@a.Capture` and `$obj.Capture` hold the containers of the
entries, the elements and the `is rw` attributes, as in Rakudo. After
`my $c = %h.Capture`, a store into `%h<a>` shows in `$c<a>` and the other way
round, and `f(|@a.Capture)` binds an `is rw` parameter to the element.
