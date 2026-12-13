# `.hyper`/`.race` with adverbs batch a `$`-held list's elements

`$r.hyper(:4degree)` over `my $r = ^3` batched the Range as a single item,
because the adverb path listed the invocant without looking through its
Scalar container; the plain `.hyper` path did not have the problem (#21895).
The invocant is now its value. JsonC's `$itr .= hyper(|hyperpar)` array
unmarshal returns the array's elements instead of `[Any]`.
