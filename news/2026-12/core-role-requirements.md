# Core roles require their methods, and `...` in a class body runs

- A class that does `Iterator` without a `pull-one` is refused at compile time:
  "Method 'pull-one' must be implemented by Foo because it is required by roles:
  Iterator." The same holds for `PredictiveIterator` (`count-only`),
  `Awaitable` (`get-await-handle`), `Encoding`, `Encoding::Encoder`,
  `Encoding::Decoder` and `CompUnit::PrecompilationUnit`, for a mixin
  (`5 but Iterator`) and for `Iterator.new`. Such a class used to be accepted
  and failed later, or looped.
- When a class misses several methods, the first one its role declares is named.
- `class C { ... }` alone is a stub. A body with another statement or a message
  (`class C { say 1; ... }`, `class C { ... "later" }`) now runs, and dies with
  `X::StubCode` where the `...` stands. It was reported as a stubbed package.
- `:16($n)` and `:16[1, 2]` whose value nothing uses get the "Useless use"
  worry, as do the last statements of `(when ... { 43 })` and
  `(default { 43 })`.
- `$(my $a = 1; $a)` declares `$a` in the scope around it, so a second `my $a`
  there gets the "Redeclaration of symbol" worry.
