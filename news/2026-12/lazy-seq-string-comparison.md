String comparisons now use a lazy Seq's `...` string value without pulling its elements, so the vendored `Test::is` agrees with Rakudo for lazy results.
