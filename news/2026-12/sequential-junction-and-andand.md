# `S&&`, `S|` and `S^` parse

The sequential metaoperator `S` now works over `&&` and over the junction
infixes `|`, `&` and `^`: `5 S&& 6` is 6 and `1 S| 2` is `any(1, 2)`, as in
rakudo. `S&` used to be a special case read before `~`, at the wrong
precedence, which also made `S&&` fail to parse; it now goes through the
junction level like the other `S` forms, and `.AST` wraps all of them in
`RakuAST::MetaInfix::Sequence` (#22721).
