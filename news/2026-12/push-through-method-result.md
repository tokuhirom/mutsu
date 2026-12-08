# `push $obj.method, ...` pushes into what the method returns

`push`, `append`, `unshift` and `prepend` called as subs on a method call
(`append $<lexlist>.made, $<lex1>.made`, `push($/.made, 9)`) pushed into a
fresh empty array whenever the method was not an attribute's accessor: the
rewrite behind them read the method name as an attribute of the invocant, and
a `Match` has no `made` attribute. Grammar actions that collect a list through
`.made` therefore kept only the last item, and MinG's grammar loader built a
one-item lexicon (#20445).

A method that names no attribute now has its result pushed into, as the call
means; an attribute accessor still writes back into the attribute.
