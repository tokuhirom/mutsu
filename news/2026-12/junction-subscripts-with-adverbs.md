# Junction subscripts take `:k`, `:kv`, `:p`, `:v` and `:delete`

- `@a[any(0, 9)]:kv` threads the whole subscript and answers `any((0, 1), ())`; `@a[any(0, 9)]:exists` answers a junction too.
- `%h{any('a', 'z')}:kv` takes the junction as one key and answers `(any("a", "z"), any(1, Any))`. With `:delete` each of its keys is removed; until now nothing was.
- `BIND-KEY` and `BIND-POS` of a variable answer its container.
- `Seq.from-loop` refuses a body or a condition that is no code, `Parameter.new` takes `:default`, `Num.Rat(Int)` names the undefined epsilon, and an object of a class derived from `Str` matches a path by its string (#25263, #25256).
