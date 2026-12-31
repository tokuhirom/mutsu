# Reading an array is safe while other threads restructure it

- `my int @a = @b`, `@a.gist`, `(@a, @a).raku`, `"@a[]"`, `@a ~~ @a`, `-<<@a`, `(@a, @a).flat`, and `sum`, `max`, `any` and `join` of `@a` could crash while another thread assigned to `@a` or ran `append` on it. They now read a copy made under the array's lock, nested arrays and hashes included.
- `.gist` cuts a nested list after 100 elements, as it does an outer one: `(@long, 1).gist` printed all of `@long`.
- After `my \e := @a[0]; @a>>.=succ` on a native array, `e = 5` reaches `@a` again. Reading a row of a shaped array on the right of a hyper assignment (`@i >>+=<< @a[1]`) no longer changes the array.
