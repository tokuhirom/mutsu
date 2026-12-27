# Arrays stay fast after `$s = @a.sort`

Keeping `@a.sort`, `@a.reverse` or `@a.unique` in a scalar makes the array and
the Seq share the containers of the elements. After that, `.reduce`,
`.produce`, `.fmt`, `sprintf` and hyper operators over the array took a slower
route, two to three times slower for `.reduce`. They now read the elements
through their containers.

`@a.fmt('%s', '-')` on such an array also joined a nested array with a space
instead of the given separator. This is fixed.
