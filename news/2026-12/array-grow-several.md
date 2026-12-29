# Adding several elements to an array is as direct as adding one

`@a.push($x, $y)`, `@a.append(@b)`, `@a.push(|@b)`, and the same forms of
`unshift` and `prepend`, store plain values straight into the array. A built-in
routine given plain values through a slip, such as `max(|@a)`, is called
without the general routine lookup.
