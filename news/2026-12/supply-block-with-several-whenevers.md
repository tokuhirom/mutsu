# A `supply` block goes on until every `whenever` of it is read

`supply { whenever $a { … }; whenever (5..8).Supply { … } }` was done as soon as
`$a` had finished while it was tapped: `.list`, `.wait`, `.map` and others lost
the values of the second source (#24975).

Also fixed for the `whenever`s of `supply` and `react` blocks:

- What a `whenever` body, or its `LAST` phaser, dies of quits the block. The
  `QUIT` phaser of that `whenever` is for its source and does not see it.
- `await` of a block whose body died gave a value; it throws now.
- An exception a `QUIT` phaser throws takes the place of the one it was given,
  and one that no `when` of the phaser matches goes on.
- `react { whenever $block { …; QUIT { … } } }` hung when `$block` had no live
  source, and so did `await` when a `LAST` phaser died.
- A block that died while its sources were tapped went on listening to the live
  ones.
