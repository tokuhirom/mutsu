# Type tests over a junction are answered without building or threading one

`$x ~~ (Array:D | List:D | Seq:D)` built a junction of the type objects and
matched against it through the general smartmatch, and `@a.all ~~ Numeric:D`
sent every eigenstate through it. Both now ask the type test itself, with its
remembered answers.
