# Array methods behave the same after a program starts a thread

- Writes through `@a.flat`, `@a.skip` and `@a.iterator` reached a copy of the array once any thread had been started. They reach the array.
- `splice` of an array that a closure uses skipped the element type check and read a `*-1` as 0 after that. It no longer does, and `append`, `push`, `unshift` and `prepend` coerce to an element type such as `Int()` there.
- `push` and the like through `handles` change the array of an attribute bound with `is built(:bind)`.
- `.gist` and `.raku` of an array or hash that holds itself, `.Array` of a row of a shaped array, and `callsame` from an augmented `Array` method that takes a block answer what they do without threads.
- `eq`, a hyper operator, a slice with `:p`, `.values` and emptying an array no longer crash or read half-changed elements while another thread changes the array.
- `@a.append((@b[0], 2).List)` with no `@b[0]` yet stores `Any` and no longer follows a later write to `@b[0]`. Two threads that filled an array from its own missing elements could hang.
- `@a ~~ @a` is true again for an endless array, and for one whose elements do not match themselves, while threads run.
- An array or hash with a role mixed in matches the role again (`%h ~~ Role`) while threads run, and `.raku` of a hash shows `$` before nested values.
- The name `.gist` and `.raku` give an array or hash that holds itself (`Array_42`) is made of its object id instead of its address.
