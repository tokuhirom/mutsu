# `@a>>.=succ` is safe while other threads change `@a`

- `@a>>.=method`, `@a >>+=>> 1` and `@a>>.&{ $_++ }` could crash or die with an internal error while another thread ran `push`, `splice` or the like on `@a`. Each now changes the elements one by one under the container's lock, so elements that other threads add stay.
- The same holds for hashes, nested arrays and native arrays, and for assignments through an accessor (`$obj.list = ...`).
