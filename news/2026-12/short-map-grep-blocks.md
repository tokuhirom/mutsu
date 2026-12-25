# `.map`, `.grep` and `.first` blocks written in a method start faster

A block that only reads its element and captured variables runs without setting
up a loop of its own, but a block written inside a method was left out because
it carries that method's `self`. It is now included, and so are `.grep` blocks
and blocks that end in a subscript of the element (`{ $_[0] }`, `*[1]`,
`{ $_<key> }`). On a three-element array in a method:

| call | before | after |
| --- | --- | --- |
| `@a.first({ $_ == 2 })` | 3.4 us | 2.5 us |
| `for @a.map({ $_[0] })` | 7.2 us | 5.5 us |
| `@a.map({ $_ + $k }).grep({ $_ > $k })` | 13.3 us | 9.1 us |
