# An enum over a range makes one value per element

```raku
enum E ('S'..'U');
say E.enums;   # Map.new((S => 0, T => 1, U => 2)), was Map.new((S T U => 0))
```

A computed enum body that evaluates to a Range (a literal range, or a range
constant as in `constant R = 'a'..'c'; enum E (R)`) took the Range as one
element and stringified it into a single key. It is now iterated, one value
per element, as rakudo iterates the body as a list. A range inside a list body
(`enum E ('p', 'q'..'r')`) still makes one key `q r`, which is what rakudo
does too. Closes #22136.
