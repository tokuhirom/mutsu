# An outer `my \pi` is seen by `EVAL`

`my \pi = 3; EVAL 'pi'` answered 3.14159…, and so did a `constant e` or a
parameter `\tau` around the call: the string was read as if nothing had
declared the name. It now means the declaration around the `EVAL`
([#24254](https://github.com/tokuhirom/mutsu/issues/24254)).
