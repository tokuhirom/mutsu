# `for @x` no longer panics while another thread shrinks `@x`

Since the list loop kernel also runs over short lists (#23289), a `for` over an array looked at the array's first item
before it asked whether another thread was live. When a thread shrank the array at that moment, the process died with
"range start index 51 out of range for slice of length 0". The thread check comes first again (#23312).
